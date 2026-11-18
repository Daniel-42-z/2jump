module Main (main) where

import Control.Exception (bracketOnError)
import Data.Aeson (Value)
import qualified Data.ByteString as ByteString
import Data.List (isPrefixOf)
import qualified Data.Text as Text
import qualified Data.Yaml as Yaml
import Options.Applicative
import Profile
import ProfileYaml (encodeProfile)
import System.Directory (removeFile, renameFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (tryIOError)

data Options = Options
    { inputPath :: FilePath
    , outputPath :: Maybe FilePath
    , jumpOptions :: JumpOptions
    , rulePaths :: [FilePath]
    }

main :: IO ()
main = do
    args <- getArgs >>= either die pure . expandGroupArgs
    handleParseResult (execParserPure defaultPrefs cli args) >>= run

-- Preserve argparse's multi-value option and its last-occurrence behavior.
expandGroupArgs :: [String] -> Either String [String]
expandGroupArgs = collect []
  where
    collect groupArgs [] = Right groupArgs
    collect groupArgs args@("--" : _) = Right (groupArgs ++ args)
    collect _ ("--groups" : args) =
        case span (\arg -> arg == "-" || not ("-" `isPrefixOf` arg)) args of
            ([], _) -> Left "--groups requires at least one group name"
            (names, rest) -> collect (map ("--groups=" ++) names) rest
    collect groupArgs (arg : args)
        | "--groups=" `isPrefixOf` arg = collect [arg] args
        | otherwise = (arg :) <$> collect groupArgs args

cli :: ParserInfo Options
cli = info (optionsParser <**> helper)
    ( fullDesc
    <> header "make-2jump-profile — generate a two-hop Mihomo/Clash profile"
    <> progDesc "Convert a local YAML profile and optionally prepend custom routing rules."
    <> footer "Example: make-2jump-profile profile.yaml --rules custom-rules.yaml -o chained.yaml"
    )

optionsParser :: Parser Options
optionsParser = Options
    <$> strArgument (metavar "INPUT" <> help "Input Mihomo/Clash YAML profile")
    <*> optional (strOption (short 'o' <> long "output" <> metavar "FILE"
        <> help "Output path (default: add -2jump before the input extension)"))
    <*> (JumpOptions
        <$> textOption "first-jump-name" "First-Jump" "Name of the first-hop select group"
        <*> textOption "second-jump-name" "2-Jump" "Name of the second-hop select group"
        <*> textOption "suffix" "[2-Jump]" "Suffix for duplicated proxy names"
        <*> groupSelectionParser)
    <*> many (strOption (long "rules" <> metavar "FILE"
        <> help "Prepend routing rules from a YAML rules list (repeatable, in order)"))

textOption :: String -> String -> String -> Parser Text.Text
textOption optionName defaultValue description =
    Text.pack <$> strOption (long optionName <> metavar "TEXT" <> value defaultValue
        <> showDefault <> help description)

groupSelectionParser :: Parser GroupSelection
groupSelectionParser = choose
    <$> optional (some (Text.pack <$> strOption (long "groups" <> metavar "NAME..."
        <> help "Target one or more named groups. Overrides --all-select")))
    <*> switch (long "all-select"
        <> help "Target all select groups (default: first select group and AI groups)")
  where
    choose (Just names) _ = NamedGroups names
    choose Nothing True = AllSelectGroups
    choose Nothing False = DefaultGroups

run :: Options -> IO ()
run options = do
    let input = inputPath options
        output = maybe (defaultOutputPath input) id (outputPath options)
    profile <- readYaml input
    converted <- orDie input (convertProfile (jumpOptions options) profile)
    customFiles <- traverse loadRules (rulePaths options)
    merged <- orDie input (mergeRules customFiles converted)
    result <- tryIOError (writeOutput output (encodeProfile merged))
    orDie output (either (Left . show) Right result)
    putStrLn ("Wrote 2-jump profile to " ++ output)
  where
    loadRules path = readYaml path >>= orDie path . readCustomRules

orDie :: FilePath -> Either String a -> IO a
orDie path = either (die . ((path ++ ": ") ++)) pure

readYaml :: FilePath -> IO Value
readYaml path = do
    bytes <- tryIOError (ByteString.readFile path) >>= orDie path . either (Left . show) Right
    orDie path (either (Left . Yaml.prettyPrintParseException) Right (Yaml.decodeEither' bytes))

writeOutput :: FilePath -> ByteString.ByteString -> IO ()
writeOutput output bytes =
    bracketOnError (openBinaryTempFile (takeDirectory output) (takeFileName output ++ ".tmp"))
        cleanup
        (\(tempPath, handle) -> do
            ByteString.hPut handle bytes
            hClose handle
            renameFile tempPath output)
  where
    cleanup (tempPath, handle) = do
        _ <- tryIOError (hClose handle)
        _ <- tryIOError (removeFile tempPath)
        pure ()
