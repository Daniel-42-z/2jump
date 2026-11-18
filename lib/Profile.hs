{-# LANGUAGE OverloadedStrings #-}

module Profile
    ( JumpOptions (..)
    , GroupSelection (..)
    , convertProfile
    , readCustomRules
    , mergeRules
    , defaultOutputPath
    ) where

import Control.Monad (foldM, unless, when)
import Data.Aeson (Object, Value (..))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Vector as Vector
import System.FilePath (splitExtension, splitFileName, (</>))

data JumpOptions = JumpOptions
    { firstJumpName :: Text
    , secondJumpName :: Text
    , proxySuffix :: Text
    , groupSelection :: GroupSelection
    }

data GroupSelection = DefaultGroups | AllSelectGroups | NamedGroups [Text]

convertProfile :: JumpOptions -> Value -> Either String Value
convertProfile options value = do
    profile <- asObject "profile" value
    proxies <- readObjects "proxies" profile
    groups <- readObjects "proxy-groups" profile
    let firstJump = firstJumpName options
        secondJump = secondJumpName options
        suffix = proxySuffix options
        jumpNames = Set.fromList [firstJump, secondJump]
        groupNames = Set.fromList (mapMaybe objectName groups)
        eligible = [(name, proxy) | proxy <- proxies, Just name <- [objectName proxy]
                   , not (suffix `Text.isSuffixOf` name)
                   , not (KeyMap.member "dialer-proxy" proxy)]
        chainedName name = name <> " " <> suffix
    when (any Text.null [firstJump, secondJump, suffix]) $
        Left "jump group names and proxy suffix must be nonempty"
    when (firstJump == secondJump) $
        Left "first- and second-jump groups must have different names"
    when (null proxies) $ Left "'proxies' must be nonempty"
    when (null eligible) $ Left "no eligible proxies found to duplicate"
    existingProxies <- foldM indexProxy Map.empty proxies
    unless (all (`Map.notMember` existingProxies) jumpNames) $
        Left "a jump group name is already in use by a proxy"
    copies <- traverse (copyProxy firstJump (groupNames <> jumpNames) existingProxies)
        [(chainedName name, proxy) | (name, proxy) <- eligible]
    let newGroups =
            [ selectGroup name members
            | (name, members) <-
                [ (secondJump, map (chainedName . fst) eligible)
                , (firstJump, "DIRECT" : map fst eligible)
                ]
            , Set.notMember name groupNames
            ]
        updatedGroups = updateGroups (groupSelection options) jumpNames secondJump groups
    pure . Object
        $ KeyMap.insert "proxy-groups" (arrayOf (map Object (newGroups ++ updatedGroups)))
        $ KeyMap.insert "proxies" (arrayOf (map Object (proxies ++ catMaybes copies))) profile

indexProxy :: Map.Map Text Object -> Object -> Either String (Map.Map Text Object)
indexProxy proxies proxy = case objectName proxy of
    Nothing -> Right proxies
    Just name
        | Map.member name proxies -> Left ("duplicate proxy name: " ++ Text.unpack name)
        | otherwise -> Right (Map.insert name proxy proxies)

copyProxy :: Text -> Set.Set Text -> Map.Map Text Object -> (Text, Object)
    -> Either String (Maybe Object)
copyProxy firstJump groupNames proxies (name, proxy)
    | Set.member name groupNames = conflict
    | otherwise = case Map.lookup name proxies of
        Nothing -> Right (Just copy)
        Just existing
            | existing == copy -> Right Nothing
            | otherwise -> conflict
  where
    copy = KeyMap.insert "dialer-proxy" (String firstJump)
        $ KeyMap.insert "name" (String name) proxy
    conflict = Left ("generated proxy name is already in use: " ++ Text.unpack name)

updateGroups :: GroupSelection -> Set.Set Text -> Text -> [Object] -> [Object]
updateGroups selection jumpNames secondJump groups =
    [if index `Set.member` targets then prependJump group else group
    | (index, group) <- indexedGroups]
  where
    indexedGroups = zip [(0 :: Int)..] groups
    candidates = [(index, group) | (index, group) <- indexedGroups
        , maybe True (`Set.notMember` jumpNames) (objectName group)]
    selectGroups = [(index, group) | (index, group) <- candidates
        , KeyMap.lookup "type" group == Just (String "select")]
    targets = Set.fromList $ case selection of
        NamedGroups names ->
            [index | (index, group) <- candidates, maybe False (`elem` names) (objectName group)]
        AllSelectGroups -> map fst selectGroups
        DefaultGroups -> case selectGroups of
            [] -> []
            (firstIndex, _) : rest ->
                firstIndex : [index | (index, group) <- rest, isAiGroup group]
    isAiGroup group = maybe False (Text.isInfixOf "ai" . Text.toLower) (objectName group)
    prependJump group = case KeyMap.lookup "proxies" group of
        Nothing -> KeyMap.insert "proxies" (arrayOf [String secondJump]) group
        Just (Array members)
            | String secondJump `notElem` members ->
                KeyMap.insert "proxies" (Array (Vector.cons (String secondJump) members)) group
        _ -> group

selectGroup :: Text -> [Text] -> Object
selectGroup name members = KeyMap.fromList
    [ ("name", String name)
    , ("type", String "select")
    , ("proxies", arrayOf (map String members))
    ]

readCustomRules :: Value -> Either String [Text]
readCustomRules value = do
    document <- asObject "custom rule file" value
    entries <- readArray "rules" document
    traverse (readRule True) (zip [1..] entries)

mergeRules :: [[Text]] -> Value -> Either String Value
mergeRules [] profile = Right profile
mergeRules customFiles value = do
    profile <- asObject "profile" value
    original <- case KeyMap.lookup "rules" profile of
        Nothing -> Right []
        Just entries -> asArray "rules" entries >>= traverse (readRule False) . zip [1..]
    let merged = uniqueRules Set.empty (concat customFiles ++ original)
    pure (Object (KeyMap.insert "rules" (arrayOf (map String merged)) profile))

readRule :: Bool -> (Int, Value) -> Either String Text
readRule custom (index, value) = case value of
    String rule
        | Text.null (Text.strip rule) -> invalid "must be nonempty"
        | custom && ruleType rule == "MATCH" -> invalid "MATCH is reserved for the base profile"
        | otherwise -> Right rule
    _ -> invalid "must be a string"
  where
    ruleType = Text.toUpper . Text.strip . Text.takeWhile (/= ',')
    invalid message = Left ("rules[" ++ show index ++ "] " ++ message)

uniqueRules :: Set.Set Text -> [Text] -> [Text]
uniqueRules _ [] = []
uniqueRules seen (rule : rest)
    | Set.member rule seen = uniqueRules seen rest
    | otherwise = rule : uniqueRules (Set.insert rule seen) rest

objectName :: Object -> Maybe Text
objectName object = case KeyMap.lookup "name" object of
    Just (String name) | not (Text.null name) -> Just name
    _ -> Nothing

asObject :: String -> Value -> Either String Object
asObject _ (Object object) = Right object
asObject location _ = Left (location ++ " must be a mapping")

asArray :: String -> Value -> Either String [Value]
asArray _ (Array values) = Right (Vector.toList values)
asArray location _ = Left (location ++ " must be a list")

readArray :: Key -> Object -> Either String [Value]
readArray key object = case KeyMap.lookup key object of
    Nothing -> Left ("missing '" ++ Key.toString key ++ "' list")
    Just value -> asArray (Key.toString key) value

readObjects :: Key -> Object -> Either String [Object]
readObjects key object = do
    entries <- readArray key object
    traverse (\(index, entry) -> asObject (Key.toString key ++ "[" ++ show index ++ "]") entry)
        (zip [(1 :: Int)..] entries)

arrayOf :: [Value] -> Value
arrayOf = Array . Vector.fromList

defaultOutputPath :: FilePath -> FilePath
defaultOutputPath input
    | filename == input = outputName
    | otherwise = directory </> outputName
  where
    (directory, filename) = splitFileName input
    outputName = stem ++ "-2jump" ++ extension
    (base, suffix) = splitExtension filename
    (stem, extension)
        | all (== '.') base = (filename, "")
        | otherwise = (base, suffix)
