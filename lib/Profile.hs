{-# LANGUAGE OverloadedStrings #-}

module Profile
    ( JumpOptions (..)
    , GroupSelection (..)
    , NamedProfile (..)
    , convertProfile
    , convertProfiles
    , mergeProfiles
    , deriveProfileLabels
    , readCustomRules
    , mergeRules
    , defaultOutputPath
    , defaultMergedOutputPath
    ) where

import Control.Monad (foldM, unless, when)
import Data.Aeson (Object, Value (..))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Vector as Vector
import System.FilePath (splitExtension, splitFileName, takeBaseName, takeFileName, (</>))
import Text.Read (readMaybe)

data JumpOptions = JumpOptions
    { firstJumpName :: Text
    , secondJumpName :: Text
    , proxySuffix :: Text
    , groupSelection :: GroupSelection
    }

data GroupSelection = DefaultGroups | AllSelectGroups | NamedGroups [Text]

data NamedProfile = NamedProfile
    { profileLabel :: Text
    , profileValue :: Value
    }
    deriving (Eq, Show)

deriveProfileLabels :: NonEmpty FilePath -> NonEmpty Text
deriveProfileLabels paths =
    NonEmpty.fromList (disambiguate Map.empty (NonEmpty.toList (fmap rawLabel paths)))
  where
    rawLabel path =
        let base = takeBaseName path
            name = if null base then takeFileName path else base
        in Text.pack name
    disambiguate _ [] = []
    disambiguate seen (label : rest) =
        let (uniqueLabel, seen') = nextUnique seen label
        in uniqueLabel : disambiguate seen' rest
    nextUnique seen label = case Map.lookup label seen of
        Nothing -> (label, Map.insert label (2 :: Int) seen)
        Just n -> pick n
          where
            pick k =
                let candidate = label <> "-" <> Text.pack (show k)
                in if Map.member candidate seen
                    then pick (k + 1)
                    else (candidate, Map.insert candidate 2 (Map.insert label (k + 1) seen))

convertProfiles :: JumpOptions -> NonEmpty NamedProfile -> Either String Value
convertProfiles options profiles = mergeProfiles profiles >>= convertProfile options

mergeProfiles :: NonEmpty NamedProfile -> Either String Value
mergeProfiles (single :| []) = Right (profileValue single)
mergeProfiles profiles = do
    validateLabels (NonEmpty.toList (fmap profileLabel profiles))
    parsed@(baseParsed :| _) <- traverse parseSource profiles
    baseGroups <- mapLeft (labelPrefix (sourceLabel baseParsed) ++)
        (readObjects "proxy-groups" (sourceObject baseParsed))
    mergedDns <- mergeDns parsed
    let allProxies = concatMap sourceTaggedProxies (NonEmpty.toList parsed)
        updatedBaseGroups = map (rewriteGroupProxies (sourceRenameMap baseParsed)) baseGroups
        mergedBase =
            maybe id (KeyMap.insert "dns" . Object) mergedDns
            $ KeyMap.insert "proxy-groups" (arrayOf (map Object updatedBaseGroups))
            $ KeyMap.insert "proxies" (arrayOf (map Object allProxies))
            $ sourceObject baseParsed
    pure (Object mergedBase)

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
        updatedGroups = updateGroups (groupSelection options) firstJump secondJump groups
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

updateGroups :: GroupSelection -> Text -> Text -> [Object] -> [Object]
updateGroups selection firstJump secondJump groups =
    [if index `Set.member` targets then prependJumps group else group
    | (index, group) <- indexedGroups]
  where
    jumpNames = Set.fromList [firstJump, secondJump]
    jumpTargets = [secondJump, firstJump]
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
    prependJumps group = case KeyMap.lookup "proxies" group of
        Nothing -> KeyMap.insert "proxies" (arrayOf (map String jumpTargets)) group
        Just (Array members) ->
            let missing = [String name | name <- jumpTargets, String name `notElem` members]
            in if null missing
                then group
                else KeyMap.insert "proxies" (Array (Vector.fromList missing <> members)) group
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

data ParsedSource = ParsedSource
    { sourceLabel :: Text
    , sourceObject :: Object
    , sourceRawProxies :: [Object]
    , sourceTaggedProxies :: [Object]
    , sourceRenameMap :: Map.Map Text Text
    }

data ParsedDns = ParsedDns
    { dnsRawObject :: Maybe Object
    , dnsDefaultNameservers :: [Text]
    , dnsProxyServerNameservers :: [Text]
    , dnsNameservers :: [Text]
    , dnsProxyPolicy :: Map.Map Text [Text]
    }

validateLabels :: [Text] -> Either String ()
validateLabels = go Set.empty
  where
    go _ [] = Right ()
    go seen (label : rest)
        | Text.null (Text.strip label) = Left "profile labels must be nonempty"
        | Set.member label seen = Left ("duplicate profile label: " ++ Text.unpack label)
        | otherwise = go (Set.insert label seen) rest

parseSource :: NamedProfile -> Either String ParsedSource
parseSource NamedProfile {profileLabel = label, profileValue = value} = do
    let prefix = labelPrefix label
    obj <- mapLeft (prefix ++) (asObject "profile" value)
    proxies <- mapLeft (prefix ++) (readObjects "proxies" obj)
    _ <- mapLeft (prefix ++) (foldM indexProxy Map.empty proxies)
    let renameMap = Map.fromList
            [(name, tagProxyName label name) | proxy <- proxies, Just name <- [objectName proxy]]
        tagged = map (tagProxy renameMap) proxies
    pure ParsedSource
        { sourceLabel = label
        , sourceObject = obj
        , sourceRawProxies = proxies
        , sourceTaggedProxies = tagged
        , sourceRenameMap = renameMap
        }

tagProxyName :: Text -> Text -> Text
tagProxyName label name = "[" <> label <> "] " <> name

tagProxy :: Map.Map Text Text -> Object -> Object
tagProxy renameMap proxy = rewriteDialer (rewriteName proxy)
  where
    rewriteName obj = case objectName obj of
        Just name -> case Map.lookup name renameMap of
            Just tagged -> KeyMap.insert "name" (String tagged) obj
            Nothing -> obj
        Nothing -> obj
    rewriteDialer obj = case KeyMap.lookup "dialer-proxy" obj of
        Just (String target) -> case Map.lookup target renameMap of
            Just tagged -> KeyMap.insert "dialer-proxy" (String tagged) obj
            Nothing -> obj
        _ -> obj

rewriteGroupProxies :: Map.Map Text Text -> Object -> Object
rewriteGroupProxies renameMap group = case KeyMap.lookup "proxies" group of
    Just (Array members) ->
        KeyMap.insert "proxies" (Array (Vector.map rewriteMember members)) group
    _ -> group
  where
    rewriteMember (String name) = String (fromMaybe name (Map.lookup name renameMap))
    rewriteMember other = other

mergeDns :: NonEmpty ParsedSource -> Either String (Maybe Object)
mergeDns sources = do
    parsedPairs@((_, baseDns) :| _) <- traverse parseSourceDns sources
    let allDns = map snd (NonEmpty.toList parsedPairs)
        mergedDefaultNs = uniqueItems (concatMap dnsDefaultNameservers allDns)
        policyEntries = concatMap extractServerPolicies (NonEmpty.toList parsedPairs)
        mergedPolicy = foldl' insertPolicy (dnsProxyPolicy baseDns) policyEntries
        fallbackProxyServerNs = firstNonEmpty
            ( [ dnsProxyServerNameservers baseDns
              , dnsNameservers baseDns
              , mergedDefaultNs
              ]
              ++ map configNodeNameservers allDns
            )
    case (dnsRawObject baseDns, Map.null mergedPolicy, null mergedDefaultNs) of
        (Nothing, True, True) -> Right Nothing
        _ ->
            let initial = fromMaybe KeyMap.empty (dnsRawObject baseDns)
                withDefaultNs
                    | null mergedDefaultNs = initial
                    | otherwise = KeyMap.insert "default-nameserver"
                        (arrayOf (map String mergedDefaultNs)) initial
                withPolicy
                    | Map.null mergedPolicy = withDefaultNs
                    | otherwise =
                        let policyObj = KeyMap.fromList
                                [(Key.fromText domain, arrayOf (map String nsList))
                                | (domain, nsList) <- Map.toList mergedPolicy]
                            ensureEnable obj = case KeyMap.lookup "enable" obj of
                                Nothing -> KeyMap.insert "enable" (Bool True) obj
                                Just _ -> obj
                            ensureProxyServerNs obj
                                | not (null (dnsProxyServerNameservers baseDns)) = obj
                                | null fallbackProxyServerNs = obj
                                | otherwise = KeyMap.insert "proxy-server-nameserver"
                                    (arrayOf (map String fallbackProxyServerNs)) obj
                        in ensureEnable
                            $ ensureProxyServerNs
                            $ KeyMap.insert "proxy-server-nameserver-policy" (Object policyObj)
                            $ withDefaultNs
            in Right (Just withPolicy)
  where
    parseSourceDns src = do
        dns <- readSourceDns (sourceLabel src) (sourceObject src)
        pure (src, dns)
    insertPolicy acc (domain, nsList) =
        Map.insertWith (\new old -> uniqueItems (old ++ new)) domain (uniqueItems nsList) acc
    firstNonEmpty = fromMaybe [] . foldr (\xs acc -> if null xs then acc else Just xs) Nothing

configNodeNameservers :: ParsedDns -> [Text]
configNodeNameservers dns
    | not (null (dnsProxyServerNameservers dns)) = dnsProxyServerNameservers dns
    | otherwise = dnsNameservers dns

extractServerPolicies :: (ParsedSource, ParsedDns) -> [(Text, [Text])]
extractServerPolicies (src, dns) =
    [ (domain, nsList)
    | domain <- uniqueItems (mapMaybe proxyServerDomain (sourceRawProxies src))
    , let nsList = fromMaybe (configNodeNameservers dns) (Map.lookup domain (dnsProxyPolicy dns))
    , not (null nsList)
    ]

proxyServerDomain :: Object -> Maybe Text
proxyServerDomain proxy = case KeyMap.lookup "server" proxy of
    Just (String raw) ->
        let normalized = normalizeDomain raw
        in if Text.null normalized || isIpLiteral normalized
            then Nothing
            else Just normalized
    _ -> Nothing

normalizeDomain :: Text -> Text
normalizeDomain = Text.toLower . Text.dropWhileEnd (== '.') . Text.strip

isIpLiteral :: Text -> Bool
isIpLiteral text = Text.any (== ':') text || isIpv4 text
  where
    isIpv4 addr = case Text.splitOn "." addr of
        [a, b, c, d] -> all isOctet [a, b, c, d]
        _ -> False
    isOctet part =
        not (Text.null part)
        && Text.length part <= 3
        && Text.all isDigit part
        && case readMaybe (Text.unpack part) of
            Just (n :: Int) -> n >= 0 && n <= 255
            Nothing -> False

readSourceDns :: Text -> Object -> Either String ParsedDns
readSourceDns label obj = case KeyMap.lookup "dns" obj of
    Nothing -> Right emptyDns
    Just Null -> Right emptyDns
    Just value -> do
        let prefix = labelPrefix label
        dnsObj <- mapLeft (prefix ++) (asObject "dns" value)
        defaultNs <- mapLeft (prefix ++) (readOptionalStrings "default-nameserver" dnsObj)
        proxyNs <- mapLeft (prefix ++) (readOptionalStrings "proxy-server-nameserver" dnsObj)
        ns <- mapLeft (prefix ++) (readOptionalStrings "nameserver" dnsObj)
        policy <- mapLeft (prefix ++) (readOptionalPolicy "proxy-server-nameserver-policy" dnsObj)
        pure ParsedDns
            { dnsRawObject = Just dnsObj
            , dnsDefaultNameservers = defaultNs
            , dnsProxyServerNameservers = proxyNs
            , dnsNameservers = ns
            , dnsProxyPolicy = policy
            }
  where
    emptyDns = ParsedDns Nothing [] [] [] Map.empty

readOptionalStrings :: Key -> Object -> Either String [Text]
readOptionalStrings key obj = case KeyMap.lookup key obj of
    Nothing -> Right []
    Just Null -> Right []
    Just value -> do
        entries <- asArray (Key.toString key) value
        traverse (readStringEntry (Key.toString key)) (zip [(1 :: Int)..] entries)
  where
    readStringEntry field (index, String text)
        | Text.null (Text.strip text) = Left (field ++ "[" ++ show index ++ "] must be nonempty")
        | otherwise = Right text
    readStringEntry field (index, _) =
        Left (field ++ "[" ++ show index ++ "] must be a string")

readOptionalPolicy :: Key -> Object -> Either String (Map.Map Text [Text])
readOptionalPolicy key obj = case KeyMap.lookup key obj of
    Nothing -> Right Map.empty
    Just Null -> Right Map.empty
    Just value -> do
        policyObj <- asObject (Key.toString key) value
        pairs <- traverse parseEntry (KeyMap.toList policyObj)
        pure (Map.fromListWith (\new old -> uniqueItems (old ++ new)) pairs)
  where
    parseEntry (domainKey, entryVal) = do
        let domainText = Key.toText domainKey
            normalized = normalizeDomain domainText
            fieldName = Key.toString key ++ "." ++ Text.unpack domainText
        nsList <- case entryVal of
            String single
                | Text.null (Text.strip single) -> Left (fieldName ++ " must be nonempty")
                | otherwise -> Right [single]
            Array entries -> traverse (parseNs fieldName) (zip [(1 :: Int)..] (Vector.toList entries))
            _ -> Left (fieldName ++ " must be a string or list of strings")
        pure (normalized, uniqueItems nsList)
    parseNs fieldName (_, String text)
        | not (Text.null (Text.strip text)) = Right text
        | otherwise = Left (fieldName ++ " entries must be nonempty")
    parseNs fieldName (index, _) =
        Left (fieldName ++ "[" ++ show index ++ "] must be a string")

uniqueItems :: [Text] -> [Text]
uniqueItems = uniqueRules Set.empty

labelPrefix :: Text -> String
labelPrefix label = "[" ++ Text.unpack label ++ "] "

mapLeft :: (a -> b) -> Either a c -> Either b c
mapLeft f = either (Left . f) Right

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
defaultOutputPath = defaultOutputPathWith "-2jump"

defaultMergedOutputPath :: FilePath -> FilePath
defaultMergedOutputPath = defaultOutputPathWith "-merged"

defaultOutputPathWith :: String -> FilePath -> FilePath
defaultOutputPathWith tag input
    | filename == input = outputName
    | otherwise = directory </> outputName
  where
    (directory, filename) = splitFileName input
    outputName = stem ++ tag ++ extension
    (base, suffix) = splitExtension filename
    (stem, extension)
        | all (== '.') base = (filename, "")
        | otherwise = (base, suffix)
