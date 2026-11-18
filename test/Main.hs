{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as ByteString
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import qualified Data.Yaml as Yaml
import Profile
import ProfileYaml (encodeProfile)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

main :: IO ()
main = defaultMain $ testGroup "Profile"
    [ testCase "default conversion preserves unrelated data and proxy options" $ do
        input <- decode baseProfile
        expected <- decode expectedProfile
        convertProfile defaults input @?= Right expected
    , testCase "all-select updates every select group" $ do
        groups <- convertGroups AllSelectGroups
        groups @?= [True, True, True, False]
    , testCase "named selection supports exact names and non-select groups" $ do
        groups <- convertGroups (NamedGroups ["Manual", "Auto", "main"])
        groups @?= [False, False, True, True]
    , testCase "custom names, suffix, and Unicode names" $ do
        let original = object ["name" .= String "東京"]
            chained = object ["name" .= String "東京 (chain)", "dialer-proxy" .= String "Entry"]
            select name members = object
                [ "name" .= String name
                , "type" .= String "select"
                , "proxies" .= (members :: [Text])
                ]
            input = object
                [ "proxies" .= [original]
                , "proxy-groups" .= [object ["name" .= String "Main", "type" .= String "select"]]
                ]
            expected = object
                [ "proxies" .= [original, chained]
                , "proxy-groups" .=
                    [ select "Exit" ["東京 (chain)"]
                    , select "Entry" ["DIRECT", "東京"]
                    , select "Main" ["Exit"]
                    ]
                ]
        convertProfile (JumpOptions "Entry" "Exit" "(chain)" DefaultGroups) input @?= Right expected
    , testCase "conversion reuses generated proxies" $ do
        converted <- decode expectedProfile
        convertProfile defaults converted @?= Right converted
    , testCase "conversion rejects conflicting generated proxies" $ do
        input <- decode ["proxies: [{name: A}, {name: 'A [2-Jump]', server: other}]", "proxy-groups: []"]
        convertProfile defaults input @?= Left "generated proxy name is already in use: A [2-Jump]"
    , testCase "conversion rejects profiles without eligible proxies" $ do
        input <- decode ["proxies: [{name: A, dialer-proxy: DIRECT}]", "proxy-groups: []"]
        convertProfile defaults input @?= Left "no eligible proxies found to duplicate"
    , testCase "rules merge in file order with exact deduplication" $ do
        input <- decode expectedProfile
        first <- decode
            [ "rules:"
            , "  - DOMAIN-SUFFIX,example.org,2-Jump"
            , "  - AND,((DOMAIN,a.example),(NETWORK,TCP)),DIRECT"
            ]
        second <- decode
            [ "rules:"
            , "  - DOMAIN-SUFFIX,example.org,2-Jump"
            , "  - DOMAIN,private.example,DIRECT"
            ]
        expected <- decode
            [ "rules:"
            , "  - DOMAIN-SUFFIX,example.org,2-Jump"
            , "  - AND,((DOMAIN,a.example),(NETWORK,TCP)),DIRECT"
            , "  - DOMAIN,private.example,DIRECT"
            , "  - MATCH,Main"
            ]
        let merged = traverse readCustomRules [first, second] >>= (\rules -> mergeRules rules input)
        fmap (lookupKey "rules") merged @?= Right (lookupKey "rules" expected)
    , testCase "rules can be merged into a profile without rules" $ do
        input <- decode ["mode: rule"]
        expected <- decode ["mode: rule", "rules: ['DOMAIN,example.org,DIRECT']"]
        mergeRules [["DOMAIN,example.org,DIRECT"]] input @?= Right expected
    , testCase "custom rule files require a list of strings" $ do
        scalar <- decode ["rules: false"]
        nonString <- decode ["rules: ['DOMAIN,a.example,DIRECT', false]"]
        readCustomRules scalar @?= Left "rules must be a list"
        readCustomRules nonString @?= Left "rules[2] must be a string"
    , testCase "custom MATCH is rejected" $ do
        input <- decode ["rules: ['  MATCH,DIRECT']"]
        readCustomRules input @?= Left "rules[1] MATCH is reserved for the base profile"
    , testCase "base rules are validated when merging" $ do
        input <- decode ["rules: [false]"]
        mergeRules [["DOMAIN,example.org,DIRECT"]] input @?= Left "rules[1] must be a string"
        mergeRules [] input @?= Right input
    , testCase "encoded YAML contains literal supplementary Unicode" $ do
        let joinedEmoji = "👩\x200d\&💻"
            value = object
                [ "入口🚀" .= String "東京🚀"
                , "joined emoji" .= String joinedEmoji
                , "literal escape" .= String "\\U0001F680"
                , "ambiguous" .= [String "on", String "0123", String "<<"]
                , "multiline" .= String "🚀\n東京"
                , "nested" .= [object [], object ["enabled" .= True]]
                , "empty sequence" .= ([] :: [Value])
                , "exact number" .= Number 1234567890.123456789
                ]
            encoded = encodeProfile value
        assertBool "literal UTF-8 key" (Text.encodeUtf8 "入口🚀" `ByteString.isInfixOf` encoded)
        assertBool "literal UTF-8 value" (Text.encodeUtf8 "東京🚀" `ByteString.isInfixOf` encoded)
        assertBool "literal joined emoji" (Text.encodeUtf8 joinedEmoji `ByteString.isInfixOf` encoded)
        either (fail . Yaml.prettyPrintParseException) (@?= value) (Yaml.decodeEither' encoded)
    , testCase "default output path follows the input extension" outputPaths
    ]

defaults :: JumpOptions
defaults = JumpOptions "First-Jump" "2-Jump" "[2-Jump]" DefaultGroups

convertGroups :: GroupSelection -> IO [Bool]
convertGroups selection = do
    input <- decode baseProfile
    converted <- either (fail . show) pure (convertProfile (defaults {groupSelection = selection}) input)
    case lookupKey "proxy-groups" converted of
        Just (Array groups) -> pure $ map hasJump (drop 2 (foldr (:) [] groups))
        _ -> fail "converted profile lacks groups"
  where
    hasJump group = case lookupKey "proxies" group of
        Just (Array members) -> String "2-Jump" `elem` members
        _ -> False

decode :: [ByteString.ByteString] -> IO Value
decode linesOfYaml = case Yaml.decodeEither' (ByteString.unlines linesOfYaml) of
    Right value -> pure value
    Left err -> assertFailure (Yaml.prettyPrintParseException err) >> pure Null

lookupKey :: Key -> Value -> Maybe Value
lookupKey key (Object fields) = KeyMap.lookup key fields
lookupKey _ _ = Nothing

outputPaths :: Assertion
outputPaths = do
    defaultOutputPath "profiles/input.yml" @?= "profiles/input-2jump.yml"
    defaultOutputPath "profile" @?= "profile-2jump"
    defaultOutputPath ".profile" @?= ".profile-2jump"
    defaultOutputPath "profile." @?= "profile-2jump."

baseProfile, expectedProfile :: [ByteString.ByteString]
baseProfile =
    [ "proxies:"
    , "  - { name: A, server: example.org, port: 443 }"
    , "  - { name: B, dialer-proxy: DIRECT }"
    , "  - { name: 'C [2-Jump]' }"
    , "  - { server: unnamed.example }"
    , "proxy-groups:"
    , "  - { name: Main, type: select, proxies: [DIRECT, A] }"
    , "  - { name: 'AI Services', type: select, proxies: [A] }"
    , "  - { name: Manual, type: select, proxies: [A] }"
    , "  - { name: Auto, type: url-test, proxies: [A] }"
    , "rules: ['MATCH,Main']"
    , "dns: { enable: true }"
    ]
expectedProfile =
    [ "proxies:"
    , "  - { name: A, server: example.org, port: 443 }"
    , "  - { name: B, dialer-proxy: DIRECT }"
    , "  - { name: 'C [2-Jump]' }"
    , "  - { server: unnamed.example }"
    , "  - { name: 'A [2-Jump]', server: example.org, port: 443, dialer-proxy: First-Jump }"
    , "proxy-groups:"
    , "  - { name: '2-Jump', type: select, proxies: ['A [2-Jump]'] }"
    , "  - { name: First-Jump, type: select, proxies: [DIRECT, A] }"
    , "  - { name: Main, type: select, proxies: ['2-Jump', DIRECT, A] }"
    , "  - { name: 'AI Services', type: select, proxies: ['2-Jump', A] }"
    , "  - { name: Manual, type: select, proxies: [A] }"
    , "  - { name: Auto, type: url-test, proxies: [A] }"
    , "rules: ['MATCH,Main']"
    , "dns: { enable: true }"
    ]
