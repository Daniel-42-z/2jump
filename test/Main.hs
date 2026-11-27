{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as ByteString
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import qualified Data.Text as Text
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
                    , select "Main" ["Exit", "Entry"]
                    ]
                ]
        convertProfile (JumpOptions "Entry" "Exit" "(chain)" DefaultGroups) input @?= Right expected
    , testCase "conversion reuses generated proxies" $ do
        converted <- decode expectedProfile
        convertProfile defaults converted @?= Right converted
    , testCase "conversion adds only missing jump group when one is already present" $ do
        input <- decode
            [ "proxies: [{ name: A, server: example.org, port: 443 }]"
            , "proxy-groups:"
            , "  - { name: Main, type: select, proxies: ['2-Jump', DIRECT, A] }"
            , "  - { name: 'AI Services', type: select, proxies: ['First-Jump', A] }"
            ]
        expected <- decode
            [ "proxies:"
            , "  - { name: A, server: example.org, port: 443 }"
            , "  - { name: 'A [2-Jump]', server: example.org, port: 443, dialer-proxy: First-Jump }"
            , "proxy-groups:"
            , "  - { name: '2-Jump', type: select, proxies: ['A [2-Jump]'] }"
            , "  - { name: First-Jump, type: select, proxies: [DIRECT, A] }"
            , "  - { name: Main, type: select, proxies: ['First-Jump', '2-Jump', DIRECT, A] }"
            , "  - { name: 'AI Services', type: select, proxies: ['2-Jump', 'First-Jump', A] }"
            ]
        convertProfile defaults input @?= Right expected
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
    , testCase "single-profile convertProfiles matches convertProfile" $ do
        input <- decode baseProfile
        expected <- decode expectedProfile
        convertProfiles defaults (NamedProfile "Base" input :| []) @?= Right expected
    , testCase "deriveProfileLabels disambiguates colliding basenames" $ do
        deriveProfileLabels ("a/sub.yaml" :| ["b/sub.yaml", "c/other.yml", "d/sub.yaml"])
            @?= ("sub" :| ["sub-2", "other", "sub-3"])
        deriveProfileLabels ("a/sub.yaml" :| ["b/sub-2.yaml", "c/sub.yaml"])
            @?= ("sub" :| ["sub-2", "sub-3"])
    , testCase "multi-profile merge prefixes proxies, updates base groups, and routes per-config DNS" $ do
        first <- decode
            [ "mode: rule"
            , "dns:"
            , "  enable: true"
            , "  default-nameserver: ['223.5.5.5']"
            , "  nameserver: ['https://dns.first.example/dns-query']"
            , "proxies:"
            , "  - { name: '🇭🇰 HK 01', server: hk1.first.example, port: 443 }"
            , "  - { name: 'Relay', server: 1.2.3.4, port: 443 }"
            , "  - { name: 'Chained', server: chain.first.example, port: 443, dialer-proxy: 'Relay' }"
            , "proxy-groups:"
            , "  - { name: Main, type: select, proxies: [DIRECT, '🇭🇰 HK 01', Auto] }"
            , "  - { name: Auto, type: url-test, proxies: ['🇭🇰 HK 01'] }"
            , "rules: ['MATCH,Main']"
            ]
        second <- decode
            [ "dns:"
            , "  default-nameserver: ['223.5.5.5', '119.29.29.29']"
            , "  proxy-server-nameserver: ['https://node.second.example/dns-query']"
            , "  nameserver: ['https://general.second.example/dns-query']"
            , "proxies:"
            , "  - { name: '🇭🇰 HK 01', server: hk1.second.example, port: 443 }"
            , "  - { name: 'IPv6Node', server: '2001:db8::1', port: 443 }"
            , "proxy-groups:"
            , "  - { name: IgnoredGroup, type: select, proxies: ['🇭🇰 HK 01'] }"
            , "rules: ['MATCH,IgnoredGroup']"
            ]
        expected <- decode
            [ "mode: rule"
            , "dns:"
            , "  enable: true"
            , "  default-nameserver: ['223.5.5.5', '119.29.29.29']"
            , "  nameserver: ['https://dns.first.example/dns-query']"
            , "  proxy-server-nameserver: ['https://dns.first.example/dns-query']"
            , "  proxy-server-nameserver-policy:"
            , "    hk1.first.example: ['https://dns.first.example/dns-query']"
            , "    chain.first.example: ['https://dns.first.example/dns-query']"
            , "    hk1.second.example: ['https://node.second.example/dns-query']"
            , "proxies:"
            , "  - { name: '[First] 🇭🇰 HK 01', server: hk1.first.example, port: 443 }"
            , "  - { name: '[First] Relay', server: 1.2.3.4, port: 443 }"
            , "  - { name: '[First] Chained', server: chain.first.example, port: 443, dialer-proxy: '[First] Relay' }"
            , "  - { name: '[Second] 🇭🇰 HK 01', server: hk1.second.example, port: 443 }"
            , "  - { name: '[Second] IPv6Node', server: '2001:db8::1', port: 443 }"
            , "  - { name: '[First] 🇭🇰 HK 01 [2-Jump]', server: hk1.first.example, port: 443, dialer-proxy: First-Jump }"
            , "  - { name: '[First] Relay [2-Jump]', server: 1.2.3.4, port: 443, dialer-proxy: First-Jump }"
            , "  - { name: '[Second] 🇭🇰 HK 01 [2-Jump]', server: hk1.second.example, port: 443, dialer-proxy: First-Jump }"
            , "  - { name: '[Second] IPv6Node [2-Jump]', server: '2001:db8::1', port: 443, dialer-proxy: First-Jump }"
            , "proxy-groups:"
            , "  - name: 2-Jump"
            , "    type: select"
            , "    proxies:"
            , "      - '[First] 🇭🇰 HK 01 [2-Jump]'"
            , "      - '[First] Relay [2-Jump]'"
            , "      - '[Second] 🇭🇰 HK 01 [2-Jump]'"
            , "      - '[Second] IPv6Node [2-Jump]'"
            , "  - name: First-Jump"
            , "    type: select"
            , "    proxies:"
            , "      - DIRECT"
            , "      - '[First] 🇭🇰 HK 01'"
            , "      - '[First] Relay'"
            , "      - '[Second] 🇭🇰 HK 01'"
            , "      - '[Second] IPv6Node'"
            , "  - { name: Main, type: select, proxies: ['2-Jump', 'First-Jump', DIRECT, '[First] 🇭🇰 HK 01', Auto] }"
            , "  - { name: Auto, type: url-test, proxies: ['[First] 🇭🇰 HK 01'] }"
            , "rules: ['MATCH,Main']"
            ]
        convertProfiles defaults (NamedProfile "First" first :| [NamedProfile "Second" second])
            @?= Right expected
    , testCase "multi-profile merge merges nameservers for shared server domains and handles missing dns" $ do
        first <- decode
            [ "proxies: [{ name: A, server: shared.example, port: 443 }]"
            , "proxy-groups: [{ name: Main, type: select, proxies: [A] }]"
            ]
        second <- decode
            [ "dns:"
            , "  default-nameserver: ['8.8.8.8']"
            , "  nameserver: ['https://dns2.example/dns-query']"
            , "proxies: [{ name: B, server: shared.example, port: 443 }]"
            ]
        third <- decode
            [ "dns:"
            , "  nameserver: ['https://dns3.example/dns-query', 'https://dns2.example/dns-query']"
            , "proxies: [{ name: C, server: SHARED.EXAMPLE., port: 443 }]"
            ]
        merged <- either fail pure $ convertProfiles defaults
            (NamedProfile "One" first :| [NamedProfile "Two" second, NamedProfile "Three" third])
        expectedDns <- decode
            [ "enable: true"
            , "default-nameserver: ['8.8.8.8']"
            , "proxy-server-nameserver: ['8.8.8.8']"
            , "proxy-server-nameserver-policy:"
            , "  shared.example:"
            , "    - 'https://dns2.example/dns-query'"
            , "    - 'https://dns3.example/dns-query'"
            ]
        lookupKey "dns" merged @?= Just expectedDns
    , testCase "multi-profile merge rejects duplicate proxy names within a single config" $ do
        first <- decode
            [ "proxies: [{ name: A, server: a.example }, { name: A, server: b.example }]"
            , "proxy-groups: []"
            ]
        second <- decode ["proxies: [{ name: B, server: c.example }]"]
        convertProfiles defaults (NamedProfile "One" first :| [NamedProfile "Two" second])
            @?= Left "[One] duplicate proxy name: A"
    , testCase "multi-profile merge works with custom rules" $ do
        first <- decode
            [ "proxies: [{ name: A, server: a.example }]"
            , "proxy-groups: [{ name: Main, type: select, proxies: [A] }]"
            , "rules: ['MATCH,Main']"
            ]
        second <- decode ["proxies: [{ name: B, server: b.example }]"]
        let result = convertProfiles defaults (NamedProfile "One" first :| [NamedProfile "Two" second])
                >>= mergeRules [["DOMAIN,example.org,2-Jump"]]
        fmap (lookupKey "rules") result
            @?= Right (Just (Array (foldMap pure [String "DOMAIN,example.org,2-Jump", String "MATCH,Main"])))
    , testCase "mergeProfiles merges configs and rules without adding 2-jump" $ do
        first <- decode
            [ "dns:"
            , "  enable: true"
            , "  nameserver: ['https://dns1.example/dns-query']"
            , "proxies: [{ name: A, server: a.example, port: 443 }]"
            , "proxy-groups: [{ name: Main, type: select, proxies: [DIRECT, A] }]"
            , "rules: ['MATCH,Main']"
            ]
        second <- decode
            [ "dns:"
            , "  nameserver: ['https://dns2.example/dns-query']"
            , "proxies: [{ name: B, server: b.example, port: 443 }]"
            ]
        expected <- decode
            [ "dns:"
            , "  enable: true"
            , "  nameserver: ['https://dns1.example/dns-query']"
            , "  proxy-server-nameserver: ['https://dns1.example/dns-query']"
            , "  proxy-server-nameserver-policy:"
            , "    a.example: ['https://dns1.example/dns-query']"
            , "    b.example: ['https://dns2.example/dns-query']"
            , "proxies:"
            , "  - { name: '[One] A', server: a.example, port: 443 }"
            , "  - { name: '[Two] B', server: b.example, port: 443 }"
            , "proxy-groups:"
            , "  - { name: Main, type: select, proxies: [DIRECT, '[One] A'] }"
            , "rules:"
            , "  - 'DOMAIN,example.org,Main'"
            , "  - 'MATCH,Main'"
            ]
        let merged = mergeProfiles (NamedProfile "One" first :| [NamedProfile "Two" second])
                >>= mergeRules [["DOMAIN,example.org,Main"]]
        merged @?= Right expected
    , testCase "mergeProfiles leaves single profile unchanged before rule merging" $ do
        input <- decode baseProfile
        mergeProfiles (NamedProfile "Base" input :| []) @?= Right input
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
        Just (Array members) -> String "2-Jump" `elem` members && String "First-Jump" `elem` members
        _ -> False

decode :: [Text] -> IO Value
decode linesOfYaml = case Yaml.decodeEither' (Text.encodeUtf8 (Text.unlines linesOfYaml)) of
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
    defaultMergedOutputPath "profiles/input.yml" @?= "profiles/input-merged.yml"
    defaultMergedOutputPath "profile" @?= "profile-merged"

baseProfile, expectedProfile :: [Text]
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
    , "  - { name: Main, type: select, proxies: ['2-Jump', 'First-Jump', DIRECT, A] }"
    , "  - { name: 'AI Services', type: select, proxies: ['2-Jump', 'First-Jump', A] }"
    , "  - { name: Manual, type: select, proxies: [A] }"
    , "  - { name: Auto, type: url-test, proxies: [A] }"
    , "rules: ['MATCH,Main']"
    , "dns: { enable: true }"
    ]
