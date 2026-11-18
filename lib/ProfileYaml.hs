{-# LANGUAGE OverloadedStrings #-}

module ProfileYaml (encodeProfile) where

import Data.Aeson (Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import Data.Char (isControl)
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Lazy.Encoding as LazyText
import qualified Data.YAML as HsYaml
import qualified Data.YAML.Event as Event
import qualified Data.YAML.Schema as Schema
import qualified Data.Yaml as Yaml

-- libyaml escapes characters outside the Basic Multilingual Plane.
encodeProfile :: Value -> ByteString
encodeProfile value =
    LazyBytes.toStrict . LazyText.encodeUtf8 . Event.writeEventsText $
        Event.StreamStart : Event.DocumentStart Event.NoDirEndMarker :
        valueEvents value [Event.DocumentEnd False, Event.StreamEnd]

valueEvents :: Value -> [Event.Event] -> [Event.Event]
valueEvents (Object fields) rest =
    Event.MappingStart Nothing Event.untagged Event.Block :
    KeyMap.foldrWithKey fieldEvents (Event.MappingEnd : rest) fields
  where
    fieldEvents key value tailEvents =
        stringEvent (Key.toText key) : valueEvents value tailEvents
valueEvents (Array values) rest =
    Event.SequenceStart Nothing Event.untagged Event.Block :
    foldr valueEvents (Event.SequenceEnd : rest) values
valueEvents (String value) rest = stringEvent value : rest
valueEvents value rest = scalar Event.Plain (Text.decodeUtf8 jsonScalar) : rest
  where
    jsonScalar = LazyBytes.toStrict (Aeson.encode value)

stringEvent :: Text -> Event.Event
stringEvent text = scalar style text
  where
    style = case Schema.schemaEncoderScalar Schema.coreSchemaEncoder (HsYaml.SStr text) of
        Right (_, Event.Plain, _)
            | text /= "<<" && not (Yaml.isSpecialString text) -> Event.Plain
        -- Single quotes keep joiners and emoji tag characters literal on one line.
        _ | Text.any (> '\xffff') text && Text.all canQuoteLiterally text -> Event.SingleQuoted
          | otherwise -> Event.DoubleQuoted

canQuoteLiterally :: Char -> Bool
canQuoteLiterally char =
    not (isControl char) && char `notElem` ['\x2028', '\x2029', '\xfeff', '\xfffe', '\xffff']

scalar :: Event.ScalarStyle -> Text -> Event.Event
scalar = Event.Scalar Nothing Event.untagged
