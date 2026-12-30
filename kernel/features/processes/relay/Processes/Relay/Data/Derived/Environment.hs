-- | A process environment (POSIX.1-2024 XBD 8.1): bytes, as the system gives it.
module Processes.Relay.Data.Derived.Environment (
    RawEnvironment,
    Name,
    parseName,
    knownName,
    nameText,
    nameBytes,
    filled,
    utf8Text,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)

-- | Each variable's name and value, as @System.Posix.Env.ByteString@ reads them.
type RawEnvironment = [(ByteString, ByteString)]

-- | A variable's name: not empty, and no @=@ or NUL, which would end it early.
newtype Name = Name Text
    deriving stock (Eq, Ord, Show)

parseName :: Text -> Maybe Name
parseName raw
    | Text.null raw || Text.any (`elem` ['=', '\0']) raw = Nothing
    | otherwise = Just (Name raw)

-- | A name the code itself writes. A wrong one is a bug there, so it throws.
knownName :: Text -> Name
knownName raw =
    fromMaybe (error ("not a variable's name: " <> show raw)) (parseName raw)

nameText :: Name -> Text
nameText (Name name) = name

nameBytes :: Name -> ByteString
nameBytes = encodeUtf8 . nameText

-- | A variable's value. An empty one counts as none.
filled :: RawEnvironment -> Name -> Maybe ByteString
filled environment name = case lookup (nameBytes name) environment of
    Just value | not (ByteString.null value) -> Just value
    _ -> Nothing

-- | The text, when the bytes are strict UTF-8, all that JSON can hold.
utf8Text :: ByteString -> Maybe Text
utf8Text = either (const Nothing) Just . decodeUtf8'
