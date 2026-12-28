-- | How the evals read a file that is one JSON object (RFC 8259).
module Processes.Evals.View.JsonObject (readObject) where

import Data.Aeson (Object, eitherDecodeStrict, withObject)
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text

-- | What the object holds, or why the parser refused it. The name is for its error alone.
readObject :: String -> (Object -> Parser a) -> ByteString -> Either Text a
readObject name parser bytes =
    first Text.pack $
        eitherDecodeStrict bytes >>= parseEither (withObject name parser)
