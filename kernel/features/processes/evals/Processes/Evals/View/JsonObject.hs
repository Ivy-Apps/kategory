-- | How the evals read a file that is one JSON object (RFC 8259).
module Processes.Evals.View.JsonObject (readObject, parseObject) where

import Data.Aeson (Object, Value, eitherDecodeStrict, withObject)
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text

-- | What the object holds, or why the parser refused it. The name is for its error alone.
readObject :: String -> (Object -> Parser a) -> ByteString -> Either Text a
readObject name parser = parseObject name parser . eitherDecodeStrict

-- | The same, of a file already decoded: aeson words some errors apart for bytes and for text.
parseObject ::
    String -> (Object -> Parser a) -> Either String Value -> Either Text a
parseObject name parser decoded =
    first Text.pack $ decoded >>= parseEither (withObject name parser)
