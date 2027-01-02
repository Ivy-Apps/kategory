{- | Text in double quotes, with the two escapes that keep a quote inside it
apart from the one that ends it: @\\"@ and @\\\\@, as a JSON string body has
them (RFC 8259 section 7). Any other backslash is itself.
-}
module Shared.Quoted (
    quoted,
    unescaped,
    withoutEscapes,
) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | The text in quotes, each quote and backslash in it escaped.
quoted :: Text -> Text
quoted text = "\"" <> escaped text <> "\""
  where
    escaped = Text.replace "\"" "\\\"" . Text.replace "\\" "\\\\"

-- | Undoes the two escapes, in one left-to-right pass.
unescaped :: Text -> Text
unescaped = Text.pack . go . Text.unpack
  where
    go = \case
        '\\' : '\\' : rest -> '\\' : go rest
        '\\' : '"' : rest -> '"' : go rest
        char : rest -> char : go rest
        [] -> []

-- | The text with each escape hidden, so that every quote left in it is a bare one.
withoutEscapes :: Text -> Text
withoutEscapes = Text.replace "\\\"" "_" . Text.replace "\\\\" "_"
