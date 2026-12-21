module Olog.Slug (Slug, parseSlug, slugText) where

import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import Data.Text qualified as Text

{- | An olog's name: its directory under the data dir and its URL path
segment. 1 to 63 ASCII letters, digits, @-@, @_@ or @.@, a letter or digit
at each end, so it is safe in a path and a URL with no escaping, and never
@.@ or @..@. The rule is the kernel's run label's
(programs/agents/kernel/run/State/Run/Event.hs, @parseRunLabel@), restated
since olog is its own package: an agent names an olog as it names a label.
Built by 'parseSlug' alone.
-}
newtype Slug = Slug Text
    deriving stock (Eq, Ord, Show)

parseSlug :: Text -> Maybe Slug
parseSlug raw = case (Text.uncons raw, Text.unsnoc raw) of
    (Just (first, _), Just (_, final))
        | Text.length raw <= 63
        , alphaNum first
        , alphaNum final
        , Text.all inner raw ->
            Just (Slug raw)
    _ -> Nothing
  where
    alphaNum c = isAscii c && isAlphaNum c
    inner c = alphaNum c || c `elem` ['-', '_', '.']

slugText :: Slug -> Text
slugText (Slug text) = text
