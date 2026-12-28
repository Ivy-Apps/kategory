-- | A label a run puts on what it logs.
module Shared.Stored.RunLabel (
    RunLabel,
    parseRunLabel,
    runLabelText,
) where

import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import Data.Text qualified as Text

{- | A label on a note, question or artifact, which a later read selects by
(@state sql@ over @labels@). Its syntax is a Kubernetes label value's, though
never empty: 1 to 63 ASCII letters, digits, @-@, @_@ or @.@, a letter or digit
at each end. Case counts. Built by 'parseRunLabel' alone. Named apart from
the @Label@ of a summand in a flow ("Engine.Graph.Flow") and of a picked
row ('Label').
-}
newtype RunLabel = RunLabel Text
    deriving stock (Eq, Ord, Show)

parseRunLabel :: Text -> Maybe RunLabel
parseRunLabel raw = case (Text.uncons raw, Text.unsnoc raw) of
    (Just (first, _), Just (_, final))
        | Text.length raw <= 63
        , alphaNum first
        , alphaNum final
        , Text.all inner raw ->
            Just (RunLabel raw)
    _ -> Nothing
  where
    alphaNum c = isAscii c && isAlphaNum c
    inner c = alphaNum c || c `elem` ['-', '_', '.']

runLabelText :: RunLabel -> Text
runLabelText (RunLabel text) = text
