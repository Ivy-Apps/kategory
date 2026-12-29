{- | Parsers of one argument's text whose refusal is words alone: the command
that takes the argument adds its usage. 'Shared.Arguments' holds those that
refuse with a whole failure.
-}
module Shared.ArgumentText (
    known,
    commitSha,
    seqOf,
    oneLine,
    because,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Shared.Stored.Id (parseSeq)
import Shared.Stored.StepArtifact (
    NonBlank,
    Sha,
    parseNonBlank,
    parseSha,
    shaRule,
 )

-- | The value this parser takes, or that there is no such one.
known :: Text -> (Text -> Maybe a) -> Text -> Either Text a
known what parse raw = maybe (Left ("no " <> what <> " " <> raw)) Right (parse raw)

commitSha :: Text -> Either Text Sha
commitSha raw = maybe (Left (raw <> " is not " <> shaRule)) Right (parseSha raw)

-- | A line's seq in the run's log.
seqOf :: Text -> Either Text Natural
seqOf raw =
    maybe
        (Left (raw <> " is no seq: a line's number in the log"))
        Right
        (parseSeq raw)

oneLine :: Text -> Text -> Either Text NonBlank
oneLine what = maybe (Left (what <> ", one line")) Right . parseNonBlank

-- | The reason a lead gives, its words joined back.
because :: [Text] -> Either Text Text
because = \case
    [] -> Left "why"
    why -> Right (Text.unwords why)
