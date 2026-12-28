-- | What went wrong in a round.
module Shared.Stored.Problem (
    Problem (..),
    problemText,
) where

import Data.Text (Text)
import Shared.Stored.StepArtifact (
    Check (..),
    Label (..),
    VerdictKey (..),
    verdictKeyText,
 )

-- | What went wrong in a loop's round: a review row, an unmet requirement or a failing CI check.
data Problem = Row Label | Unmet VerdictKey | Failing Check
    deriving stock (Eq, Ord, Show)

-- | A problem in words, as a stuck ask or a refusal names it to the lead.
problemText :: Problem -> Text
problemText = \case
    Row (Label label) -> "row " <> label
    Unmet key -> verdictKeyText key <> " not met"
    Failing (Check check) -> "failing " <> check
