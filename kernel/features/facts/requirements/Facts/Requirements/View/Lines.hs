-- | The requirements as text: the file a reviewer reads, and one's status line.
module Facts.Requirements.View.Lines (markdown, statusLine) where

import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Facts.Requirements.Data.Derived.State (
    Entry (..),
    Requirements (..),
    Versioned (..),
    live,
 )
import Facts.Requirements.Data.Stored.Requirement (Requirement (..))
import Shared.Stored.RequirementId (
    RequirementId,
    atVersionText,
    requirementIdText,
 )
import Shared.Stored.StepArtifact (nonBlankText)

{- | The file the review-lead reads: a line per live requirement, @- R1
(v2): <text>@; with none, @no requirements@, which it reads as none.
-}
markdown :: Requirements -> Text
markdown requirements = case live requirements of
    [] -> "no requirements\n"
    rows -> foldMap (\(rid, versioned) -> "- " <> row rid versioned <> "\n") rows

{- | Where the id's requirement stands, one line: @R1 (v2): <text>@, or
@R1 dropped@; none for an id never taken.
-}
statusLine :: Requirements -> RequirementId -> Maybe Text
statusLine (Requirements entries) rid =
    Map.lookup rid entries <&> \case
        Live versioned -> row rid versioned
        Tombstone -> requirementIdText rid <> " dropped"

row :: RequirementId -> Versioned -> Text
row rid versioned =
    atVersionText rid versioned.version
        <> ": "
        <> nonBlankText versioned.requirement.text
