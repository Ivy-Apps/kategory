-- | A review's judgement, once read against the requirements it reviewed.
module Facts.Requirements.Data.Derived.Judged (Judged (..)) where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (Judgement, Label)

-- | The findings it keeps, as rows, and its verdict on each live requirement.
data Judged = Judged {rows :: Set Label, verdicts :: Map RequirementId Judgement}
    deriving stock (Eq, Show)
