{- | Why a file of the diff is left out of a review's plan: a filter marked
it, or the lead deferred it.
-}
module Facts.Review.Logic.Skip (
    Skip (..),
) where

import Shared.Stored.StepArtifact (NonBlank)
import Facts.Review.Data.Stored.SourceA (Filter (..), filterName)

-- | Why a file is out of the plan: a filter marked it, or the lead deferred it for a reason.
data Skip = Filtered Filter | Deferred NonBlank
    deriving stock (Eq, Show)
