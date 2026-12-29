{- | Why a file of the diff is left out of a review's plan: a filter marked
it, or the lead deferred it.
-}
module Facts.Review.Logic.Skip (
    -- * For task owners: import these from their home, then drop them here
    Skip (..),
) where

import Facts.Review.Data.Derived.ReviewView (Skip (..))
