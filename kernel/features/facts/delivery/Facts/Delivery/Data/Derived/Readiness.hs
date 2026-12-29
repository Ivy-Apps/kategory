-- | Where a pull request stands on GitHub, read from it and never saved.
module Facts.Delivery.Data.Derived.Readiness (Readiness (..)) where

-- | Where the PR stands on GitHub: open as a draft or ready for review, or over.
data Readiness = IsDraft | IsReady | IsMerged | IsClosed
    deriving stock (Eq, Show)
