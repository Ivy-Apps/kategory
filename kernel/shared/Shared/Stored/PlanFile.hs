-- | A plan's file as it was read once.
module Shared.Stored.PlanFile (
    PlanFile (..),
) where

import Shared.Stored.Artifact (AbsPath, Sha256)

-- | A plan as it was read once: its path and what it held.
data PlanFile = PlanFile {path :: AbsPath, sha256 :: Sha256}
    deriving stock (Eq, Show)
