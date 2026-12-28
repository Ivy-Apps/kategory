-- | Text copied from a line.
module Shared.Stored.Quote (
    Quote (..),
) where

import Shared.Stored.StepArtifact (NonBlank)

-- | Text the verifier copied from the evidence's line: one line, not blank.
newtype Quote = Quote NonBlank
    deriving stock (Eq, Show)
