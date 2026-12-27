-- | What @gh pr view@ is asked and what it answered.
module Shared.Github.PrView (
    PrView (..),
    PrRef (..),
    prViewFields,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Shared.Stored.StepArtifact (Url (..))

{- | What @gh pr view --json@ 'prViewFields' did: timed out after so many
seconds, failed with its stderr, or printed its JSON.
-}
data PrView = PrViewTimedOut Int | PrViewFailed Text | PrViewPrinted Text
    deriving stock (Eq, Show)

{- | The PR @gh pr view@ reads: the current branch's, or the one a URL
names, which needs no branch checked out.
-}
data PrRef = BranchPr | PrAt Url
    deriving stock (Eq, Show)

-- | The fields 'pullRequestOf' reads, as @gh pr view --json@ takes them.
prViewFields :: Text
prViewFields = "url,baseRefName,baseRefOid,headRefName,isDraft,state"
