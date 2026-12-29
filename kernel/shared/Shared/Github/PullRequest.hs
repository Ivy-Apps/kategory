-- | A pull request as GitHub tells it, never saved.
module Shared.Github.PullRequest (
    PrState (..),
    parsePrState,
    PrBranches (..),
) where

import Data.Text (Text)
import Shared.Stored.StepArtifact (Branch)

data PrState = OpenPr | ClosedPr | MergedPr
    deriving stock (Eq, Show)

-- | A GraphQL @PullRequestState@.
parsePrState :: Text -> Maybe PrState
parsePrState = \case
    "OPEN" -> Just OpenPr
    "CLOSED" -> Just ClosedPr
    "MERGED" -> Just MergedPr
    _ -> Nothing

-- | The branches of a pull request: its own, and the one it merges into.
data PrBranches = PrBranches {head :: Branch, base :: Branch}
    deriving stock (Eq, Show)
