-- | What the user has yet to do by hand.
module Facts.Questions.Data.Stored.Need (
    Need (..),
) where

import Data.Set (Set)
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Id (TaskRef (..))
import Shared.Stored.StepArtifact (NonBlank)

{- | What the user must do by hand, the tasks it holds up, by their
breakdowns, and where to do it, if a URL says.
-}
data Need = Need {text :: NonBlank, blocks :: Set TaskRef, url :: Maybe Uri}
    deriving stock (Eq, Show)
