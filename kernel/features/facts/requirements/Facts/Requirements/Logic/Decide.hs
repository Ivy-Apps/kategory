{- | Whether a logged line about a requirement is taken. It judges on replay
too, not only before an append: an old run keeps the refusals it had.
-}
module Facts.Requirements.Logic.Decide (
    decide,
    added,
    changed,
    dropped,
) where

import Control.Monad (void, when)
import Data.Map.Strict qualified as Map
import Facts.Requirements.Data.Derived.State (
    Refusal (..),
    Requirements (..),
    liveAt,
 )
import Facts.Requirements.Data.Stored.Event (RequirementEvent (..))
import Facts.Requirements.Data.Stored.Requirement (Requirement)
import Facts.Requirements.Logic.Evolve (evolve)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (NonBlank)

-- | A requirement joins at its first version, under an id none had.
added ::
    RequirementId -> Requirement -> Requirements -> Either Refusal Requirements
added rid = taken . RequirementAdded rid

-- | A live requirement's text from here on.
changed ::
    RequirementId -> NonBlank -> Requirements -> Either Refusal Requirements
changed rid = taken . RequirementChanged rid

-- | A live requirement leaves. One dropped already stays so.
dropped :: RequirementId -> Requirements -> Either Refusal Requirements
dropped = taken . RequirementDropped

-- | The requirements after the event, when it is taken.
taken :: RequirementEvent -> Requirements -> Either Refusal Requirements
taken event requirements = evolve requirements event <$ decide requirements event

decide :: Requirements -> RequirementEvent -> Either Refusal ()
decide requirements@(Requirements entries) = \case
    RequirementAdded rid _ -> when (Map.member rid entries) $ Left (Taken rid)
    RequirementChanged rid _ -> void (liveAt rid requirements)
    RequirementDropped rid -> when (Map.notMember rid entries) $ Left (Unknown rid)
