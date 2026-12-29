{- | The run's requirements after one more event. Called only once
"Facts.Requirements.Logic.Decide" took the event, so it refuses nothing.
-}
module Facts.Requirements.Logic.Evolve (evolve) where

import Data.Map.Strict qualified as Map
import Facts.Requirements.Data.Derived.State (
    Entry (..),
    Requirements (..),
    Versioned (..),
 )
import Facts.Requirements.Data.Stored.Event (RequirementEvent (..))
import Facts.Requirements.Data.Stored.Requirement (Requirement (..))
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.StepArtifact (NonBlank)

evolve :: Requirements -> RequirementEvent -> Requirements
evolve (Requirements entries) =
    Requirements . \case
        RequirementAdded rid requirement ->
            Map.insert rid (Live (Versioned (Version 1) requirement)) entries
        RequirementChanged rid text -> Map.adjust (reworded text) rid entries
        RequirementDropped rid -> Map.adjust (const Tombstone) rid entries

-- | The text at its next version. The text it has already holds as it is.
reworded :: NonBlank -> Entry -> Entry
reworded text = \case
    Live versioned@(Versioned (Version n) requirement)
        | requirement.text == text -> Live versioned
        | otherwise -> Live (Versioned (Version (n + 1)) requirement {text})
    Tombstone -> Tombstone
