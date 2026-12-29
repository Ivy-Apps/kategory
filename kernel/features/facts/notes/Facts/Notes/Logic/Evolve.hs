{- | The run's notes after one more event. Called only once
"Facts.Notes.Logic.Decide" took the event, so it refuses nothing.
-}
module Facts.Notes.Logic.Evolve (evolve) where

import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (Notes (..), Stopgap (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Numeric.Natural (Natural)
import Shared.Stored.Tier (Tier (Core))

-- | The notes after the event logged at this seq.
evolve :: Notes -> Natural -> NoteEvent -> Notes
evolve notes n = \case
    ArtifactLogged _ _ _ _ tier -> tiered n tier
    Noted _ _ _ tier -> tiered n tier
    -- An instruction moved stays in 'instructions', which proves what the user said.
    Retiered target tier -> tiered target tier
    Instructed instruction replaces ->
        notes
            { instructions = Map.insert n instruction (without replaces notes.instructions)
            , -- Core whatever tier the one it replaces had: new words are read once before they move.
              tiers = Map.insert n Core (without replaces notes.tiers)
            }
    StopgapSet at value reason ->
        notes {stopgaps = Map.insert at (Stopgap n value reason) notes.stopgaps}
    StopgapUnset at _ -> notes {stopgaps = Map.delete at notes.stopgaps}
  where
    tiered item tier = notes {tiers = Map.insert item tier notes.tiers}
    without = maybe id Map.delete
