{- | The run's notes after one more event. Called only once
"Facts.Notes.Logic.Decide" took the event, so it refuses nothing.
-}
module Facts.Notes.Logic.Evolve (evolve) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Notes.Data.Derived.State (Notes (..), Stopgap (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (AutonomousInstruction),
 )
import Facts.Notes.Data.Stored.Retier (Retier (..))
import Facts.Notes.Logic.Mode (autonomousNow)
import Numeric.Natural (Natural)
import Shared.Stored.Tier (Tier (Core))

-- | The notes after the event logged at this seq.
evolve :: Notes -> Natural -> NoteEvent -> Notes
evolve notes n = \case
    ArtifactLogged _ _ _ _ tier -> tiered n tier
    Noted _ _ _ tier -> tiered n tier
    -- An instruction moved stays in 'instructions', which proves what the user said.
    Retiered target retier -> case retier of
        Ranked tier _ -> tiered target tier
        Fixed tier _ -> tiered target tier
        MergedUnder _ -> notes
    {- A line of the autonomous mode ends the mode's older one too, so at most
    one is in force and one line always turns the mode off. -}
    Instructed instruction replaces ->
        let ended =
                Set.fromList $
                    toList replaces
                        <> [ mode
                           | instruction.kind == AutonomousInstruction
                           , mode <- toList (autonomousNow notes.instructions)
                           ]
         in notes
                { instructions =
                    Map.insert n instruction (Map.withoutKeys notes.instructions ended)
                , -- Core whatever tier the one it replaces had: new words are read once before they move.
                  tiers = Map.insert n Core (Map.withoutKeys notes.tiers ended)
                }
    StopgapSet at value reason ->
        notes {stopgaps = Map.insert at (Stopgap n value reason) notes.stopgaps}
    StopgapUnset at _ -> notes {stopgaps = Map.delete at notes.stopgaps}
    UserMessage _ -> notes
    FactLogged _ -> notes
  where
    tiered item tier = notes {tiers = Map.insert item tier notes.tiers}
