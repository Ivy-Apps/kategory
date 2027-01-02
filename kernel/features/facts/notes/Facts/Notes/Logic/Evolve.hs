{- | The run's notes after one more event. Called only once
"Facts.Notes.Logic.Decide" took the event, so it refuses nothing.
-}
module Facts.Notes.Logic.Evolve (evolve, decided) where

import Data.Foldable (toList)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Facts.Notes.Data.Derived.State (
    Captured (..),
    Item (..),
    Memory (..),
    Notes (..),
    Place (..),
    Stopgap (..),
 )
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (AutonomousInstruction),
 )
import Facts.Notes.Data.Stored.Retier (Retier (..))
import Facts.Notes.Logic.Mode (autonomousNow)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (FileArtifact (..))
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Tier (Tier (Core))

-- | The notes after the event logged at this seq.
evolve :: Notes -> Natural -> NoteEvent -> Notes
evolve notes n = \case
    ArtifactLogged artifact _ _ _ tier -> remember (logged (itemOf artifact) (Own tier))
    Noted _ _ _ tier -> remember (logged Plain (Own tier))
    -- An instruction moved stays in 'instructions', which proves what the user said.
    Retiered target retier -> case retier of
        Ranked tier _ -> remember (placed target (Own tier))
        Fixed tier text ->
            remember
                (placed target (Own tier))
                    { fixes = Map.insert target text notes.memory.fixes
                    }
        MergedUnder newer -> remember (placed target (Under newer))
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
                  memory =
                    notes.memory
                        { places =
                            Map.insert n (Own Core) $
                                over ended <$> Map.withoutKeys notes.memory.places ended
                        , fixes = Map.withoutKeys notes.memory.fixes ended
                        }
                }
    StopgapSet at value reason ->
        notes {stopgaps = Map.insert at (Stopgap n value reason) notes.stopgaps}
    StopgapUnset at _ -> notes {stopgaps = Map.delete at notes.stopgaps}
    UserMessage message -> remember (captured (Said message))
    FactLogged fact -> remember (captured (Found fact))
  where
    remember memory = notes {memory}
    captured what = notes.memory {items = Map.insert n (Captured what) notes.memory.items}
    logged item place = (placed n place) {items = Map.insert n item notes.memory.items}
    placed item place = notes.memory {places = Map.insert item place notes.memory.places}
    itemOf = \case
        Artifact.File file -> File file.kind
        Artifact.Url _ _ -> Plain
    -- What stood under a line stands under the one that replaces it.
    over ended = \case
        Under target | Set.member target ended -> Under n
        place -> place

-- | The memory after an answer or a ruling logged at this seq: core until it is moved.
decided :: Natural -> Memory -> Memory
decided n memory =
    memory
        { items = Map.insert n Decision memory.items
        , places = Map.insert n (Own Core) memory.places
        }
