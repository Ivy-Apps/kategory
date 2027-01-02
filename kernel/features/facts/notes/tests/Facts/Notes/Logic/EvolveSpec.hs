{- | What an event leaves of a run's notes: it writes its own entry, and no other.
It holds for a refused event too, as 'evolve' is total, so none is filtered out.
-}
module Facts.Notes.Logic.EvolveSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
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
import Facts.Notes.Logic.Evolve (evolve)
import Facts.Notes.Testlib.NotesGen (genNoteEvent, genNotes, genRetier, genSeq)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Shared.Stored.Tier (Tier (Core))
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the notes after an event" $ do
    it "own entry: the event writes the entry it names, at the seq that logged it"
        . hedgehog
        $ do
            before <- forAll genNotes
            event <- forAll genNoteEvent
            let after = evolve before logged event
            case event of
                ArtifactLogged _ _ _ _ tier -> Map.lookup logged after.memory.places === Just (Own tier)
                Noted _ _ _ tier -> Map.lookup logged after.memory.places === Just (Own tier)
                Retiered target (Ranked tier _) -> Map.lookup target after.memory.places === Just (Own tier)
                Retiered target (Fixed tier text) -> do
                    Map.lookup target after.memory.places === Just (Own tier)
                    Map.lookup target after.memory.fixes === Just text
                Retiered n (MergedUnder target) -> Map.lookup n after.memory.places === Just (Under target)
                -- Core whatever tier the one it replaces had.
                Instructed instruction _ ->
                    (Map.lookup logged after.instructions, Map.lookup logged after.memory.places)
                        === (Just instruction, Just (Own Core))
                StopgapSet at value reason ->
                    Map.lookup at after.stopgaps === Just (Stopgap logged value reason)
                StopgapUnset at _ -> Map.lookup at after.stopgaps === Nothing
                UserMessage message -> Map.lookup logged after.memory.items === Just (Captured (Said message))
                FactLogged fact -> Map.lookup logged after.memory.items === Just (Captured (Found fact))

    it "others: every entry the event does not name stays as it was"
        . hedgehog
        $ do
            before <- forAll genNotes
            event <- forAll genNoteEvent
            let after = evolve before logged event
                rest notes = case event of
                    ArtifactLogged {} -> without [logged] notes
                    Noted {} -> without [logged] notes
                    Retiered target _ -> without [target] notes
                    Instructed instruction replaces ->
                        let ended = logged : maybeToList replaces <> olderMode instruction before
                            bare = without ended notes
                         in bare
                                { memory =
                                    bare.memory
                                        { items = notes.memory.items
                                        , places = Map.filter (`notElem` map Under ended) bare.memory.places
                                        }
                                , instructions = Map.withoutKeys notes.instructions (Set.fromList ended)
                                }
                    StopgapSet at _ _ -> notes {stopgaps = Map.delete at notes.stopgaps}
                    StopgapUnset at _ -> notes {stopgaps = Map.delete at notes.stopgaps}
                    UserMessage _ -> without [logged] notes
                    FactLogged _ -> without [logged] notes
            rest after === rest before

    it "replace: the instruction replaced is gone, and its tier with it" . hedgehog $ do
        before <- forAll genNotes
        event <- forAll genNoteEvent
        let after = evolve before logged event
            replaced = case event of
                Instructed _ replaces -> replaces
                ArtifactLogged {} -> Nothing
                Noted {} -> Nothing
                Retiered _ _ -> Nothing
                StopgapSet {} -> Nothing
                StopgapUnset _ _ -> Nothing
                UserMessage _ -> Nothing
                FactLogged _ -> Nothing
        cover 2 "an instruction replaced" (isJust replaced)
        fmap
            (\old -> (Map.lookup old after.instructions, Map.lookup old after.memory.places))
            replaced
            === ((Nothing, Nothing) <$ replaced)

    it "mode: a line of the autonomous mode ends the mode's older one, and its tier"
        . hedgehog
        $ do
            before <- forAll genNotes
            replaces <- forAll (Gen.maybe genSeq)
            let after = evolve before logged (Instructed mode replaces)
                older = olderMode mode before
            cover 10 "an older mode ended" (not (null older))
            [ n
              | n <- older
              , Map.member n after.instructions || Map.member n after.memory.places
              ]
                === []
    it "original: a fix or a merge leaves each line's own words as logged"
        . hedgehog
        $ do
            before <- forAll genNotes
            n <- forAll genSeq
            retier <- forAll (genRetier genSeq)
            let after = evolve before logged (Retiered n retier)
            (after.memory.items, after.instructions)
                === (before.memory.items, before.instructions)
  where
    without seqs notes =
        notes
            { memory =
                Memory
                    { items = Map.withoutKeys notes.memory.items (gone seqs)
                    , places = Map.withoutKeys notes.memory.places (gone seqs)
                    , fixes = Map.withoutKeys notes.memory.fixes (gone seqs)
                    }
            }
    gone = Set.fromList
    mode = Instruction AutonomousInstruction (verbatim "go on") Nothing
    olderMode instruction notes =
        [ n
        | instruction.kind == AutonomousInstruction
        , (n, old) <- Map.toList notes.instructions
        , old.kind == AutonomousInstruction
        ]
    -- Past every seq the notes hold.
    logged = 7
