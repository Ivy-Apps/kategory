-- | Which events of a note are taken, and why one is refused.
module Facts.Notes.Logic.DecideSpec (spec) where

import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (Notes (..), Refusal (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Notes.Logic.Decide (decide)
import Facts.Notes.Testlib.NotesGen (genNoteEvent, genNotes, genSeq)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Tier (Tier (..))
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a note's event" $ do
    it "archives a goal that has no tier yet, and gives it no other tier" $
        map (decide [2] none . Retiered 2) [Archive, Useful, Core]
            `shouldBe` [Right (), Left (UnknownItem 2), Left (UnknownItem 2)]

    it "names the new instruction's kind and those in force when it replaces none" $
        decide
            []
            none {instructions = Map.fromList [(3, goal), (6, goal)]}
            (Instructed rule (Just 4))
            `shouldBe` Left (NoActiveInstruction 4 RuleInstruction [3, 6])

    it
        "refusal: only a retier of no item, a replace of no instruction in force and one of the mode by neither a rule nor the mode are refused"
        . hedgehog
        $ do
            notes <- forAll genNotes
            goals <- forAll (Gen.list (Range.linear 0 3) genSeq)
            event <- forAll genNoteEvent
            let inForce =
                    [ n
                    | (n, instruction) <- Map.toList notes.instructions
                    , instruction.kind /= AutonomousInstruction
                    ]
                endsMode kind = kind `elem` [AutonomousInstruction, RuleInstruction]
                refused = case event of
                    Retiered n Archive | n `elem` goals -> Nothing
                    Retiered n _
                        | n `elem` Map.keys notes.tiers -> Nothing
                        | otherwise -> Just (UnknownItem n)
                    Instructed _ Nothing -> Nothing
                    Instructed instruction (Just n)
                        | n `elem` inForce -> Nothing
                        | endsMode instruction.kind
                        , n `elem` Map.keys notes.instructions ->
                            Nothing
                        | otherwise -> Just (NoActiveInstruction n instruction.kind inForce)
                    ArtifactLogged {} -> Nothing
                    Noted {} -> Nothing
                    StopgapSet {} -> Nothing
                    StopgapUnset _ _ -> Nothing
            cover 3 "no item" (or [True | Just (UnknownItem _) <- [refused]])
            cover
                2
                "no instruction in force"
                (or [True | Just NoActiveInstruction {} <- [refused]])
            cover 30 "taken" (null refused)
            either Just (const Nothing) (decide goals notes event) === refused
  where
    none = Notes Map.empty Map.empty Map.empty
    goal = Instruction GoalInstruction (verbatim "ship it") Nothing
    rule = Instruction RuleInstruction (verbatim "no new verb") Nothing
