-- | Which events of a note are taken, and why one is refused.
module Facts.Notes.Logic.DecideSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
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
        "refusal: only a retier of no item and a replace of no instruction in force are refused"
        . hedgehog
        $ do
            notes <- forAll genNotes
            goals <- forAll (Gen.list (Range.linear 0 3) genSeq)
            event <- forAll genNoteEvent
            let refusedItem = \case
                    Left (UnknownItem n) -> Just n
                    _ -> Nothing
                refusedReplace = \case
                    Left (NoActiveInstruction n _ _) -> Just n
                    _ -> Nothing
                verdict = decide goals notes event
                noItem = case event of
                    Retiered n Archive | n `elem` goals -> Nothing
                    Retiered n _ | n `notElem` Map.keys notes.tiers -> Just n
                    _ -> Nothing
                noInstruction = case event of
                    Instructed _ (Just n) | n `notElem` Map.keys notes.instructions -> Just n
                    _ -> Nothing
            cover 3 "no item" (isJust noItem)
            cover 2 "no instruction in force" (isJust noInstruction)
            cover 30 "taken" (verdict == Right ())
            (refusedItem verdict, refusedReplace verdict) === (noItem, noInstruction)
  where
    none = Notes Map.empty Map.empty Map.empty
    goal = Instruction GoalInstruction (verbatim "ship it") Nothing
    rule = Instruction RuleInstruction (verbatim "no new verb") Nothing
