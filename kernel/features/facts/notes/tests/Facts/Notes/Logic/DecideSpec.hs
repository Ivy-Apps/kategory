-- | Which events of a note are taken, and why one is refused.
module Facts.Notes.Logic.DecideSpec (spec) where

import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (
    Bound (..),
    Memory (..),
    Movable (..),
    Notes (..),
    Refusal (..),
 )
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Notes.Data.Stored.Retier (RankedBy (..), Retier (..))
import Facts.Notes.Logic.Decide (decide)
import Facts.Notes.Logic.Tiers (tiersFor)
import Facts.Notes.Testlib.NotesGen (
    genMovables,
    genNoteEvent,
    genNotes,
    genRetierOf,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Shared.Stored.Tier (Tier (..))
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "a note's event" $ do
    it "archives a fleet run's current goal, and never moves it to useful" $
        map
            ( decide (const (Just (Bound (pure CurrentFleetGoal)))) (telling [])
                . Retiered 2
                . (`Ranked` BySorting)
            )
            [Archive, Useful, Core]
            `shouldBe` [Right (), Left (TierRefused 2 (pure CurrentFleetGoal) Useful), Right ()]

    it "names the instructions in force when a retier names no live line" $
        decide
            (const Nothing)
            (telling [(3, goal), (6, rule)])
            (Retiered 2 (Ranked Useful BySorting))
            `shouldBe` Left (UnknownItem 2 [3, 6])

    it "names the new instruction's kind and those in force when it replaces none" $
        decide
            (const Nothing)
            (telling [(3, goal), (6, goal)])
            (Instructed rule (Just 4))
            `shouldBe` Left (NoActiveInstruction 4 RuleInstruction [3, 6])

    -- 100 runs miss a cover on some seeds.
    modifyMaxSuccess (const 400)
        . it
            "refusal: only a retier of no item or to a tier it may not take, a replace of no instruction in force and one of the mode by neither a rule nor the mode are refused"
        . hedgehog
        $ do
            notes <- forAll genNotes
            movables <- forAll genMovables
            event <-
                forAll
                    . Gen.filter (not . mergesLive movables)
                    $ Gen.frequency [(2, genNoteEvent), (1, genRetierOf movables)]
            let inForce =
                    [ n
                    | (n, instruction) <- Map.toList notes.instructions
                    , instruction.kind /= AutonomousInstruction
                    ]
                endsMode kind = kind `elem` [AutonomousInstruction, RuleInstruction]
                ranked n tier = case Map.lookup n movables of
                    Nothing -> Just (UnknownItem n (Map.keys notes.instructions))
                    Just Free -> Nothing
                    Just (Bound bound)
                        | tier `elem` tiersFor (Bound bound) -> Nothing
                        | otherwise -> Just (TierRefused n bound tier)
                refused = case event of
                    Retiered n (Ranked tier _) -> ranked n tier
                    Retiered n (Fixed tier _) -> ranked n tier
                    Retiered n (MergedUnder _)
                        | Map.member n movables -> Nothing
                        | otherwise -> Just (UnknownItem n (Map.keys notes.instructions))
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
                    UserMessage _ -> Nothing
                    FactLogged _ -> Nothing
            cover 3 "no item" (or [True | Just (UnknownItem _ _) <- [refused]])
            cover 1 "a tier it may not take" (or [True | Just TierRefused {} <- [refused]])
            cover
                2
                "no instruction in force"
                (or [True | Just NoActiveInstruction {} <- [refused]])
            cover 30 "taken" (null refused)
            either
                Just
                (const Nothing)
                (decide (`Map.lookup` movables) notes event)
                === refused
  where
    -- Which merges are taken: "Facts.Notes.Logic.PlacesSpec".
    mergesLive movables = \case
        Retiered n (MergedUnder _) -> Map.member n movables
        _ -> False
    telling instructions =
        Notes
            (Memory Map.empty Map.empty Map.empty)
            (Map.fromList instructions)
            Map.empty
    goal = Instruction GoalInstruction (verbatim "ship it") Nothing
    rule = Instruction RuleInstruction (verbatim "no new verb") Nothing
