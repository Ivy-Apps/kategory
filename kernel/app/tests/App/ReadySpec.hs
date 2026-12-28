module App.ReadySpec (spec) where

import App.Next (AdvisedSpawn (..), Assignment (..))
import App.Ready (Listed (..), admit, allowance, askedOf)
import Data.Maybe (isJust)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Meter (Limit (..), limitAtMost)
import Engine.Testlib.SpanGen (genAgentRole)
import Facts.Review.Data.Stored.Slot (parseSlot)
import Facts.Review.Testlib.ReviewerGen (genSlot)
import Hedgehog (Gen, Range, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.SelfResume (SpawnRefusal (..))
import Processes.Hooks.Logic.Hook (Origin (..))
import Run.Strictness (Spawning (..))
import Shared.Testlib.IdGen (genSliceId, genTaskId)
import Shared.Testlib.Spelled (sliceId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "a step's spawns allowed now" $ do
        it
            "is what the budget leaves while no respawn is charged, and a count once one is"
            $ ( allowance PerGroup Nothing
              , allowance PerGroup (Just 3)
              , allowance (UpTo 2) Nothing
              )
                `shouldBe` (PerGroup, UpTo 3, UpTo 2)

        it "law: never past what the budget leaves, nor past the respawns left"
            . hedgehog
            $ do
                leaves <- forAll (genLimit (Range.linear 0 12))
                charged <- forAll (Gen.maybe (Gen.integral (Range.linear 0 4)))
                let allowed = allowance leaves charged
                cover 10 "charged" (isJust charged)
                cover 10 "one per group" (leaves == PerGroup)
                assert (allowed `limitAtMost` leaves)
                assert (all (\n -> allowed `limitAtMost` UpTo n) charged)

    describe "admitting a spawn" $ do
        it "law: where the lead spawns, any call starts any spawn, listed or not"
            . hedgehog
            $ do
                ready <- forAll genReady
                origin <- forAll Gen.enumBounded
                asked <- forAll (Gen.maybe genAsked)
                admit LeadSpawns ready origin asked === Nothing

        it "law: where the spawner spawns, a call of the agent's own starts none"
            . hedgehog
            $ do
                ready <- forAll genReady
                asked <- forAll (Gen.maybe genAsked)
                admit SpawnerSpawns ready ByAgentCall asked === Just SpawnerOnly

        it "law: the spawner starts each spawn the ready list holds"
            . hedgehog
            $ do
                ready <- forAll genReady
                entry <- forAll (Gen.element ready)
                admit SpawnerSpawns ready BySpawnerTool (Just (startedOn entry)) === Nothing

        it "law: the spawner starts no role the ready list does not name"
            . hedgehog
            $ do
                ready <- forAll genReady
                assignment <- forAll (Gen.maybe genAssignment)
                admit
                    SpawnerSpawns
                    ready
                    BySpawnerTool
                    (Just (AdvisedSpawn unlisted assignment))
                    === Just NotReady

        it
            "refuses another assignment than the one listed, as a second start of a taken slot"
            $ admit
                SpawnerSpawns
                [OnAssignment implementer (ForSlice (sliceId "s1"))]
                BySpawnerTool
                (Just (AdvisedSpawn implementer (Just (ForSlice (sliceId "s2")))))
                `shouldBe` Just NotReady

        it "refuses a step's spawn once its budget lets none more start" $
            admit
                SpawnerSpawns
                [OfStep researcher (UpTo 0)]
                BySpawnerTool
                (Just (AdvisedSpawn researcher Nothing))
                `shouldBe` Just NotReady

        it "refuses a call that names no spawn in full" $
            admit SpawnerSpawns [OfStep researcher PerGroup] BySpawnerTool Nothing
                `shouldBe` Just NotReady

    describe "a spawn as its call names it" $
        it "reads the slot a reviewer's brief assigns, and none off another family's" $
            ( askedOf (AgentRole "reviewer") blockers "Reviewer: blockers\nReview it.\n"
            , askedOf researcher researcher "Reviewer: blockers\nFind it.\n"
            )
                `shouldBe` ( AdvisedSpawn blockers (ForReviewer <$> parseSlot "blockers")
                           , AdvisedSpawn researcher Nothing
                           )
  where
    implementer = AgentRole "implementer"
    researcher = AgentRole "researcher"
    blockers = AgentRole "blockers-reviewer"
    -- No role 'genAgentRole' draws.
    unlisted = AgentRole "skeptic"

-- | The spawn that starts a listed entry: its role, on its assignment if any.
startedOn :: Listed -> AdvisedSpawn
startedOn = \case
    OnAssignment role assignment -> AdvisedSpawn role (Just assignment)
    OfStep role _ -> AdvisedSpawn role Nothing

-- | A ready list of one to a few spawns, each step's own letting one more start.
genReady :: Gen [Listed]
genReady =
    Gen.list (Range.linear 1 5) . Gen.choice $
        [ OnAssignment <$> genAgentRole <*> genAssignment
        , OfStep <$> genAgentRole <*> genLimit (Range.linear 1 5)
        ]

-- | One spawn per group, or up to a count in this range.
genLimit :: Range Natural -> Gen Limit
genLimit range = Gen.choice [pure PerGroup, UpTo <$> Gen.integral range]

genAsked :: Gen AdvisedSpawn
genAsked = AdvisedSpawn <$> genAgentRole <*> Gen.maybe genAssignment

genAssignment :: Gen Assignment
genAssignment =
    Gen.choice
        [ForTask <$> genTaskId, ForSlice <$> genSliceId, ForReviewer <$> genSlot]
