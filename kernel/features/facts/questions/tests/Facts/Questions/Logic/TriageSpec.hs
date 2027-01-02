module Facts.Questions.Logic.TriageSpec (spec) where

import Data.Maybe (isJust)
import Engine.Run.Rung (Rung (..))
import Facts.Questions.Data.Derived.Routing (PlanStage (..))
import Facts.Questions.Data.Derived.Ruling (
    Decision (..),
    Reading (..),
    Refusal (..),
    Verdict (..),
 )
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
 )
import Facts.Questions.Logic.Route (sendUp)
import Facts.Questions.Logic.Triage
import Facts.Questions.Testlib.QuestionGen (
    askedQid,
    asking,
    based,
    genAbove,
    genQuestion,
    genReading,
    reversible,
 )
import Hedgehog (Gen, PropertyT, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (EventId (Numbered))
import Shared.Stored.QId (QId)
import Shared.Testlib.Spelled (oneLine, runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Questions.Logic.Triage" $ do
    it "forward_all_handler_changes_nothing" . hedgehog $ do
        handler <- forAll genRung
        question <- forAll genQuestion
        (forwardAll `andThen` rung handler) question === rung handler question
        (rung handler `andThen` forwardAll) question === rung handler question

    -- #360's law Chain: the parent judges what the child forwards, as raised.
    -- Stated on the child's reading, not on its verdict: a child that rules or
    -- refuses decides alone; one that passes on, and may, hands the parent the
    -- question raised to its reading.
    it "handlers_compose" . hedgehog $ do
        (child@(_, _, _, reading), parent) <- forAll ((,) <$> genRung <*> genRung)
        question <- forAll genQuestion
        let raised = Question question.qid (raise question.kind reading.kind) question.text
            expected = case (reading.choice, rung child question) of
                (RuleOn _, alone) -> alone
                (PassOn, Left refusal) -> Left refusal
                (PassOn, Right _) -> rung parent raised
        cover
            2
            "the child raises what it forwards"
            (raisedBy (rung child question) question)
        (rung child `andThen` rung parent) question === expected

    it "andThen_is_associative" . hedgehog $ do
        (first, next, last') <- forAll ((,,) <$> genRung <*> genRung <*> genRung)
        question <- forAll genQuestion
        ((rung first `andThen` rung next) `andThen` rung last') question
            === (rung first `andThen` (rung next `andThen` rung last')) question

    it "no_event_retags_security" . hedgehog $ do
        rungs <- forAll (Gen.list (Range.linear 1 4) genRung)
        question <- forAll genSecurity
        case chain rungs question of
            Left _ -> pure ()
            Right (Ruled ruling) -> ruling.kind === Security
            Right (Forward forwarded) -> forwarded.kind === Security

    it "security_ruling_needs_basis" . hedgehog $ do
        handler <- forAll genRung
        question <- forAll genSecurity
        let verdict = rung handler question
        cover 5 "ruled" (isRuled verdict)
        holdsBasis verdict

    describe "triage" $ do
        it "refuses a ruling where the row forwards" $
            beforeConfirm Lead (Reading Stuck (RuleOn reversible)) (asking Stuck)
                `shouldBe` Left (MayNotRule askedQid Lead Stuck)

        it "refuses a Security ruling with no basis" $
            beforeConfirm
                Orchestrator
                (Reading Security (RuleOn reversible))
                (asking Security)
                `shouldBe` Left (NoBasis askedQid Security)

        it "accepts a Security ruling that names its basis" $
            fmap
                ruledBasis
                (beforeConfirm Orchestrator (Reading Security (RuleOn based)) (asking Security))
                `shouldBe` Right (Just (Obvious (oneLine "the user named the key")))

        it "never re-tags away from Security" $
            beforeConfirm Orchestrator (Reading Pick PassOn) (asking Security)
                `shouldBe` Right (Forward (asking Security))

        it "raises a question to Security, so the raised row decides" $
            beforeConfirm Lead (Reading Security PassOn) (asking Design)
                `shouldBe` Right (Forward (asking Security))

        it "refuses a forward of a Fact at the 10x, so no Fact reaches the user" $
            beforeConfirm Orchestrator (Reading Fact PassOn) (asking Fact)
                `shouldBe` Left (MustAnswer askedQid Orchestrator Fact)

        it
            "lets the engineer and the 10x forward a Pick, so the user's may cell is reachable"
            $ map
                (\role -> beforeConfirm role (Reading Pick PassOn) (asking Pick))
                [Lead, Orchestrator]
                `shouldBe` [Right (Forward (asking Pick)), Right (Forward (asking Pick))]

        it "refuses a forward at the user, the top of the chain" $
            beforeConfirm User (Reading Pick PassOn) (asking Pick)
                `shouldBe` Left (MustAnswer askedQid User Pick)

        it "refuses any choice on a kind the row never sees" $
            beforeConfirm User (Reading Fact (RuleOn reversible)) (asking Fact)
                `shouldBe` Left (NeverAskedOf User Fact)

        it "lets the LLM rule or forward where the row answers under a condition" $
            map
                ( \choice -> isRuled (beforeConfirm Orchestrator (Reading Design choice) (asking Design))
                )
                [RuleOn reversible, PassOn]
                `shouldBe` [True, False]

    describe "andThen" $ do
        let askedOf kind handler = ruledQid <$> handler (asking kind)
        it "lets the parent rule on what the child forwards" $
            Design
                `askedOf` ( beforeConfirm Lead (Reading Design PassOn)
                                `andThen` beforeConfirm Orchestrator (Reading Design (RuleOn reversible))
                          )
                `shouldBe` Right (Just askedQid)

        it "stops at the first ruling, so the parent never sees it" $
            Fact
                `askedOf` ( beforeConfirm Lead (Reading Fact (RuleOn reversible))
                                `andThen` beforeConfirm User (Reading Fact PassOn)
                          )
                `shouldBe` Right (Just askedQid)

    describe "once the run's plan is confirmed under the user" $ do
        it "accepts a ruling the row forwards" $
            fmap
                ruledQid
                ( triage
                    (sendUp Confirmed TheUser)
                    Lead
                    (Reading Design (RuleOn reversible))
                    (asking Design)
                )
                `shouldBe` Right (Just askedQid)

        it "still refuses a Security ruling with no basis" $
            triage
                (sendUp Confirmed TheUser)
                Lead
                (Reading Security (RuleOn reversible))
                (asking Security)
                `shouldBe` Left (NoBasis askedQid Security)

        it "refuses a forward to the user" $
            triage (sendUp Confirmed TheUser) Lead (Reading Design PassOn) (asking Design)
                `shouldBe` Left (ConfirmedRules askedQid Design)

        it "still forwards to a parent run, which is not the user" $
            triage
                (sendUp Confirmed (ParentRun (runId "p1")))
                Lead
                (Reading Design PassOn)
                (asking Design)
                `shouldBe` Right (Forward (asking Design))

    describe "under a parent run" $ do
        it "accepts a ruling on what the plan settles that names the event settling it" $
            [ ruledQid <$> underParent kind (Just (AnsweredBy (Numbered (runId "r7f2") 2)))
            | kind <- [Design, Scope]
            ]
                `shouldBe` replicate 2 (Right (Just askedQid))

        it "refuses one with no basis, an obvious one or the question's own id" $
            [ underParent kind basis
            | kind <- [Design, Scope]
            , basis <- [Nothing, based.basis, Just (AnsweredBy (Numbered (runId "r7f2") 3))]
            ]
                `shouldBe` [Left (NoBasis askedQid kind) | kind <- [Design, Scope], _ <- [1 .. 3 :: Int]]

        it "refuses a ruling on what the row forwards, whatever its basis" $
            [ underParent kind basis
            | kind <- [Confirm, Security, Stuck]
            , basis <- [Nothing, Just (AnsweredBy (Numbered (runId "r7f2") 2))]
            ]
                `shouldBe` [ Left (MayNotRule askedQid Lead kind)
                           | kind <- [Confirm, Security, Stuck]
                           , _ <- [1 .. 2 :: Int]
                           ]
  where
    beforeConfirm = triage (sendUp Planning TheUser)
    underParent kind basis =
        triage
            (sendUp Confirmed (ParentRun (runId "p1")))
            Lead
            (Reading kind (RuleOn reversible {basis}))
            (asking kind)

genSecurity :: Gen Question
genSecurity = (\q -> Question q.qid Security q.text) <$> genQuestion

-- | A role at its run's stage, under whoever is above it, and how it reads every question it gets: a handler, shown.
genRung :: Gen (PlanStage, Above, Rung, Reading)
genRung = (,,,) <$> Gen.enumBounded <*> genAbove <*> Gen.enumBounded <*> genReading

rung :: (PlanStage, Above, Rung, Reading) -> Handler
rung (stage, above, role, reading) = triage (sendUp stage above) role reading

-- | A question climbing these rungs, the asker's own first.
chain :: [(PlanStage, Above, Rung, Reading)] -> Handler
chain = foldr (andThen . rung) forwardAll

holdsBasis :: Either Refusal Verdict -> PropertyT IO ()
holdsBasis = \case
    Right (Ruled ruling) -> assert (isJust ruling.proposal.basis)
    Right (Forward _) -> pure ()
    Left _ -> pure ()

raisedBy :: Either Refusal Verdict -> Question -> Bool
raisedBy verdict question = case verdict of
    Right (Forward forwarded) -> forwarded /= question
    Right (Ruled _) -> False
    Left _ -> False

isRuled :: Either Refusal Verdict -> Bool
isRuled = \case
    Right (Ruled _) -> True
    Right (Forward _) -> False
    Left _ -> False

ruledBasis :: Verdict -> Maybe Basis
ruledBasis = \case
    Ruled ruling -> ruling.proposal.basis
    Forward _ -> Nothing

ruledQid :: Verdict -> Maybe QId
ruledQid = \case
    Ruled ruling -> Just ruling.qid
    Forward _ -> Nothing
