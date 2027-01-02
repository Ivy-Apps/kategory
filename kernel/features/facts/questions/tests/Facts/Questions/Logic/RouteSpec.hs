module Facts.Questions.Logic.RouteSpec (spec) where

import Engine.Run.Rung (Rung (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Testlib.ChildGen (genPrincipal)
import Facts.Questions.Data.Derived.Routing (
    Delivery (..),
    PlanStage (..),
    Route (..),
 )
import Facts.Questions.Data.Derived.Ruling (Refusal (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Kind (..),
    Question (..),
 )
import Facts.Questions.Logic.Route
import Facts.Questions.Logic.Triage (passOn, raise)
import Facts.Questions.Testlib.QuestionGen (
    askedQid,
    asking,
    genAbove,
    genQuestion,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Shared.Stored.StepArtifact (PlanCall (..), Shape (..), TaskId (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Questions.Logic.Route" $ do
    -- P17: a review, headless or not, never asks the user. Its lead keeps
    -- every question, however read, and forwards none of them.
    it "review_lead_answers_every_kind_itself" . hedgehog $ do
        (stage, above) <- forAll ((,) <$> Gen.enumBounded <*> genAbove)
        reading <- forAll Gen.enumBounded
        question <- forAll genQuestion
        ask (sendUp stage above) ReviewLead question.kind === AnswerSelf
        passOn ReviewLead reading question
            === Left
                (MustAnswer question.qid ReviewLead (raise question.kind reading))

    describe "ask" $ do
        it
            "sends a role's own question its row forwards to the user who started the run"
            $ ask (upFrom Planning (ByUser OwnPr)) Lead Design `shouldBe` Up TheUser

        it "hands a forwarded question back to the parent run" $
            ask
                ( upFrom
                    Planning
                    (ByRole (Parent (runId "p1") (InFan (Tasked (TaskId "t1")))) OwnPr ChildConfirms)
                )
                Lead
                Design
                `shouldBe` Up (ParentRun (runId "p1"))

        it "leaves a question the role's row may answer to the role" $
            ask (upFrom Planning (ByUser OwnPr)) Lead Fact `shouldBe` AnswerSelf

        it "forwards the engineer's Confirm at every Fuel: its row never answers it" $
            ask (upFrom Planning (ByUser OwnPr)) Lead Confirm `shouldBe` Up TheUser

        it
            "forwards the 10x's own Confirm: no confirmed breakdown exists yet for it to fit"
            $ ask (upFrom Planning (ByUser OwnPr)) Orchestrator Confirm `shouldBe` Up TheUser

        it "keeps a question bound for the user with the run once its plan is confirmed" $
            map
                (ask (upFrom Confirmed (ByUser OwnPr)) Lead)
                [Design, Scope, Confirm, Security, Stuck]
                `shouldBe` replicate 5 AnswerSelf

        it "still hands a confirmed run's question to the parent run or the caller" $
            map
                (\principal -> ask (upFrom Confirmed principal) Lead Design)
                [ ByRole (Parent (runId "p1") Direct) OwnPr ChildConfirms
                , ByCaller OwnPr
                ]
                `shouldBe` [Up (ParentRun (runId "p1")), Up TheCaller]

        it
            "never sends a confirmed run's question to the user, and changes nothing else"
            . hedgehog
            $ do
                principal <- forAll genPrincipal
                role <- forAll Gen.enumBounded
                kind <- forAll Gen.enumBounded
                let planning = ask (upFrom Planning principal) role kind
                cover 3 "bound for the user while planning" (planning == Up TheUser)
                ask (upFrom Confirmed principal) role kind === case planning of
                    Up TheUser -> AnswerSelf
                    other -> other

        it
            "sends a Confirm up at any stage: only the user's words change a confirmed plan"
            . hedgehog
            $ do
                (stage, above) <- forAll ((,) <$> Gen.enumBounded <*> genAbove)
                kind <- forAll Gen.enumBounded
                sendKindUp kind stage above === case kind of
                    Confirm -> Up above
                    _ -> sendUp stage above

    describe "route" $ do
        it "keeps a question put to the user with the run once its plan is confirmed" $
            route ToUser (upFrom Confirmed (ByUser OwnPr)) Lead (asking Pick)
                `shouldBe` Right AnswerSelf

        it "still refuses a Fact put to the user, which the row answers" $
            route ToUser (upFrom Confirmed (ByUser OwnPr)) Lead (asking Fact)
                `shouldBe` Left (MustAnswer askedQid Lead Fact)
  where
    upFrom stage principal = sendUp stage (deliver principal)
