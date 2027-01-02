-- | Which events of a question or a need are taken, and why one is refused.
module Facts.Questions.Logic.DecideSpec (spec) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Rung (Rung (..))
import Engine.Run.Stored.Principal (Principal (..))
import Engine.Testlib.ChildGen (genPrincipal)
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Derived.Routing (Delivery (..))
import Facts.Questions.Data.Derived.Ruling (Refusal (..))
import Facts.Questions.Data.Derived.State (
    EventRefusal (..),
    Grounds (..),
    Questions (..),
    Row (..),
 )
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Decider (Decider (InAgentSession))
import Facts.Questions.Data.Stored.Event (QuestionEvent (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Kind (..),
    Question (..),
 )
import Facts.Questions.Logic.Decide (decide)
import Facts.Questions.Testlib.QuestionGen (askedQid, asking, yesOn)
import Facts.Questions.Testlib.QuestionsGen (
    genNeeds,
    genQuestionEvent,
    genQuestions,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Shared.Stored.Id (EventId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (Shape (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a question's event" $ do
    it "names a ruling's unknown basis before the row that forwards the question" $
        decide
            lead
            (holding Design ForTriage)
            (RuledOn askedQid (yesOn (Just unlogged)))
            `shouldBe` Left (UnknownBasis askedQid (Numbered (runId "r7f2") 9))

    it "names the row that answers a question before a forward to the wrong parent" $
        decide lead (holding Fact ForTriage) (Forwarded askedQid wrongParent)
            `shouldBe` Left (NotAllowed (MustAnswer askedQid Lead Fact))

    it
        "names the answer held, then a question never forwarded, then who may not answer"
        $ [ decide lead {held = Just yes} (holding Design ForTriage) answer
          , decide lead (holding Design ForTriage) answer
          , decide lead (holding Design ForAnswer) answer
          ]
            `shouldBe` [ Left (AnsweredOtherwise askedQid yes)
                       , Left (NotForwarded askedQid)
                       , Left (NotAbove askedQid wrongParent)
                       ]

    it "refuses a ruling its run may only forward, though the row answers the kind" $
        map
            ( \forwardsOnly ->
                decide
                    lead {rung = Orchestrator, row = Just (Row (Up TheUser) forwardsOnly)}
                    (holding Stuck ForTriage)
                    (RuledOn askedQid (yesOn Nothing))
            )
            [False, True]
            `shouldBe` [Right (), Left (NotAllowed (MayNotRule askedQid Orchestrator Stuck))]

    it
        "refusal: an event is refused for how its question waits before anything else"
        . hedgehog
        $ do
            questions <- forAll genQuestions
            needs <- forAll genNeeds
            principal <- forAll genPrincipal
            rung <- forAll Gen.enumBounded
            event <- forAll genQuestionEvent
            let verdict =
                    decide
                        lead {needs, principal, rung, row = Just (Row AnswerSelf False)}
                        questions
                        event
                waits qid = (.waits) <$> find ((== qid) . (.asking.question.qid)) questions.pending
                notInTriage qid = case waits qid of
                    Nothing -> Just (NotPending qid)
                    Just ForTriage -> Nothing
                    Just ForAnswer -> Just (AlreadyForwarded qid)
                    Just (ForLater _) -> Just (IsParked qid)
                notForwarded qid = case waits qid of
                    Nothing -> Just (NotPending qid)
                    Just ForTriage -> Just (NotForwarded qid)
                    Just ForAnswer -> Nothing
                    Just (ForLater _) -> Nothing
                refused = case event of
                    Asked again _
                        | Set.member again.question.qid questions.everAsked ->
                            Just (AskedTwice again.question.qid)
                        | otherwise -> Nothing
                    RetaggedSecurity qid -> notInTriage qid
                    RuledOn qid _ -> notInTriage qid
                    Forwarded qid _ -> notInTriage qid
                    Answered qid _ _ _ -> notForwarded qid
                    QuestionParked qid _ -> notForwarded qid
                    UserNeeded _ -> Nothing
                    UserNeededDone n _
                        | Map.member n needs -> Nothing
                        | otherwise -> Just (NoOpenNeed n)
                -- What a question that waits as it should may still be refused for.
                later = \case
                    NotAllowed _ -> True
                    NotAbove _ _ -> True
                    UnknownBasis _ _ -> True
                    AskedTwice _ -> False
                    NotPending _ -> False
                    AlreadyForwarded _ -> False
                    NotForwarded _ -> False
                    IsParked _ -> False
                    AnsweredOtherwise _ _ -> False
                    NoOpenNeed _ -> False
                standing = either Just (const Nothing) verdict
            cover 20 "refused so" (isJust refused)
            cover 10 "taken" (isNothing standing)
            (if any later standing then Nothing else standing) === refused
  where
    lead =
        Grounds
            { run = runId "r7f2"
            , seen = Set.empty
            , askedOn = Set.empty
            , rung = Lead
            , principal = ByUser OwnPr
            , held = Nothing
            , row = Just (Row (Up TheUser) True)
            , needs = Map.empty
            }
    holding kind waits =
        Questions
            [Pending (Asking (asking kind) (StateName "implement") Itself) waits]
            (Set.singleton askedQid)
            []
    unlogged = AnsweredBy (Numbered (runId "r7f2") 9)
    wrongParent = ParentRun (runId "p9")
    yes = Chose "yes"
    answer = Answered askedQid (Chose "no") wrongParent InAgentSession
