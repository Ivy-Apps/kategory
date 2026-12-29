{- | What an event leaves of a run's questions and needs: it writes its own, and
no other. It holds for a refused event too, as 'evolve' is total, so none is
filtered out.
-}
module Facts.Questions.Logic.EvolveSpec (spec) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Derived.State (Questions (..))
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Event (QuestionEvent (..))
import Facts.Questions.Data.Stored.Question (Kind (Security), Question (..))
import Facts.Questions.Logic.Evolve (evolve, evolveNeeds)
import Facts.Questions.Testlib.QuestionsGen (
    genEventOn,
    genNeeds,
    genQuestionEvent,
    genQuestions,
 )
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the questions after an event" $ do
    it
        "own question: the event writes the question it names, and what it says of it"
        . hedgehog
        $ do
            before <- forAll genQuestions
            -- The very asking still open is never asked again: its first is what @find@ meets.
            let isNew event =
                    null
                        [ asking
                        | Asked asking _ <- [event]
                        , asking `elem` map (.asking) before.pending
                        ]
            event <- forAll . Gen.filter isNew $ case map idOf before.pending of
                [] -> genQuestionEvent
                open -> Gen.frequency [(1, genQuestionEvent), (3, genEventOn (Gen.element open))]
            cover
                20
                "a pending question"
                (named event `elem` map (Just . idOf) before.pending)
            let after = evolve before event
                at qid questions = find ((== qid) . idOf) questions.pending
                waiting qid waits = (\old -> old {waits}) <$> at qid before
                ruled = map (\ruling -> (ruling.qid, ruling.kind, ruling.proposal)) after.rulings
            case event of
                Asked asking _ ->
                    find ((== asking) . (.asking)) after.pending === Just (Pending asking ForTriage)
                RetaggedSecurity qid -> do
                    fmap (.asking.question.kind) (at qid after) === (Security <$ at qid before)
                    fmap (.asking.question.text) (at qid after)
                        === fmap (.asking.question.text) (at qid before)
                    fmap (.waits) (at qid after) === fmap (.waits) (at qid before)
                RuledOn qid proposal -> do
                    at qid after === Nothing
                    ruled
                        === [(qid, open.asking.question.kind, proposal) | Just open <- [at qid before]]
                Forwarded qid _ -> at qid after === waiting qid ForAnswer
                Answered qid _ _ _ -> at qid after === Nothing
                QuestionParked qid why -> at qid after === waiting qid (ForLater why)
                UserNeeded _ -> after === before
                UserNeededDone _ _ -> after === before

    it "others: every question the event does not name stays as it was, in order"
        . hedgehog
        $ do
            before <- forAll genQuestions
            event <- forAll genQuestionEvent
            let others = filter ((/= named event) . Just . idOf) . (.pending)
            cover
                5
                "a pending question"
                (named event `elem` map (Just . idOf) before.pending)
            others (evolve before event) === others before

    it "needs: a need is held at its seq until it is done, and no other changes"
        . hedgehog
        $ do
            before <- forAll genNeeds
            event <- forAll genQuestionEvent
            let after = evolveNeeds before logged event
            case event of
                UserNeeded need -> do
                    Map.lookup logged after === Just need
                    Map.delete logged after === before
                UserNeededDone n _ -> after === Map.delete n before
                Asked _ _ -> after === before
                RetaggedSecurity _ -> after === before
                RuledOn _ _ -> after === before
                Forwarded _ _ -> after === before
                Answered {} -> after === before
                QuestionParked _ _ -> after === before
  where
    idOf pending = pending.asking.question.qid
    -- The question the event is on, none for a need's.
    named = \case
        Asked asking _ -> Just asking.question.qid
        RetaggedSecurity qid -> Just qid
        RuledOn qid _ -> Just qid
        Forwarded qid _ -> Just qid
        Answered qid _ _ _ -> Just qid
        QuestionParked qid _ -> Just qid
        UserNeeded _ -> Nothing
        UserNeededDone _ _ -> Nothing
    -- Past every seq the needs hold.
    logged = 7
