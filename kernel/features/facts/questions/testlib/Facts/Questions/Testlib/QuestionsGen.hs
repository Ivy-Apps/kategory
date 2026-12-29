-- | The questions and needs a run may hold, and events that often name one of them.
module Facts.Questions.Testlib.QuestionsGen (
    genQuestions,
    genNeeds,
    genQuestionEvent,
    genEventOn,
) where

import Data.Map.Strict (Map)
import Data.Set qualified as Set
import Engine.Graph.Stored.StateName (StateName (..))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Derived.State (Questions (..))
import Facts.Questions.Data.Stored.Asking (Asking (..))
import Facts.Questions.Data.Stored.Decider (Decider (InAgentSession))
import Facts.Questions.Data.Stored.Event (QuestionEvent (..))
import Facts.Questions.Data.Stored.Need (Need)
import Facts.Questions.Data.Stored.Question (Above (..), Question (..))
import Facts.Questions.Testlib.QuestionGen (
    genAsker,
    genNeed,
    genProposal,
    genReply,
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.QId (QId (..))
import Shared.Testlib.Spelled (runId)
import Shared.Testlib.TextGen (genOneLine)

-- | Each pending question has its own id of four, and was asked.
genQuestions :: Gen Questions
genQuestions = do
    asked <- Gen.subsequence qids
    open <- Gen.subsequence asked
    pending <- traverse (\qid -> Pending <$> genAsking qid <*> genWaits) open
    pure (Questions pending (Set.fromList asked) [])
  where
    genWaits =
        Gen.choice [pure ForTriage, pure ForAnswer, ForLater <$> genOneLine]

genNeeds :: Gen (Map Natural Need)
genNeeds = Gen.map (Range.linear 0 4) ((,) <$> genSeq <*> genNeed)

-- | Any event, over the ids of 'genQuestions' and the seqs of 'genNeeds'.
genQuestionEvent :: Gen QuestionEvent
genQuestionEvent = genEventOn (Gen.element qids)

-- | Any event, one on a question naming an id from this generator.
genEventOn :: Gen QId -> Gen QuestionEvent
genEventOn genOn =
    Gen.choice
        [ (`Asked` Set.empty) <$> (genAsking =<< genOn)
        , RetaggedSecurity <$> genOn
        , RuledOn <$> genOn <*> genProposal
        , Forwarded <$> genOn <*> genNamed
        , Answered <$> genOn <*> genReply <*> genNamed <*> pure InAgentSession
        , QuestionParked <$> genOn <*> genOneLine
        , UserNeeded <$> genNeed
        , UserNeededDone <$> genSeq <*> pure Nothing
        ]
  where
    genNamed = Gen.element [TheUser, ParentRun (runId "p1"), TheCaller]

genAsking :: QId -> Gen Asking
genAsking qid =
    Asking
        <$> (Question qid <$> Gen.enumBounded <*> genOneLine)
        <*> pure (StateName "implement")
        <*> genAsker

qids :: [QId]
qids = map (QId (runId "r7f2")) [1 .. 4]

genSeq :: Gen Natural
genSeq = Gen.integral (Range.linear 1 6)
