-- | Generators of a question, its asker, its reading, its ruling and its reply, and of a need; and one question with its rulings.
module Facts.Questions.Testlib.QuestionGen (
    genQuestion,
    genReading,
    genProposal,
    genBasis,
    genReply,
    genAbove,
    genAsker,
    genNeed,
    yesOn,
    asking,
    askedQid,
    reversible,
    based,
) where

import Data.Set qualified as Set
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Weight (Weight (Routine))
import Facts.Questions.Data.Derived.Ruling (Decision (..), Reading (..))
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Kind,
    Proposal (..),
    Question (..),
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Testlib.IdGen (genEventId, genQId, genRunId, genTaskRef)
import Shared.Testlib.PathGen (genUri)
import Shared.Testlib.Spelled (oneLine, runId)
import Shared.Testlib.TextGen (genNonBlank, genOneLine, genText)

-- | A routine ruling "yes", resting on this basis.
yesOn :: Maybe Basis -> Proposal
yesOn basis = Proposal (oneLine "yes") (oneLine "why") (oneLine "cost") basis Routine

-- | The question 'askedQid' names, of this kind.
asking :: Kind -> Question
asking kind = Question askedQid kind (oneLine "a question")

askedQid :: QId
askedQid = QId (runId "r7f2") 3

-- | A routine ruling with no basis.
reversible :: Proposal
reversible =
    Proposal
        (oneLine "yes")
        (oneLine "reversible")
        (oneLine "an hour")
        Nothing
        Routine

-- | 'reversible', resting on an obvious reason.
based :: Proposal
based = reversible {basis = Just (Obvious (oneLine "the user named the key"))}

genAbove :: Gen Above
genAbove = Gen.choice [pure TheUser, ParentRun <$> genRunId, pure TheCaller]

genQuestion :: Gen Question
genQuestion = Question <$> genQId <*> Gen.enumBounded <*> genOneLine

{- | Any reading: a kind and a choice. Its ruling's basis names no line, as
the generator knows no log's lines: a basis naming one the run never logged
is refused ('Run.Fold' tests that).
-}
genReading :: Gen Reading
genReading =
    Reading <$> Gen.enumBounded <*> Gen.choice [RuleOn <$> unlined, pure PassOn]
  where
    unlined =
        Proposal
            <$> genOneLine
            <*> genOneLine
            <*> genOneLine
            <*> Gen.maybe (Obvious <$> genOneLine)
            <*> Gen.enumBounded

genProposal :: Gen Proposal
genProposal =
    Proposal
        <$> genOneLine
        <*> genOneLine
        <*> genOneLine
        <*> Gen.maybe genBasis
        <*> Gen.enumBounded

genBasis :: Gen Basis
genBasis = Gen.choice [AnsweredBy <$> genEventId, Obvious <$> genOneLine]

genReply :: Gen Reply
genReply = Gen.choice [Chose <$> genText, Other <$> genText]

genAsker :: Gen Asker
genAsker =
    Gen.choice
        [pure Itself, Subagent . AgentRole <$> genText, ChildRun <$> genRunId]

genNeed :: Gen Need
genNeed =
    Need
        <$> genNonBlank
        <*> (Set.fromList <$> Gen.list (Range.linear 0 3) genTaskRef)
        <*> Gen.maybe genUri
