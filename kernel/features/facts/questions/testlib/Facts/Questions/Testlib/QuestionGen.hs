-- | Generators of a question, its reading, its ruling and its reply.
module Facts.Questions.Testlib.QuestionGen (
    genQuestion,
    genReading,
    genProposal,
    genBasis,
    genReply,
    genAbove,
    yesOn,
) where

import Engine.Run.Stored.Weight (Weight (Routine))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Decision (..),
    Proposal (..),
    Question (..),
    Reading (..),
    Reply (..),
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Shared.Testlib.IdGen (genEventId, genQId, genRunId)
import Shared.Testlib.Spelled (oneLine)
import Shared.Testlib.TextGen (genOneLine, genText)

-- | A routine ruling "yes", resting on this basis.
yesOn :: Maybe Basis -> Proposal
yesOn basis = Proposal (oneLine "yes") (oneLine "why") (oneLine "cost") basis Routine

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
