-- | Generators of what chief logs: its acts, marks and answers.
module Run.Testlib.ChiefGen (
    genAct,
    genDeed,
    genMark,
    genAnswerGiven,
    genReceiver,
    genPlanFile,
    genShown,
    genItemKey,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Facts.Questions.Testlib.QuestionGen (genReply)
import Facts.Roadmap.Testlib.RoadmapGen (genItemId)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Stored.Event qualified as Chief
import Shared.Artifact (sha256Of)
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.PlanFile qualified as Chief (PlanFile (..))
import Shared.Stored.StepArtifact (Url (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.IdGen (genDigest, genEventRef, genQId, genRunId, genSeq)
import Shared.Testlib.PathGen (genAbsPath)
import Shared.Testlib.TextGen (genOneLine, genText, genVerbatim)

-- | Any act of chief's, of every case.
genAct :: Gen Chief.Act
genAct =
    Gen.enumBounded >>= \case
        Chief.SeenCase -> marked Chief.Seen
        Chief.TakenCase -> marked Chief.Taken
        Chief.RoundStartedCase -> marked Chief.RoundStarted
        Chief.AnsweredCase -> did (Chief.Answered <$> genAnswerGiven)
        Chief.ToldCase -> did (Chief.Told <$> genReceiver <*> genVerbatim)
        Chief.MergedCase -> did (Chief.Merged . Url <$> genText <*> genSha <*> genMergeFacts)
        Chief.ArchivedCase -> did (Chief.Archived <$> genRunId <*> genChiefSession)
        Chief.RevivedCase -> did (Chief.Revived <$> genRunId <*> genChiefSession)
        Chief.IssueClosedCase -> did (Chief.IssueClosed . Url <$> genText)
  where
    marked mark = Chief.Marked mark <$> Gen.nonEmpty (Range.linear 1 3) genItemKey
    did deed = Chief.Did <$> deed <*> Gen.list (Range.linear 0 3) genItemKey
    genChiefSession = SessionId <$> Gen.text (Range.linear 1 8) Gen.alphaNum

-- | Any deed of chief's, with its items.
genDeed :: Gen (Chief.Deed, [Chief.ItemKey])
genDeed =
    Gen.mapMaybe
        (\case Chief.Did deed items -> Just (deed, items); Chief.Marked _ _ -> Nothing)
        genAct

-- | Any mark of chief's, with its items.
genMark :: Gen (Chief.Mark, NonEmpty Chief.ItemKey)
genMark =
    Gen.mapMaybe
        (\case Chief.Marked mark items -> Just (mark, items); Chief.Did _ _ -> Nothing)
        genAct

genAnswerGiven :: Gen Chief.AnswerGiven
genAnswerGiven =
    Chief.AnswerGiven
        <$> genQId
        <*> genOneLine
        <*> genReply
        <*> genEventRef
        <*> Gen.choice
            [ pure Chief.UsersWords
            , pure Chief.ChiefsProof
            , Chief.PlanPermission <$> genPlanFile
            ]

-- | What a merge recorded, in each mode, for an item of the roadmap or none.
genMergeFacts :: Gen Chief.MergeFacts
genMergeFacts =
    Gen.choice [pure Chief.NotRecorded, Chief.Recorded <$> genMergeRecord]
  where
    genMergeRecord =
        Chief.MergeRecord
            <$> Gen.choice [Chief.ApprovedAt <$> genSha, pure Chief.GitHubDecided]
            <*> Gen.choice [pure Chief.OutsideRoadmap, Chief.AsItem <$> genItemId]
            <*> Gen.choice [pure Chief.WithUser, Chief.Autonomous <$> genSeq]

genReceiver :: Gen Chief.Receiver
genReceiver =
    Gen.choice
        [ Chief.LeadOf <$> genRunId <*> (Chief.Address <$> genText)
        , Chief.SentTo . Chief.Recipient <$> genText
        ]

genPlanFile :: Gen Chief.PlanFile
genPlanFile =
    Chief.PlanFile <$> genAbsPath <*> (sha256Of <$> Gen.bytes (Range.linear 0 32))

genShown :: Gen Chief.Shown
genShown =
    Chief.Shown
        <$> genItemKey
        <*> Gen.list (Range.linear 1 3) genText
        <*> Gen.maybe genRunId
        <*> Gen.maybe (Url <$> genText)

genItemKey :: Gen Chief.ItemKey
genItemKey = Chief.ItemKey <$> genDigest
