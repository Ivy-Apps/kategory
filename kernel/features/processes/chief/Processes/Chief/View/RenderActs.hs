{- | What @state chief acts@ prints: one line per act, its first cell the act
("Processes.Chief.View.Waiting"), then its time, its subject and its detail.
-}
module Processes.Chief.View.RenderActs (
    actRow,
    help,
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Engine.Run.Stored.Event (AgentLaunch (..))
import Facts.Questions.Api (replyWords)
import Numeric.Natural (Natural)
import Processes.Chief.Data.Stored.Event (
    ActCase (..),
    AnswerBy (..),
    AnswerGiven (..),
    Deed (..),
    MergeFacts (..),
    MergeMode (..),
    MergeRecord (..),
    MergedAs (..),
    Receiver (..),
    Recipient (..),
    actCaseText,
 )
import Processes.Chief.View.Acts (Row (..), newestShown)
import Processes.Chief.View.Waiting (Column (..), cellsOf, described, of')
import Shared.Stored.Artifact (pathText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.ItemId (itemIdText)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (qidText)
import Shared.Stored.StepArtifact (
    Sha,
    Url,
    branchText,
    nonBlankText,
    shaText,
    urlText,
 )
import Shared.Stored.Text (Verbatim, oneLineText, verbatimText)
import Shared.Stored.Words (timeText, tshow)

-- | A line's cells.
actRow :: Row -> [Maybe Text]
actRow = \case
    DeedRow at deed -> case deed of
        Answered given -> case given.by of
            UsersWords -> answered at given usersWords
            ChiefsProof -> answered at given chiefsProof
            PlanPermission plan -> Just planKind : cellsOf planColumns (at, (given, plan))
        Told to text -> did ToldCase toldColumns (at, (to, text))
        Merged pr sha facts -> did MergedCase mergedColumns (at, ((pr, sha), facts))
        Archived run _ -> did ArchivedCase runColumns (at, run)
        Revived run _ -> did RevivedCase runColumns (at, run)
        IssueClosed issue -> did IssueClosedCase issueColumns (at, issue)
    LaunchRow at launch -> Just launchedKind : cellsOf launchColumns (at, launch)
    MoreRow count -> Just moreKind : cellsOf moreColumns count
  where
    did act columns from = Just (actCaseText act) : cellsOf columns from
    answered at given decided = did AnsweredCase answeredColumns (at, (given, decided))

-- | Each act: its columns in order, and what it says.
help :: [Text]
help =
    [ described [actCaseText AnsweredCase] answeredColumns
        <> " Decided by "
        <> usersWords
        <> " or "
        <> chiefsProof
        <> "."
    , described [planKind] planColumns
        <> " A plan chief confirmed by the user's permission."
    , described [actCaseText ToldCase] toldColumns
        <> " The message was printed or sent. That does not say it arrived."
    , described [actCaseText MergedCase] mergedColumns
        <> " Decided by "
        <> theUser
        <> " or "
        <> autonomousMode
        <> ". An item alone \\N: the PR is outside the roadmap. Both \\N: an old merge, logged without them."
    , described (map actCaseText [ArchivedCase, RevivedCase]) runColumns
    , described [actCaseText IssueClosedCase] issueColumns
    , described [launchedKind] launchColumns <> " An agent or a round chief started."
    , described [moreKind] moreColumns
        <> " How many acts are older than the newest "
        <> tshow newestShown
        <> "."
    ]

answeredColumns :: [Column (UTCTime, (AnswerGiven, Text))]
answeredColumns =
    timed
        [ of' fst questionId
        , Column "question" (Just . oneLineText . (.question) . fst)
        , of' fst answer
        , Column "decided by" (Just . snd)
        ]

planColumns :: [Column (UTCTime, (AnswerGiven, PlanFile))]
planColumns =
    timed
        [ of' fst questionId
        , of' fst answer
        , Column "plan" (Just . pathText . (.path) . snd)
        ]

questionId, answer :: Column AnswerGiven
questionId = Column "question id" (Just . qidText . (.qid))
answer = Column "answer" (Just . replyWords . (.reply))

toldColumns :: [Column (UTCTime, (Receiver, Verbatim))]
toldColumns =
    timed
        [ Column "run or receiver" (Just . receiverText . fst)
        , Column "text" (Just . verbatimText . snd)
        ]
  where
    receiverText = \case
        LeadOf run _ -> runIdText run
        SentTo to -> to.recipientText

mergedColumns :: [Column (UTCTime, ((Url, Sha), MergeFacts))]
mergedColumns =
    timed
        [ Column "PR url" (Just . urlText . fst . fst)
        , Column "head" (Just . shaText . snd . fst)
        , Column "item" (itemOf . snd)
        , Column "decided by" (deciderOf . snd)
        ]
  where
    itemOf = \case
        NotRecorded -> Nothing
        Recorded record -> case record.mergedAs of
            OutsideRoadmap -> Nothing
            AsItem item -> Just (itemIdText item)
    deciderOf = \case
        NotRecorded -> Nothing
        Recorded record -> case record.mode of
            WithUser -> Just theUser
            Autonomous _ -> Just autonomousMode

runColumns :: [Column (UTCTime, RunId)]
runColumns = timed [Column "run" (Just . runIdText)]

issueColumns :: [Column (UTCTime, Url)]
issueColumns = timed [Column "issue url" (Just . urlText)]

launchColumns :: [Column (UTCTime, AgentLaunch)]
launchColumns =
    timed
        [ Column "title" (Just . nonBlankText . (.title))
        , Column "branch" (Just . branchText . (.branch))
        ]

moreColumns :: [Column Natural]
moreColumns = [Column "count" (Just . tshow)]

-- | The columns of an act, after the time it was logged.
timed :: [Column act] -> [Column (UTCTime, act)]
timed columns = Column "time" (Just . timeText . fst) : map (of' snd) columns

usersWords, chiefsProof :: Text
usersWords = "the user's words"
chiefsProof = "chief's proof"

-- | Who decided a merge. The user did by an approval on GitHub, not by words chief logged.
theUser, autonomousMode :: Text
theUser = "the user"
autonomousMode = "autonomous mode"

planKind, launchedKind, moreKind :: Text
planKind = "plan_approved"
launchedKind = "launched"
moreKind = "more"
