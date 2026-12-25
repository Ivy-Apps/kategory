{- | What @state chief acts@ prints: one line per act, its first cell the act
("State.Cli.Render.Waiting"), then its time, its subject and its detail.
-}
module State.Cli.Render.Acts (
    row,
    help,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import State.Artifact (absPathText)
import State.Cli.Render.Waiting (Column (..), cellsOf, described, of')
import State.Protocol.ActsView (Row (..), newestShown)
import State.Run.Ask (Verbatim, oneLineText, qidText, replyWords, verbatimText)
import State.Run.ChiefEvent (
    ActCase (..),
    AnswerBy (..),
    AnswerGiven (..),
    Deed (..),
    PlanFile (..),
    Receiver (..),
    actCaseText,
 )
import State.Run.Event (AgentLaunch (..))
import State.Run.Id (RunId, runIdText)
import State.Show (timeText, tshow)
import State.Step.Artifact (
    Sha,
    Url,
    branchText,
    nonBlankText,
    shaText,
    urlText,
 )

-- | A line's cells.
row :: Row -> [Maybe Text]
row = \case
    DeedRow at deed -> case deed of
        Answered given -> case given.by of
            UsersWords -> answered at given usersWords
            ChiefsProof -> answered at given chiefsProof
            PlanPermission plan -> Just planKind : cellsOf planColumns (at, (given, plan))
        Told to text -> did ToldCase toldColumns (at, (to, text))
        Merged pr sha -> did MergedCase mergedColumns (at, (pr, sha))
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
        <> " A small plan chief confirmed by the user's permission."
    , described [actCaseText ToldCase] toldColumns
        <> " The message was printed or sent. That does not say it arrived."
    , described [actCaseText MergedCase] mergedColumns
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
        , Column "plan" (Just . Text.pack . absPathText . (.path) . snd)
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
        SentTo to -> to

mergedColumns :: [Column (UTCTime, (Url, Sha))]
mergedColumns =
    timed
        [Column "PR url" (Just . urlText . fst), Column "head" (Just . shaText . snd)]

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

planKind, launchedKind, moreKind :: Text
planKind = "plan_approved"
launchedKind = "launched"
moreKind = "more"
