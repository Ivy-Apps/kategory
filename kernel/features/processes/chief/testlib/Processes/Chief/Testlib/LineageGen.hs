-- | A root run with its child runs, built from the events of each.
module Processes.Chief.Testlib.LineageGen (
    rootOf,
    member,
    readFrom,
    holding,
    engineer,
    engineerFrom,
    onRound,
    tenX,
    led,
    ledRun,
    leadSession,
    leadTranscript,
    sessionBy,
    sessionEnd,
    closedByChief,
    inSessionOf,
    logging,
    later,
    finished,
    stopped,
    stoppedShort,
    logsFile,
    note,
    ready,
    spawned,
    saidReady,
    one,
    openQuestion,
    running,
    live,
    at,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Engine.Graph.Step (StateName (..))
import Engine.Run.Stored.Child (
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (EngineEvent (..), Session (..), Start)
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (Principal (..))
import Engine.Run.Stored.Span (Harness (..))
import Engine.Run.Stored.Weight (Weight (Important))
import Engine.Testlib.ChildGen (childOf)
import Facts.Delivery.Data.Stored.Step.Ship (Outcome (GapsDone, ReadyDone))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Questions.Data.Stored.Question (Kind (Pick), Question (..))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..), leaderOf)
import Processes.Chief.Logic.LiveSessions (
    Activity,
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Logic.Waiting (
    Due (DueNow),
    Ending (EndStopped),
    OpenQuestion (..),
    Root (..),
 )
import Processes.Hooks.Data.Stored.Observation (
    Observation (SessionEnded),
    SessionEndReason (EndedByChiefsClose, EndedByLogout),
 )
import Run.Event
import Run.State (RunState (..))
import Run.State qualified as State (over)
import Run.Testlib.LogLines (fuelSet, inSession, lineOf, start)
import Run.Testlib.RunGen (flowGraph, replayedOn, tenXLog)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (File),
    FileArtifact (..),
    FileKind,
    FileRef (..),
    Size (..),
    sha256Of,
 )
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (RunId, SessionId (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (
    Repo (..),
    Shape (..),
    runFlowName,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Event (Url (..))
import Shared.Stored.Tier (Tier (Useful))
import Shared.Stored.Trigger (Trigger (..))
import Shared.Testlib.Spelled (absolutePath, oneLine, run, runId)
import Shared.Testlib.TaskFixtures (plainTask, refTo)

rootOf :: Member -> Lineage
rootOf = \case
    Read lineage -> lineage
    Unread missing -> error ("not read: " <> show missing)

member :: RunId -> Start -> [Event] -> [Member] -> Member
member of' from events =
    readFrom
        (runFlowName from.flow)
        (NonEmpty.zipWith (lineOf of') (0 :| [1 ..]) (OfEngine (Started from) :| events))

readFrom :: FlowName -> NonEmpty Envelope -> [Member] -> Member
readFrom flow logged = Read . Lineage logged (replayedOn (flowGraph flow) logged)

-- | The run with these children in place of its own.
holding :: [Member] -> Member -> Member
holding children root = Read (rootOf root) {children}

engineer :: Text -> [Event] -> Member
engineer = engineerFrom start

engineerFrom :: Start -> Text -> [Event] -> Member
engineerFrom from name events = member (runId name) from events []

onRound :: Text -> Event.Url -> [Event] -> Member
onRound name url = engineerFrom start {Event.principal = ByUser (RoundOn url)} name

-- | A 10x at its fan-out with tasks @t1@ and @t2@, then these events: the first is at seq 4.
tenX :: [Event] -> [Member] -> Member
tenX events =
    readFrom TenXFlow (tenXLog (plainTask "t1" [] :| [plainTask "t2" []]) events)

-- | A run that 'leadSession' bound, then these sessions' lines: the first is at seq 2.
led :: RunId -> Start -> [(SessionId, Event)] -> Member
led of' from events =
    readFrom (runFlowName from.flow) (NonEmpty.zipWith by (0 :| [1 ..]) logged) []
  where
    logged =
        (leadSession, OfEngine (Started from))
            :| (leadSession, sessionBy (ByInit Nothing))
            : events
    by n (session, event) = inSession session (lineOf of' n event)

-- | The user's engineer run of this name, every line of it by the session that leads it.
ledRun :: Text -> [Event] -> Member
ledRun name = led (runId name) start . map (leadSession,)

-- | The session that leads a run of 'led'.
leadSession :: SessionId
leadSession = SessionId "a"

-- | Where every session of these runs writes its transcript.
leadTranscript :: AbsPath
leadTranscript = absolutePath "/t/a.jsonl"

sessionBy :: Trigger -> Event
sessionBy trigger =
    OfEngine
        ( SessionStarted
            (Session (Harness "claude-code") (Just leadTranscript) Nothing trigger Nothing)
        )

sessionEnd :: Event
sessionEnd = Observed (SessionEnded EndedByLogout Nothing)

-- | The run as chief closes it, dead: the end of the session that leads it, then a stop unless it was over.
closedByChief :: Member -> Member
closedByChief root
    | State.over (rootOf root).state = ended
    | otherwise =
        logging
            (SessionId "chief")
            (OfEngine (Stopped (Stop ClosedByChief "its session is gone")))
            ended
  where
    ended = foldr (`logging` closing) root (leaderOf (rootOf root).logged)
    closing = Observed (SessionEnded EndedByChiefsClose Nothing)

-- | The run, every line of it written in this session.
inSessionOf :: SessionId -> Member -> Member
inSessionOf session member' = Read lineage {logged = inSession session <$> lineage.logged}
  where
    lineage = rootOf member'

-- | One more line, by this session, a second after the last.
logging :: SessionId -> Event -> Member -> Member
logging session event root = readFrom name (lineage.logged <> pure line) lineage.children
  where
    lineage = rootOf root
    name = runFlowName lineage.state.start.flow
    newest = NonEmpty.last lineage.logged
    line =
        (inSession session (lineOf newest.run (newest.seq + 1) event))
            { ts = addUTCTime 1 newest.ts
            }

-- | The run, each of its own lines logged this much later.
later :: NominalDiffTime -> Member -> Member
later wait root = Read lineage {logged = delayed <$> lineage.logged}
  where
    lineage = rootOf root
    delayed line = line {ts = addUTCTime wait line.ts}

-- | The run's way out of its flow, once its Fuel is set.
finished :: [Event]
finished = [OfEngine (Overridden (StateName "gaps") "a test's end"), stepTook GapsDone]

stopped :: Event
stopped = OfEngine (Stopped enough)

-- | How a run ended by 'stopped'.
stoppedShort :: Ending
stoppedShort = EndStopped enough

enough :: Stop StopCause
enough = Stop (Gave Blocked) "enough"

-- | The run logs its file of this kind at this path.
logsFile :: FileKind -> FilePath -> Event
logsFile kind path =
    OfNote
        ( ArtifactLogged
            (File (FileArtifact kind ref))
            Nothing
            Nothing
            mempty
            Useful
        )
  where
    ref = FileRef (absolutePath path) (sha256Of "the file") (Size 8)

note :: Event
note = OfNote (Noted "topic" "text" mempty Useful)

-- | The run's PR handed over ready.
ready :: Event.Url -> [Event]
ready url =
    [ fuelSet Balanced
    , OfEngine (Overridden (StateName "ready") "a test's PR")
    , stepTook (ReadyDone url)
    ]

-- | The 10x's child run @c1@ spawned for its task @t1@.
spawned :: Event
spawned = OfWorkgraph (Spawned (childOf "c1" "t1"))

-- | The 'spawned' child's hand-back of its PR.
saidReady :: Event.Url -> Event
saidReady url =
    OfWorkgraph
        ( HandedBack
            (runId "c1")
            (Just (refTo "t1"))
            (Finished (oneLine (urlText url)) Important)
        )

one :: Event.Url
one = Event.Url "https://github.com/acme/api/pull/1"

-- | An open question with this id, its root run in this repo and led by no session.
openQuestion :: QId -> Maybe Repo -> OpenQuestion
openQuestion qid@(QId asker number) place =
    OpenQuestion
        { root = Root asker EngineerFlow place
        , lead = Nothing
        , question = Question qid Pick (oneLine "Which?")
        , due = DueNow
        , line = number
        , askedAt = at number
        }

-- | Only these sessions run, their transcripts below this directory.
running :: FilePath -> [LiveSession] -> LiveSessions
running dir = LiveSessions (absolutePath dir)

-- | The session of this id, untitled, doing this since nobody knows when.
live :: Text -> Activity -> LiveSession
live name activity = LiveSession {id = SessionId name, activity, title = Nothing, since = Nothing}

-- | When a run's line at this seq was logged: this many seconds from the first.
at :: Natural -> UTCTime
at n = (lineOf run n (OfEngine (Started start))).ts
