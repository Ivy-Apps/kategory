-- | A root run with its child runs, built from the events of each.
module State.Protocol.LineageGen (
    rootOf,
    member,
    engineer,
    engineerFrom,
    onRound,
    tenX,
    led,
    leadTranscript,
    sessionBy,
    sessionEnd,
    later,
    finished,
    stopped,
    note,
    ready,
    one,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Time (NominalDiffTime, addUTCTime)
import State.Artifact (AbsPath)
import State.Category.Fuel (Fuel (Balanced))
import State.Protocol.Lineage (Lineage (..), Member (..))
import State.Run.Event hiding (Url)
import State.Run.Event qualified as Event (Start (..), Url (..))
import State.Run.EventGen (absolutePath, fuelSet, lineOf, runId, start)
import State.Run.Fold (replay)
import State.Run.Observation (
    Observation (SessionEnded),
    SessionEndReason (EndedByLogout),
 )
import State.Run.RunGen (flowGraph, plainTask, tenXLog)
import State.Run.Tier (Tier (Useful))
import State.Run.Trigger (Trigger (..))
import State.Step.Ship (Outcome (GapsDone, ReadyDone))

rootOf :: Member -> Lineage
rootOf = \case
    Read lineage -> lineage
    Unread missing -> error ("not read: " <> show missing)

member :: RunId -> Start -> [Event] -> [Member] -> Member
member of' from events =
    readFrom
        (runFlowName from.flow)
        (NonEmpty.zipWith (lineOf of') (0 :| [1 ..]) (Started from :| events))

readFrom :: FlowName -> NonEmpty Envelope -> [Member] -> Member
readFrom flow logged =
    Read
        . Lineage logged (either (error . show) id (replay (flowGraph flow) logged))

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

-- | An engineer run that session @a@ bound, then these sessions' lines: the first is at seq 2.
led :: RunId -> Start -> [(SessionId, Event)] -> Member
led of' from events =
    readFrom EngineerFlow (NonEmpty.zipWith by (0 :| [1 ..]) logged) []
  where
    logged = (lead, Started from) :| (lead, sessionBy (ByInit Nothing)) : events
    lead = SessionId "a"
    by n (session, event) = (lineOf of' n event) {session = Just session}

-- | Where every session of these runs writes its transcript.
leadTranscript :: AbsPath
leadTranscript = absolutePath "/t/a.jsonl"

sessionBy :: Trigger -> Event
sessionBy trigger =
    SessionStarted
        (Session (Harness "claude-code") (Just leadTranscript) Nothing trigger Nothing)

sessionEnd :: Event
sessionEnd = Observed (SessionEnded EndedByLogout Nothing)

-- | The run, each of its own lines logged this much later.
later :: NominalDiffTime -> Member -> Member
later wait root = Read lineage {logged = delayed <$> lineage.logged}
  where
    lineage = rootOf root
    delayed line = line {ts = addUTCTime wait line.ts}

-- | The run's way out of its flow, once its Fuel is set.
finished :: [Event]
finished = [Overridden (StateName "gaps") "a test's end", stepTook GapsDone]

stopped :: Event
stopped = Stopped (Stop Blocked "enough")

note :: Event
note = Noted "topic" "text" mempty Useful

-- | The run's PR handed over ready.
ready :: Event.Url -> [Event]
ready url =
    [ fuelSet Balanced
    , Overridden (StateName "ready") "a test's PR"
    , stepTook (ReadyDone url)
    ]

one :: Event.Url
one = Event.Url "https://github.com/acme/api/pull/1"
