-- | A root run with its child runs, built from the events of each.
module State.Protocol.LineageGen (
    rootOf,
    member,
    readFrom,
    engineer,
    onRound,
    tenX,
    sessionBy,
    ready,
    one,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import State.Category.Fuel (Fuel (Balanced))
import State.Category.Graph (OpenGraph)
import State.Protocol.Lineage (Lineage (..), Member (..))
import State.Run.Event hiding (Url)
import State.Run.Event qualified as Event (Start (..), Url (..))
import State.Run.EventGen (fuelSet, lineOf, runId, start)
import State.Run.Fold (replay)
import State.Run.RunGen (flowGraph, plainTask, tenXGraph, tenXLog)
import State.Run.Trigger (Trigger)
import State.Step.Ship (Outcome (ReadyDone))

rootOf :: Member -> Lineage
rootOf = \case
    Read lineage -> lineage
    Unread missing -> error ("not read: " <> show missing)

member :: OpenGraph -> RunId -> Start -> [Event] -> [Member] -> Member
member graph of' from events =
    readFrom
        graph
        (NonEmpty.zipWith (lineOf of') (0 :| [1 ..]) (Started from :| events))

readFrom :: OpenGraph -> NonEmpty Envelope -> [Member] -> Member
readFrom graph logged =
    Read . Lineage logged graph (either (error . show) id (replay graph logged))

engineer :: Text -> [Event] -> Member
engineer name events = member (flowGraph EngineerFlow) (runId name) start events []

onRound :: Text -> Event.Url -> [Event] -> Member
onRound name url events =
    member
        (flowGraph EngineerFlow)
        (runId name)
        start {Event.principal = ByUser (RoundOn url)}
        events
        []

-- | A 10x at its fan-out with tasks @t1@ and @t2@, then these events: the first is at seq 4.
tenX :: [Event] -> [Member] -> Member
tenX events =
    readFrom tenXGraph (tenXLog (plainTask "t1" [] :| [plainTask "t2" []]) events)

sessionBy :: Trigger -> Event
sessionBy trigger =
    SessionStarted (Session (Harness "claude-code") Nothing Nothing trigger Nothing)

-- | The run's PR handed over ready.
ready :: Event.Url -> [Event]
ready url =
    [ fuelSet Balanced
    , Overridden (StateName "ready") "a test's PR"
    , stepTook (ReadyDone url)
    ]

one :: Event.Url
one = Event.Url "https://github.com/acme/api/pull/1"
