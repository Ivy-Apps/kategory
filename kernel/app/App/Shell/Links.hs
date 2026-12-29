-- | Gaps changed and linked, a need closed: events appended to the log of the run that holds the line.
module App.Shell.Links (
    changeGap,
    closeNeed,
    rootRun,
) where

import App.Command (CommandRefusal (..), outsideRunTree, refusalCode)
import App.Effects.Log (Appending (..), Log, eventsOnly)
import App.Effects.Log qualified as Log
import App.Shell.Commit (
    Loaded (..),
    Output (..),
    Plan (..),
    Unplanned (..),
    heldAlready,
    now,
    record,
    recorded,
 )
import App.Shell.OnRun (Ran (..), loadedBy, noRun)
import App.Shell.Program (Shell)
import App.Shell.Reading (resumedRun)
import App.Shell.Replay (
    replayed,
    replayedLeniently,
    replayedRun,
    startedAs,
 )
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (for_)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Effectful (Eff, (:>))
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Run.Stored.Event (RefusalCode (..), Start (..))
import Engine.Run.Stored.Principal (parentRun)
import Facts.Gaps.Api (GapEvent (..))
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Api qualified as GapCluster
import Facts.Questions.Api (QuestionEvent (..))
import Processes.Steps.Api qualified as Steps
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Stored.Id (EventRef (..), RunId, eventRefText)
import Shared.Stored.StepArtifact (NonBlank)

{- | @state gap proposed|fixed|wontfix|source|same <run:seq>@: the gap's
status, source or link event, appended to the gap's own run under its lock,
in any state the run is in, and in a run the flow's graph has changed under
since too, replayed leniently ('replayedLeniently'). A seq that is no gap,
or a gap closed already, is refused there and logged; a run the store lacks
is only told. A move or a link is decided across runs first ('movePlan',
'linkPlan'), as only the root's run says whether a link still holds.
-}
changeGap ::
    (Shell es) => EventRef -> Gap.GapChange -> Eff es (Either Failure Text)
changeGap ref change = case change of
    Gap.Moves move -> acrossRuns ref.run (movePlan ref move)
    Gap.Sources source ->
        inRunOf replayedLeniently ref (OfGap (GapSourced ref.seq source)) unknown fix
    Gap.SameAs root -> acrossRuns root.run (linkPlan ref root)
  where
    acrossRuns named plan =
        inRunWith
            (Log.appendingBeside (Log.GapLinked named) ref.run)
            replayedLeniently
            ref
            plan
            unknown
            fix
    unknown = State.UnknownGap ref.seq change []
    fix = "state resume" `commented` "it names the open gaps, each as run:seq"

{- | The move of gap @gap@, refused while it is linked to a gap that still
holds it ('GapCluster.linkedTo'), as its root moves for it. The refusal
names the cluster's root ('GapCluster.rootOf'), not the gap linked to, so
its fix line works at any chain depth. A member of a voided root is open
again and moves. The rest is the fold's to judge.
-}
movePlan ::
    EventRef ->
    Gap.GapMove ->
    [(RunId, Either Log.Unread Log.Logged)] ->
    Loaded ->
    Either Unplanned Plan
movePlan gap move others run =
    Plan [OfGap (GapMoved gap.seq move)] (const recorded)
        <$ notLinked
            (GapCluster.linksAmong (gapsAround others run.state))
            gap
            (Gap.Moving move)

{- | The link of gap @dup@ to the gap @root@ names, decided across runs
('GapCluster.decideLink') over the dup's run and the runs beside it: its
@gap_same@, nothing when the link holds already, or the refusal. A dup
linked to a root that still holds it links nowhere else; a member of a
voided root is open again. The dup's own state, open, is the fold's to
judge.
-}
linkPlan ::
    EventRef ->
    EventRef ->
    [(RunId, Either Log.Unread Log.Logged)] ->
    Loaded ->
    Either Unplanned Plan
linkPlan dup root others run =
    case GapCluster.decideLink named (`Map.lookup` statuses) dup root of
        GapCluster.Link ->
            Plan [OfGap (GapSame dup.seq root)] (const recorded)
                <$ notLinked named dup (Gap.Linking root)
        GapCluster.AlreadyHolds ->
            Right
                (heldAlready ("gap " <> eventRefText dup <> " same as " <> eventRefText root))
        GapCluster.Refused why -> Left (Refusing (LinkRefused dup root why))
  where
    statuses = gapsAround others run.state
    named = GapCluster.linksAmong statuses

-- | Refuses the change of a gap linked to one that still holds it, naming its cluster's root.
notLinked ::
    GapCluster.Links -> EventRef -> Gap.StatusChange -> Either Unplanned ()
notLinked named gap change =
    for_ (GapCluster.linkedTo named gap) $ \_ ->
        Left . Refusing . StepRefused . Steps.ByFold $
            State.GapLinked gap (GapCluster.rootOf named gap) change

{- | Every gap of this run and the runs beside it, each replayed leniently,
by its status. A run beside that does not read or replay holds no gap.
-}
gapsAround ::
    [(RunId, Either Log.Unread Log.Logged)] ->
    RunState ->
    Map EventRef Gap.GapStatus
gapsAround others current =
    Map.fromList
        [ (EventRef state.run n, tracked.status)
        | state <- current : beside
        , (n, tracked) <- state.gaps
        ]
  where
    beside =
        [ state
        | (other, Right Log.Logged {events = first : rest}) <- others
        , other /= current.run
        , Right (_, state) <- [replayedLeniently other (first :| rest)]
        ]

{- | @state record user_needed <run:seq> --done@: the need's close,
appended to the need's own run as a gap move is ('inRunOf'), when that run
shares the caller's run tree: the same root run ('rootRun'). The caller's
run is the one 'resumedRun' finds. A run outside that tree, the store lacking
it too, is refused before any append, and only told.
-}
closeNeed ::
    (Shell es) => EventRef -> Maybe NonBlank -> Eff es (Either Failure Text)
closeNeed ref note = runExceptT $ do
    caller <- except . maybe (Left noRun) Right =<< ExceptT resumedRun
    sameTree <- lift $ (==) <$> rootRun caller <*> rootRun ref.run
    Monad.unless sameTree $ do
        state <- ExceptT (replayedRun caller)
        except . Left . outsideRunTree ref caller $ State.openNeeds state
    ExceptT $
        inRunOf
            replayed
            ref
            (OfQuestion (UserNeededDone ref.seq note))
            (State.NoOpenNeed ref.seq [])
            ("state resume" `commented` "it lists what is owed to the user, each as run:seq")

{- | The run a run's tree grows from: its parent's root, else itself. A run
the store lacks, or whose first line this state cannot read, is its own root.
-}
rootRun :: (Log :> es) => RunId -> Eff es RunId
rootRun run =
    startedAs run
        >>= maybe (pure run) rootRun . (>>= parentRun . (.principal))

{- | The event for the line @ref@ names, appended to that line's run under
its lock, as this replays it, whichever run the worktree holds: refused
there and logged as any event is. A run the store lacks is only told, with
the code of @unknown@, what the run would refuse, and @fix@.
-}
inRunOf ::
    (Shell es) =>
    (RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)) ->
    EventRef ->
    Event ->
    State.Refusal ->
    Text ->
    Eff es (Either Failure Text)
inRunOf replaying ref event =
    inRunWith
        (\decide -> Log.appending ref.run (decide []))
        replaying
        ref
        (\_ _ -> Right (Plan [event] (const recorded)))

{- | 'inRunOf', the plan decided under this lock of the line's run, over
the logs of the runs it reads beside it.
-}
inRunWith ::
    (Shell es) =>
    ( ( [(RunId, Either Log.Unread Log.Logged)] ->
        Either Log.Unread Log.Logged ->
        (Appending, Ran Output)
      ) ->
      Eff es (Ran Output)
    ) ->
    (RunId -> NonEmpty Envelope -> Either Failure (OpenGraph, RunState)) ->
    EventRef ->
    ([(RunId, Either Log.Unread Log.Logged)] -> Loaded -> Either Unplanned Plan) ->
    State.Refusal ->
    Text ->
    Eff es (Either Failure Text)
inRunWith lock replaying ref plan unknown fix = do
    stamp <- now
    lock (loadedBy replaying ref.run . recording stamp) <&> \case
        NoRun -> Left noSuchLine
        Ran result -> (.text) <$> result
  where
    recording stamp others run =
        Bifunctor.first eventsOnly (record stamp run (repeat Cli) (plan others run))
    noSuchLine =
        Failure
            BadInput
            ( (refusalCode (StepRefused (Steps.ByFold unknown))).codeText
                <> " "
                <> eventRefText ref
            )
            "no such run in the run store"
            (pure fix)
