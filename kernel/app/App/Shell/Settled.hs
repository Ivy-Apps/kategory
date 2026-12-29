-- | A run once what GitHub and its Fuel already decide is recorded, and the advice that follows.
module App.Shell.Settled (
    adviceOf,
    readyOf,
    gatheredText,
    fuelSetText,
    settledAdvice,
    dueBefore,
    settledFirst,
    relayEnding,
    delivered,
) where

import App.Command (RunCommand (..), noteLines)
import App.Next (
    Action (AwaitOn),
    Advice (..),
    Awaited (CiOn),
    Facts (..),
    Tools,
    advise,
    deliver,
    deliverMore,
    deliverPrompt,
    due,
    explained,
    handsBack,
    nothingRead,
    skippable,
 )
import App.Next qualified as Advice
import App.Ready qualified as Ready
import App.Record (Option (..))
import App.Render qualified as Render
import App.Route (cdThen)
import App.Shell.Commit (
    Loaded (..),
    Output (..),
    Plan (..),
    Stamp (..),
    Written (..),
    commit,
    explainIn,
    keptEvents,
    keptLines,
    printed,
    recordedLines,
 )
import App.Shell.Replay (worktreeOf)
import App.Show (briefPart)
import App.Show qualified as View
import Data.Aeson qualified as Aeson
import Data.Bifunctor (bimap)
import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Engine.Graph.Step (SomeOutcome (..))
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Graph.Stored.Step.Fuel (Outcome (LevelSet))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Principal (Principal (..))
import Facts.Questions.Api (Above (ParentRun))
import Facts.Questions.Api qualified as Ask
import Facts.Workgraph.Api qualified as Task
import Processes.Handover.Api (drainPace)
import Processes.Handover.Api qualified as Relay
import Processes.Hooks.Api (resumePrompt)
import Processes.Hooks.Api qualified as Hook
import Run.Catalog (AnyOutcome (..), Layer (FuelLayer))
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold qualified as Fold
import Run.Job (BriefPart (..))
import Run.Stall (
    Activity (..),
    OpenSpan (..),
    lastActivity,
    stallAfter,
    stalls,
 )
import Run.State (RunState (..))
import Run.State qualified as State
import Run.Strictness (Strictness (..), strictness)
import Run.Table (Steps)
import Run.Wake qualified as Wake
import Shared.Console (Exit (..), Failure (..))
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.FlowName (ledOf)
import Shared.Stored.Fuel (Fuel)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (runFlowName)
import Shared.Stored.Words (tshow)

{- | What @state next@ records and prints, and the advice's action: what GitHub
and the run's Fuel already decide is recorded first, then the advice: its line,
the commands its parent runs ('parentRuns', given the worktree's top when the
command runs in it), the last refusal until the next event, its facts indented, the step's lead and
task text. The advice leads, so a refusal never reads as the next action;
under it, where the run is and each option, one per line. The advice is
as 'shown' leaves it.
-}
adviceOf ::
    Steps ->
    (Advice -> Advice) ->
    Facts ->
    [Text] ->
    Maybe FilePath ->
    Tools ->
    Stamp ->
    Loaded ->
    ([Envelope], Advice, Output)
adviceOf steps shown facts told top tools stamp run = (map (.envelope) new, advice, out)
  where
    (new, settled, unsynced, advised) = settledAdvice steps facts stamp run
    advice = shown advised
    out =
        printed (recordedLines new)
            <> delivered settled.state (deliver tools settled.state.start advice.action)
            <> printed
                ( parentRuns top settled.state.start advice
                    <> foldMap (<> "\n") (deliverMore tools settled.state.start advice)
                    <> foldMap (foldMap (<> "\n") . noteLines) settled.state.refused
                    <> Text.concat
                        [ "  " <> line <> "\n"
                        | line <-
                            explained tools settled.state.start advice
                                <> told
                                <> unsynced
                                <> advice.facts
                                <> foldMap (pure . View.limitLine) (Wake.usageLimitAt run.logged)
                                <> stallLines stamp.ts facts.lastLogged run
                                <> skippable settled.state
                        ]
                    <> ( if Text.null advice.prompt
                            then ""
                            else "\n" <> deliverPrompt settled.state.start advice <> "\n"
                       )
                )

{- | What @state next --json@ records and prints: what 'adviceOf' records,
then the ready list of the same advice ('Ready.readyJson'), each spawn with
the brief @state brief@ prints for it.
-}
readyOf ::
    Steps -> Facts -> Stamp -> Loaded -> ([Envelope], Either Failure Aeson.Value)
readyOf steps facts stamp run =
    ( map (.envelope) new
    , Ready.readyJson start (NonEmpty.head settled.logged).ts
        <$> traverse
            briefed
            (Ready.listed settled.g kept settled.state advice)
    )
  where
    (new, settled, _, advice) = settledAdvice steps facts stamp run
    start = settled.state.start
    kept = keptLines settled
    briefed listed =
        let (role, part) = case listed of
                Ready.OnAssignment r assignment -> (r, assignmentPart assignment)
                Ready.OfStep r _ -> (r, Whole Nothing)
         in bimap
                (unbriefed role)
                (listed,)
                (briefPart steps settled.g settled.state (worktreeOf start kept) role part)
    assignmentPart = \case
        Advice.ForTask task -> Whole (Just task)
        Advice.ForSlice slice -> OfSlice slice
        Advice.ForReviewer slot -> OfReviewer slot
        Advice.ForVerifier group -> OfVerifier group
    -- A spawn the kernel lists is one it briefs: a refusal here is the kernel's fault.
    unbriefed role refusal =
        Failure
            Outage
            ("the ready list's " <> roleText role)
            ("the kernel lists a spawn it cannot brief: " <> tshow refusal)
            (pure "state next")

{- | The sources the advice carries ('Advice.gathered'), after a blank line:
@state next@ prints them last, below its prompt. A hook never does: a
harness caps what a hook prints.
-}
gatheredText :: [Text] -> Text
gatheredText = \case
    [] -> ""
    lines' -> Text.unlines ("" : lines')

{- | The lead's Fuel rows at its run's level, after a blank line, while the
newest step the run took set that level: init's for a task child or a 10x,
else @fuel.set@'s. Not after, so later calls spend no tokens on it.
-}
fuelSetText :: Loaded -> Text
fuelSetText run =
    foldMap
        ("\n" <>)
        ( Render.fuelBlock (runFlowName run.state.start.flow)
            =<< levelJustSet (keptLines run)
        )

-- | The level the run's newest taken step set, if it set one.
levelJustSet :: [Envelope] -> Maybe Fuel
levelJustSet logged =
    listToMaybe
        [ level
        | AnyOutcome FuelLayer (SomeOutcome _ _ (LevelSet level)) <-
            take 1 [taken | Took _ taken <- map (.event) (reverse logged)]
        ]

{- | The stall report of a live run as it was loaded, before this command
wrote: one line per run, open span or running child run quiet past
'stallAfter'. None for a run over, which logs no more.
-}
stallLines :: UTCTime -> [(RunId, UTCTime)] -> Loaded -> [Text]
stallLines at children run = case State.over run.state of
    True -> []
    False -> map (View.stallLine at) (stalls at stallAfter activity)
  where
    activity =
        Activity
            { lastEvent = lastActivity run.logged
            , spans =
                [ OpenSpan worker.role worker.spawnedAt line.ts
                | worker <- run.state.workers
                , line <- toList run.logged
                , line.seq == worker.spawnedAt
                ]
            , children
            }

{- | Under a child's hand-back of its awaited CI, the commands its parent
runs from its own worktree to record the result in the child's run: each
outcome after a @cd@ to the child's worktree, whose top is given when the
command runs in it. The route hook lets a parent's record reach its child's
run (#479).
-}
parentRuns :: Maybe FilePath -> Start -> Advice -> Text
parentRuns top start advice =
    Text.concat
        [ "Parent runs: " <> cdThen at option.command <> "\n"
        | Just at <- [top]
        , ByRole {} <- [start.principal]
        , AwaitOn (CiOn _) <- [advice.action]
        , option <- advice.leads
        ]

{- | The run once what GitHub and its Fuel already decide is recorded ('due'):
the lines written, the run, what was due but refused (told, not stored), and
the advice there. It reads only the fold: a due outcome that ends the run
re-snapshots no file (a known gap).
-}
settledAdvice ::
    Steps -> Facts -> Stamp -> Loaded -> ([Written], Loaded, [Text], Advice)
settledAdvice steps facts stamp run =
    ( new
    , settled
    , unsynced
    , drainedIf
        . Advice.heldBy settled.state.start holding
        . researchStoppedIf
        . Advice.resumesLapsed stamp.ts settled.logged settled.state
        $ advise steps settled.g facts settled.state
    )
  where
    (new, settled, unsynced) = settledRun facts stamp run
    atWork = Hook.atWork steps settled.state
    -- A child run's lead holds the run by its child run alone: its span is telemetry.
    holding = filter (not . Fold.leadsChildRuns settled.g . (.family)) atWork
    researchStoppedIf advice =
        case ( Fold.researchStops (keptLines settled) settled.state
             , strictness settled.state.start
             , Fold.unreadyAt (keptLines settled) settled.state
             ) of
            (True, _, _) -> Advice.researchStopped advice
            -- A strict review refuses the enough of a loop with no research to plan on.
            (False, Strict, Just loop) -> Advice.unreadyDropped loop advice
            (False, Strict, Nothing) -> advice
            (False, Lenient, _) -> advice
    -- A lead in handover mode starts no new work, but one that paces its own
    -- drain keeps its whole advice until it handed over ("Processes.Handover.Logic.Relay").
    drainedIf advice =
        case ( Relay.modeOf stamp.session (keptLines settled)
             , drainPace settled.state.start.flow
             ) of
            (Relay.Leads, _) -> advice
            (Relay.HandsOver Relay.Drains, Relay.LeadPaces) ->
                advice {Advice.facts = Relay.drainFact Relay.LeadPaces : advice.facts}
            (Relay.HandsOver Relay.Drains, Relay.HoldsNewWork) -> held Relay.Drains advice
            (Relay.HandsOver Relay.HandedOn, _) -> held Relay.HandedOn advice
    held handing =
        Advice.drained
            ( relayEnding
                facts.launcher
                settled.state
                (worktreeOf settled.state.start settled.logged)
                (keptEvents settled)
            )
            handing
            (Relay.owing stamp.session (keptLines settled))
            atWork
            settled.state.fans

{- | The run once every outcome 'due' names is committed, one by one: the
lines written, the run, and what was due but refused (told, not stored).
-}
settledRun :: Facts -> Stamp -> Loaded -> ([Written], Loaded, [Text])
settledRun facts stamp current = case due facts current.state of
    Nothing -> ([], current, [])
    Just event -> case commit stamp current [(Cli, event)] of
        -- Nobody asked for it, so it is told and not stored.
        Left refusal ->
            ( []
            , current
            ,
                [ "PR sync refused: "
                    <> (explainIn current.g current.state refusal).why
                ]
            )
        Right (lines', after) ->
            let (more, final, notes) = settledRun facts stamp after
             in (lines' <> more, final, notes)

{- | What an ask commits first: the outcomes 'due' names, as @state next@
would, and the run they leave. An architect's @adopt.done@ is one, so no
ask meets its talk's design still confirmed. Read with no GitHub facts, as
the ask reads none; another command commits nothing first.
-}
dueBefore :: RunCommand -> Stamp -> Loaded -> ([Event], Loaded)
dueBefore command stamp run = case command of
    AskOwn {} -> settledEvents
    AskFrom {} -> settledEvents
    Record _ -> none
    RecordUnknown _ -> none
    Brief _ _ -> none
    ShowRun -> none
    Override _ _ -> none
    Void _ _ -> none
    RuleOn {} -> none
    Forward _ _ -> none
    Retry {} -> none
    Answer {} -> none
    Park _ _ -> none
    StopRun _ -> none
    Pending -> none
    ListRequirements -> none
    NoteOn {} -> none
    MoveEpic _ _ -> none
    RaiseFrom _ _ -> none
  where
    none = ([], run)
    settledEvents =
        let (written, settled, _) = settledRun nothingRead stamp run
         in (map (.envelope.event) written, settled)

-- | The plan with the due events ahead of its own, each printed as @state next@ prints it.
settledFirst :: [Event] -> Plan -> Plan
settledFirst owed planned =
    Plan
        (owed <> planned.events)
        ( \after written ->
            printed (recordedLines [w | w <- written, w.envelope.event `elem` owed])
                <> planned.say after written
        )

{- | How the session ends once it handed its run over: the launcher starts
the successor of a run the user started, under the skill its flow begins
with; a spawned lead's caller resumes it, and with no launcher the user does.
The events are the run's kept log, which counts its restarts. The launch
line first moves to the run's place ('worktreeOf'), so it runs from any
directory: the launcher ends the old session from where it ran, and
@state@ finds the run from there.
-}
relayEnding :: Maybe Text -> RunState -> AbsPath -> [Event] -> Relay.Ending
relayEnding launcher state place events =
    case (Ask.deliver state.start.principal, ledOf (runFlowName state.start.flow)) of
        (Ask.TheUser, Just flow) ->
            let prompt = resumePrompt flow state.run
             in maybe (Relay.UserResumes prompt) (Relay.Launches . launched prompt) launcher
        (Ask.TheUser, Nothing) -> Relay.EndsByHand
        (Ask.TheCaller, _) -> Relay.EndsByHand
        (ParentRun _, _) -> Relay.EndsByHand
  where
    launched prompt command =
        cdThen
            (absPathText place)
            (Relay.launchLine command (runIdText state.run) (Relay.restarts events) prompt)

{- | A hand-back line under a parent carries the run, a line per task ruled
IMPORTANT and its rulings (law Audit), and is delivered.
-}
delivered :: RunState -> Text -> Output
delivered state line
    | handsBack line =
        let handback =
                Ask.handback
                    line
                    state.run
                    (foldMap Task.importantLines state.fans)
                    state.rulings
         in Output handback (Just handback) Nothing
    | otherwise = printed (line <> "\n")
