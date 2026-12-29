-- | Hooks that open a span: an agent spawned, started and bound to its run.
module App.Shell.HookStart (
    spawnRefusalIn,
    spanHead,
    targetAt,
    selfBound,
    linkSpan,
    boundOrHere,
    liveHere,
    workerStarted,
    leadStarted,
    lateBind,
    spawnAnswer,
    subagentSpan,
    AdviceReads (..),
    readForAdvice,
    hookAdvice,
    onHookRun,
) where

import App.Command (failureText)
import App.Next (Advice (..), Facts (..), PullRequest (..), Tools)
import App.Next qualified as Advice
import App.Ready qualified as Ready
import App.Route (Target (..))
import App.Shell.Commit (
    Loaded (..),
    LockedRun (..),
    Output (..),
    Plan (..),
    Stamp (..),
    Written (..),
    childrenTold,
    commit,
    keptLines,
    nextSeq,
    printed,
    record,
    recordedLines,
    refusedText,
 )
import App.Shell.Gather (readFacts)
import App.Shell.Here (checkoutAt, drainPace, gitAt, harnessTools, toplevelAt)
import App.Shell.OnRun (Ran (..), onLog, onRun)
import App.Shell.Program (Answer (..), Shell, mapSaid)
import App.Shell.Replay (
    liveAt,
    parentRun,
    replayedRun,
    runAt,
    startedAs,
    worktreeOf,
 )
import App.Shell.Settled (adviceOf, settledAdvice)
import App.Show (Holding (..), WorkerBegin (..), workerBegin)
import App.Store.Log qualified as Log
import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (toList, traverse_)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Effectful (Eff)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Graph.Graph (OpenGraph (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Model,
    SpanOrigin (..),
    SpanStart (..),
 )
import Engine.Run.Stored.Span qualified as Event (Harness (..))
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (GoalInstruction),
    NoteEvent (..),
 )
import Facts.Workgraph.Api (SliceMove (..), WorkgraphEvent (..))
import Facts.Workgraph.Logic.Slice qualified as Slice
import Processes.Handover.Api qualified as Relay
import Processes.Handover.Data.Stored.SelfResume (SelfResume (..), SpawnRefusal)
import Processes.Hooks.Api (
    Call (..),
    Earlier (..),
    HookSpawn (..),
    Lookup (..),
    Slot,
    SpanLink (..),
    Spawn (..),
    ToolCallId,
    aboutKnown,
    aboutRun,
    bindingFile,
    boundToOthers,
    goalFile,
    initSession,
    keyOf,
    modelFile,
    modelIn,
    offAdvice,
    resolve,
    restartOf,
    reviewerSlot,
    reviewerSpent,
    reviewerUnplanned,
    selfResumeSource,
    silent,
    sliceSentSource,
    spanContinuedSource,
    spanOfCall,
    spanStarted,
    spanStartedSource,
    spawnedAt,
    verifierUnbriefed,
 )
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Workflows.Slot (
    bindSelf,
    callerSpan,
    slotFor,
    slotRead,
    slotSpan,
    writeBinding,
    writeLink,
 )
import Run.Event (Envelope (..), Event (..), Source (..), spansOf)
import Run.Event qualified as Event
import Run.Job qualified as Job
import Run.State (RunState (..), askedAt, goalOf)
import Run.State qualified as State
import Run.Strictness (spawning)
import Run.Table (Steps, familyOf)
import Shared.Console (Failure (..))
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git qualified as Git
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.Id (
    AgentId (..),
    Key (..),
    RunId,
    SessionId (..),
    SpanId (..),
 )
import Shared.Stored.StepArtifact (Sha)
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Shared.Stored.Trigger (StartSource (..))

{- | Why the run refuses this session's spawn of this role, by this call:
none once the run is over. The spawn and route hooks both ask, in either
order, so the call's own span, which the spawn hook logs, is left out.
-}
spawnRefusalIn ::
    Maybe SessionId ->
    Loaded ->
    Maybe AgentRole ->
    Maybe ToolCallId ->
    Maybe SpawnRefusal
spawnRefusalIn session run spawned toolCall
    | State.over run.state = Nothing
    | otherwise =
        Relay.spawnRefusal
            (Relay.spawnMode (drainPace run.state.start.flow) (Relay.modeOf session logged))
            (Relay.owing session (filter (not . ownSpan) logged))
            (Relay.childLeadsAtWork run.state)
            spawned
  where
    logged = keptLines run
    ownSpan envelope =
        Just envelope.source == (spanStartedSource run.state.run <$> toolCall)

{- | Where a spawned agent works ('Work.workDir'), read before its span is
logged: its slice's worktree in the run replayed, else the @Worktree:@ its
prompt names, else the run's own, the directory 'atRun' runs a hook in.
-}
spawnCheckout :: (Shell es) => Steps -> RunId -> Spawn -> Eff es Checkout
spawnCheckout steps run spawn = do
    replayedState <- replayedRun run
    let sliceTree = case replayedState of
            Right state ->
                Slice.sliceWorked state.slices (familyOf steps spawn.role) spawn.brief
                    >>= Slice.worktreeOf state.slices
            Left _ -> Nothing
    checkoutAt (Work.workDir sliceTree spawn.brief ".")

{- | The commit the span's checkout is at now, read before its end is
logged: none for a span in no repository, or whose worktree is gone.
-}
spanHead :: (Shell es) => SpanLink -> Eff es (Maybe Sha)
spanHead link =
    Log.readUntil link.run Nothing >>= \case
        Left _ -> pure Nothing
        Right logged -> case (.checkout) <$> lookup link.spanId (Event.spansOf logged.events) of
            Just (InRepo worktree _) -> gitAt (absPathText worktree) Git.headSha
            Just NoRepo -> pure Nothing
            Nothing -> pure Nothing

{- | The worktree a directory is in, with the parent of the run the store
places there ('runAt'); none for a directory in no worktree.
-}
targetAt :: (Shell es) => FilePath -> Eff es (Maybe Target)
targetAt dir =
    toplevelAt dir
        >>= traverse (\top -> Target top <$> (maybe (pure Nothing) parentOf =<< runAt top))
  where
    parentOf run = (>>= parentRun . (.principal)) <$> startedAs run

{- | The caller bound to the run its own init printed, its session, model and
goal logged there: the goal it typed, else the brief it was spawned with. What
fails is told.
-}
selfBound :: (Shell es) => Steps -> Call -> Maybe Slot -> RunId -> Eff es Text
selfBound steps call slot run = do
    traverse_ (bindSelf run) slot
    typed <- slotRead goalFile parseVerbatim slot
    briefed <- maybe (spawnBrief slot) (pure . Right . Just) typed
    model <- slotRead modelFile modelIn slot
    let (told, goal) = either (\failure -> (failureText "bind" failure, Nothing)) ("",) briefed
    sessionBound steps call model goal run >>= \case
        Right () -> told <$ traverse_ (FileSystem.removeFile . goalFile) slot
        Left failure -> pure (told <> failureText "bind" failure)

{- | The subagent linked in its slot. One the run's log binds already is
never moved: its start bound it by its prompt, and a spawn of the same
prompt may have started that span, so its slot keeps its newest bind. An
unbound one is bound, under the lock, to the span this call started, its
'SpanBound' logged once ('boundLine'), unless another agent's start took
that span by its prompt: then its own start binds it later. Nothing when
the call started none.
Its failure to read is told.
-}
linkSpan :: (Shell es) => RunId -> AgentId -> Slot -> ToolCallId -> Eff es Text
linkSpan run agent at toolCall =
    onLog linking run >>= \case
        Right (Just link) -> "" <$ writeLink link at
        Right Nothing -> pure ""
        Left failure -> pure (aboutRun run (failureText "bind" failure))
  where
    linking stamp loaded =
        case (boundTo loaded.logged, spanOfCall run toolCall loaded.logged) of
            (Just bound, _) -> ([], Right (Just (SpanLink run bound)))
            (Nothing, Just started)
                | started `Set.member` boundToOthers (AgentKey agent) loaded.logged ->
                    ([], Right Nothing)
                | otherwise ->
                    let link = SpanLink run started
                     in (Just link <$) <$> boundLine agent link stamp loaded
            (Nothing, Nothing) -> ([], Right Nothing)
    boundTo logged =
        listToMaybe . reverse $
            [ spanId
            | e <- toList logged
            , OfEngine (SpanBound spanId bound) <- [e.event]
            , bound == agent
            ]

{- | The brief a spawned lead was spawned with, when its slot links it to its
span ('linkSpan'): its run's goal, as no typed goal reaches a subagent. None
for an unlinked agent: a foreground spawn links its agent only once it ended.
-}
spawnBrief ::
    (Shell es) => Maybe Slot -> Eff es (Either Failure (Maybe Verbatim))
spawnBrief slot =
    slotSpan slot >>= \case
        Nothing -> pure (Right Nothing)
        Just link ->
            onLog (\_ loaded -> ([], Right (briefOf link.spanId loaded.logged))) link.run
  where
    briefOf spanId logged =
        listToMaybe
            [ given
            | (started, spawn) <- spansOf logged
            , started == spanId
            , Just given <- [parseVerbatim spawn.brief]
            ]

{- | The caller's session started on the run its @state init@ bound it to,
logged once, by the session's own facts and the model its start asked for
('stashModel', 'initSession'). A new session lost
every agent the run had at work, as a fresh start does ('restartOf'): a resume
from a session whose start hook read another worktree's run still sends them
again. The goal the caller typed with its lead skill ('stashGoal'), else the
brief it was spawned with ('spawnBrief'), is the run's instructed goal, as
@init --goal@ logs it, unless the run has one: a goal given to init, or a
resumed run's own, wins.
-}
sessionBound ::
    (Shell es) =>
    Steps ->
    Call ->
    Maybe Model ->
    Maybe Verbatim ->
    RunId ->
    Eff es (Either Failure ())
sessionBound steps call model typed run = Monad.void <$> onLog start run
  where
    start stamp loaded =
        let events = started loaded <> goal loaded
         in record
                (Stamp stamp.ts stamp.head call.session)
                loaded
                (Cli <$ events)
                (Right (Plan events (\_ _ -> mempty)))
    started loaded = case initSession call model loaded.logged of
        Just session ->
            OfEngine (SessionStarted session)
                : maybeToList (restartOf steps Startup loaded.state)
        Nothing -> []
    goal loaded = case (typed, goalOf loaded.state) of
        (Just text, Nothing) -> [OfNote (Instructed (Instruction GoalInstruction text Nothing) Nothing)]
        (Just _, Just _) -> []
        (Nothing, _) -> []

-- | The caller's run: its binding's, else the run of the worktree a lead runs in, as the lead may be unbound.
boundOrHere :: (Shell es) => Call -> Maybe RunId -> Eff es (Maybe RunId)
boundOrHere call bound = maybe (pure Nothing) lookedUp (resolve (keyOf call.agent) bound call.cwd)

-- | The run a hook's lookup finds: the bound one, or the one the store places at the directory's worktree ('runAt').
lookedUp :: (Shell es) => Lookup -> Eff es (Maybe RunId)
lookedUp = \case
    BoundRun run -> pure (Just run)
    RunAt dir -> maybe (pure Nothing) runAt =<< toplevelAt dir

{- | The live run the store places at the worktree a directory is in
('liveAt'); none outside a worktree.
-}
liveHere :: (Shell es) => FilePath -> Eff es (Maybe RunId)
liveHere dir = maybe (pure Nothing) liveAt =<< toplevelAt dir

{- | A spawned worker's start at its run ('workerBegin'), if one reads. One
linked already reads its span's run and is never moved; an unlinked one
binds ('bindStarting').
-}
workerStarted ::
    (Shell es) =>
    Steps ->
    Call ->
    AgentRole ->
    Eff es (Maybe (OpenGraph, RunState, AbsPath, WorkerBegin))
workerStarted steps call role = do
    slot <- slotFor call.session (keyOf call.agent)
    slotSpan slot >>= \case
        Just link ->
            either (const Nothing) Just
                <$> linkedStart
                    (keyOf call.agent)
                    slot
                    link
                    (\run -> workerAt steps role run (Linked link.spanId))
        Nothing -> bindStarting steps call.agent role slot

-- | A spawned lead's start: linked to its span in its spawner's run, it may continue it ('linkedStart').
leadStarted :: (Shell es) => Call -> Eff es ()
leadStarted call = do
    slot <- slotFor call.session (keyOf call.agent)
    slotSpan slot
        >>= traverse_ (\link -> linkedStart (keyOf call.agent) slot link (const ()))

{- | A linked agent's start, under the lock of its span's run: what the run
as it found it says to it, and, when its span ended, as a message resumed
the agent, the continuation of that span it logs ('continuedLines'), at
the commit the span's worktree is at now ('spanHead', read before the lock).
Its link then moves to the continuation, so its hand-back and stop end that.
-}
linkedStart ::
    (Shell es) =>
    Key -> Maybe Slot -> SpanLink -> (Loaded -> a) -> Eff es (Either Failure a)
linkedStart key slot link told = case (key, slot) of
    (AgentKey agent, Just at) -> runExceptT $ do
        head' <- lift (spanHead link)
        (moved, said) <-
            ExceptT $
                onLog
                    (\stamp run -> fmap (,told run) <$> continuedLines agent head' link stamp run)
                    link.run
        said <$ lift (traverse_ (`writeLink` at) moved)
    -- No agent id or no slot: nothing to continue or link.
    (AgentKey _, Nothing) -> unmoved
    (Main, _) -> unmoved
  where
    unmoved = onLog (\_ run -> ([], Right (told run))) link.run

{- | The continuation of the span an agent's link names, once that span
ended and no hand-back of the agent may still replace its end: its start,
which keeps the span's role, parent and worktree at the step the run is at,
its checkout at the head read now, so the continuation's own commits count
from there, and its 'SpanBound', in one append. A start hook fired twice finds its
continuation logged by its source and binds that again. None for an open
span, a parked one or one the log lacks.
-}
continuedLines ::
    AgentId ->
    Maybe Sha ->
    SpanLink ->
    Stamp ->
    Loaded ->
    ([Envelope], Either Failure (Maybe SpanLink))
continuedLines agent head' link stamp run =
    case (State.spanNode run.state link.spanId, lookup link.spanId (spansOf run.logged)) of
        (Nothing, Just start) ->
            let continuation =
                    maybe
                        (SpanId (nextSeq run))
                        (SpanId . (.seq))
                        (find ((== source) . (.source)) run.logged)
                moved = SpanLink run.state.run continuation
             in Bifunctor.second
                    (Just moved <$)
                    ( record
                        stamp
                        run
                        [source, Hook.spanBoundSource moved agent]
                        ( Right
                            ( Plan
                                [ OfEngine
                                    ( SpanStarted
                                        start
                                            { step = Just (askedAt run.state)
                                            , checkout = atHead start.checkout
                                            , origin = Continues link.spanId
                                            }
                                    )
                                , OfEngine (SpanBound continuation agent)
                                ]
                                (\_ _ -> mempty)
                            )
                        )
                    )
        (Just _, _) -> ([], Right Nothing)
        (Nothing, Nothing) -> ([], Right Nothing)
  where
    source = spanContinuedSource run.state.run agent link.spanId
    -- A worktree gone since keeps the commit the span started at.
    atHead = \case
        InRepo worktree spawned -> InRepo worktree (fromMaybe spawned head')
        NoRepo -> NoRepo

{- | An unlinked worker's first hook since its start bound none, as its
transcript held no prompt yet: it binds by its prompt now ('bindStarting'),
before its want is delivered, so its own hand-back ends its own span. An
agent with no prompt, a linked one or one of no flow's worker role binds
nothing here.
-}
lateBind :: (Shell es) => Steps -> Call -> Eff es ()
lateBind steps call = case call.agent of
    Just Hook.Agent {agentId = Just agent, role = Just role, prompt = Just _} ->
        case Hook.spawnedBegin steps role of
            Just (Hook.SpawnedWorker _) -> do
                slot <- slotFor call.session (AgentKey agent)
                slotSpan slot >>= \case
                    Nothing -> Monad.void (bindStarting steps call.agent role slot)
                    Just _ -> pure ()
            Just Hook.SpawnedLead -> pure ()
            Just (Hook.TypedSkill _ _) -> pure ()
            Just (Hook.CalledSkill _) -> pure ()
            Nothing -> pure ()
    Just _ -> pure ()
    Nothing -> pure ()

{- | An unlinked worker's start: under the worktree's run's lock it takes a
job ('Job.starting'), its spawn's span by its prompt, and logs its
'SpanBound' in that same append, so two agents starting at once never take
one span. The spans others hold are the log's binds. Then its slot is linked
to that span and bound to the run, as its spawner's bind would
('BindSpawned'), which never moves it.
-}
bindStarting ::
    (Shell es) =>
    Steps ->
    Maybe Hook.Agent ->
    AgentRole ->
    Maybe Slot ->
    Eff es (Maybe (OpenGraph, RunState, AbsPath, WorkerBegin))
bindStarting steps agent role slot =
    onRun taking >>= \case
        Ran (Right (found, linked)) -> do
            traverse_
                ( \(link, at) -> do
                    writeLink link at
                    writeBinding (bindingFile at) link.run
                )
                linked
            pure (Just found)
        Ran (Left _) -> pure Nothing
        NoRun -> pure Nothing
  where
    taking stamp run =
        let found@(_, _, _, begin) = workerAt steps role run (Unlinked (othersBound run) (promptedIn run))
            unbound = ([], Right (found, Nothing))
         in case begin of
                Takes job -> case (keyOf agent, slot) of
                    (AgentKey bound, Just at) ->
                        let link = SpanLink run.state.run job.spanId
                         in ((found, Just (link, at)) <$) <$> boundLine bound link stamp run
                    (AgentKey _, Nothing) -> unbound
                    -- A start with no agent id is no subagent's: nothing to link.
                    (Main, _) -> unbound
                LeadsFork -> unbound
                Keeps _ -> unbound
                Continuing _ -> unbound
                Unresolved -> unbound
    othersBound run = boundToOthers (keyOf agent) run.logged
    promptedIn run = case (.prompt) =<< agent of
        Just given ->
            Job.Briefed
                ( Set.fromList
                    [spanId | (spanId, start) <- spansOf run.logged, start.brief == given]
                )
        Nothing -> Job.Unprompted

-- | A worker's start at a run, holding its span or not.
workerAt ::
    Steps ->
    AgentRole ->
    Loaded ->
    Holding ->
    (OpenGraph, RunState, AbsPath, WorkerBegin)
workerAt steps role run holding =
    ( run.g
    , run.state
    , worktreeOf run.state.start (keptLines run)
    , workerBegin steps run.g run.state role holding
    )

-- | The agent's 'SpanBound' to the span, once per span and agent by its source.
boundLine ::
    AgentId -> SpanLink -> Stamp -> Loaded -> ([Envelope], Either Failure Output)
boundLine agent link stamp run =
    record
        stamp
        run
        [Hook.spanBoundSource link agent]
        (Right (Plan [OfEngine (SpanBound link.spanId agent)] (\_ _ -> mempty)))

-- | A lead's spawn, if its hook read one, and what is read for it before its run is locked.
data SpawnReads = SpawnReads
    { parent :: Maybe SpanLink
    , started :: Maybe (Spawn, Checkout)
    , advice :: AdviceReads
    }

-- | A role the lead spawns: its span and what its start moves logged, or its refusal told.
spawnAnswer ::
    (Shell es) =>
    Steps -> Call -> RunId -> HookSpawn -> Maybe Spawn -> Eff es Answer
spawnAnswer steps call found hooked spawned = do
    parent <- callerSpan call
    advice <- readForAdvice
    started <-
        traverse (\spawn -> (spawn,) <$> spawnCheckout steps found spawn) spawned
    onHookRun found call.session advice.facts.pr $
        spawnSettled steps call.harness hooked (SpawnReads parent started advice)

-- | The lines a lead's spawn logs, and what its hook answers.
spawnSettled ::
    Steps ->
    Event.Harness ->
    HookSpawn ->
    SpawnReads ->
    LockedRun ->
    ([Envelope], Answer)
spawnSettled steps harness hooked reads' locked@(LockedRun stamp run) =
    case spawnRefusalIn stamp.session run hooked.role toolCall
        <|> notReady steps reads'.advice.facts hooked.origin spawned locked of
        {- The route hook denies a relay's refusal, the spawn hook the ready list's
        ('spawnUnadmitted'): the refusal is logged in place of a span, as no agent runs. -}
        Just why -> Says <$> spawnRefused hooked.role toolCall why locked
        {- No agent runs a call an earlier hook denied, and no event tells of it
        again: a span or step logged for it would stay open for good. -}
        Nothing -> case hooked.earlier of
            EarlierAllowed -> spawnLogged steps harness hooked reads' locked
            EarlierDenied -> ([], Says "")
  where
    spawned = fst <$> reads'.started
    toolCall = (.toolCall) <$> spawned

{- | Why the ready list before this spawn does not admit it, read under the
lock its span is logged under, so two starts of one slot never both pass. A
hook fired again for a spawn it admitted finds that spawn's own span: admitted.
-}
notReady ::
    Steps -> Facts -> Hook.Origin -> Maybe Spawn -> LockedRun -> Maybe SpawnRefusal
notReady steps facts origin spawned (LockedRun stamp run)
    | any admittedBefore spawned = Nothing
    | otherwise =
        Ready.admit
            (spawning run.state.start)
            (Ready.listed settled.g (keptLines settled) settled.state advice)
            origin
            (asked <$> spawned)
  where
    admittedBefore spawn =
        isJust (spanOfCall run.state.run spawn.toolCall run.logged)
    asked spawn = Ready.askedOf (familyOf steps spawn.role) spawn.role spawn.brief
    (_, settled, _, advice) = settledAdvice steps facts stamp run

-- | A refused spawn, logged in place of its span.
spawnRefused ::
    Maybe AgentRole ->
    Maybe ToolCallId ->
    SpawnRefusal ->
    LockedRun ->
    ([Envelope], Text)
spawnRefused role toolCall why (LockedRun stamp run) =
    case commit stamp run [(source, SelfResumed refused')] of
        Left refusal -> ([], refusedText "spawn" run refusal)
        Right (written, _) -> (map (.envelope) written, recordedLines written)
  where
    refused' = SpawnRefused role why
    source = selfResumeSource run.state.run toolCall refused'

{- | An admitted spawn: its span, the child its worker opens and the slice it
is sent to, logged in one write.
-}
spawnLogged ::
    Steps ->
    Event.Harness ->
    HookSpawn ->
    SpawnReads ->
    LockedRun ->
    ([Envelope], Answer)
spawnLogged steps harness hooked reads' (LockedRun stamp run) =
    case verifierUnbriefed steps =<< spawned of
        {- Denied, so the lead spawns it again on its brief: a verifier
        run on the lead's own prompt lacks the sources it checks against. -}
        Just refusal -> let denied = refusedHere refusal in ([], Denies denied denied)
        Nothing ->
            Says <$> case ( reviewerSpent run.state =<< slot
                          , reviewerUnplanned run.state.reviewers =<< slot
                          , commit
                                stamp
                                run
                                (opening <> span' <> foldMap (sliceSent steps run.state) spawned)
                          ) of
                (Just refusal, _, _) -> ([], refusedHere refusal)
                {- A refused opening (a budget used up), slice's worker or
                reviewer's slot still records its span: the agent runs either way. -}
                (Nothing, Just refusal, _) -> spanAlone refusal
                (Nothing, Nothing, Left refusal) -> spanAlone refusal
                (Nothing, Nothing, Right (written, after)) ->
                    let (new, warning) = besideAdvice steps reads'.advice hooked.role (LockedRun stamp after)
                     in ( map (.envelope) written <> new
                        , spawnTold after written <> warning
                        )
  where
    refusedHere = refusedText "spawn" run
    spawned = fst <$> reads'.started
    slot = reviewerSlot steps =<< spawned
    -- At a fork, or a choice with one pick into it, the spawn of its worker opens a child; elsewhere it records nothing.
    opening = (Cli,) <$> foldMap (spawnedAt steps run.g run.state.at) hooked.role
    span' = spanStarted steps harness run.state reads'.parent <$> toList reads'.started
    spanAlone refusal =
        ( either (const []) (map (.envelope) . fst) (commit stamp run span')
        , refusedHere refusal
        )
    {- A spawn tells what it recorded, and a recorded child its
    budget, never the advice: the lead read it at state next, and
    parallel spawns would each repeat it. Its events are still written. -}
    spawnTold after written = case take (length opening) written of
        [] -> recordedLines written
        opened@(_ : _) ->
            (childrenTold after.g (const (printed . recordedLines)) after.state opened).text

-- | What the advice after a spawn records, and the warning when the role spawned is not the one advised.
besideAdvice ::
    Steps -> AdviceReads -> Maybe AgentRole -> LockedRun -> ([Envelope], Text)
besideAdvice steps reads' spawned (LockedRun stamp after) =
    ( new
    , foldMap
        (<> "\n")
        [ warning
        | Advice.Spawn advised _ <- [advice.action]
        , Just role <- [spawned]
        , Just warning <- [offAdvice steps after.state.at advised role]
        ]
    )
  where
    (new, advice, _) = hookAdvice steps reads' stamp after

{- | A worker briefed for a slice its job takes is the slice's worker
sent, at the version its brief names, as @state slice spawned@ records
it: a spawn the lead recorded too holds already ('Slice.holds'), so it
logs once.
-}
sliceSent :: Steps -> RunState -> Spawn -> [(Source, Event)]
sliceSent steps state spawn =
    [ (sliceSentSource state.run spawn.toolCall, OfWorkgraph (SliceMoved slice sent))
    | Just slice <-
        [Slice.sliceWorked state.slices (familyOf steps spawn.role) spawn.brief]
    , let sent =
            WorkerSent
                ( fromMaybe
                    (Slice.liveVersion state.slices slice)
                    (Slice.briefVersion spawn.brief)
                )
    , not (Slice.holds (State.fuelOf state) slice sent state.slices)
    ]

-- | A subagent's own spawn: only its span is logged.
subagentSpan :: (Shell es) => Steps -> Call -> RunId -> Spawn -> Eff es Answer
subagentSpan steps call found spawn = do
    parent <- callerSpan call
    checkout <- spawnCheckout steps found spawn
    -- A subagent's spawn is no step of the flow, so GitHub is not asked.
    onHookRun found call.session Nothing $ \(LockedRun stamp run) ->
        Says <$> case commit
            stamp
            run
            [spanStarted steps call.harness run.state parent (spawn, checkout)] of
            Left refusal -> ([], refusedText "spawn" run refusal)
            Right (written, _) -> (map (.envelope) written, "")

-- | What a hook's advice needs, read before the lock, as @state next@ does: GitHub may take its whole timeout.
data AdviceReads = AdviceReads
    { facts :: Facts
    , told :: [Text]
    , tools :: Tools
    }

readForAdvice :: (Shell es) => Eff es AdviceReads
readForAdvice = uncurry AdviceReads <$> readFacts <*> harnessTools

-- | The advice a hook reads: a hook names no top directory.
hookAdvice ::
    Steps -> AdviceReads -> Stamp -> Loaded -> ([Envelope], Advice, Output)
hookAdvice steps reads' = adviceOf steps id reads'.facts reads'.told Nothing reads'.tools

{- | What the run found says to a hook, its log locked. A run that is over, bound
to another branch or whose PR is merged or closed is silent; the hook's session
stamps its lines, and its text names the run.
-}
onHookRun ::
    (Shell es) =>
    RunId ->
    Maybe SessionId ->
    Maybe PullRequest ->
    (LockedRun -> ([Envelope], Answer)) ->
    Eff es Answer
onHookRun found session pr act = do
    branch <- Git.headBranch
    result <- flip onLog found $ \stamp run ->
        if silent branch ((.readiness) <$> pr) run.logged run.state
            then ([], Right (Says ""))
            else
                Right . mapSaid (aboutRun run.state.run)
                    <$> act (LockedRun (Stamp stamp.ts stamp.head session) run)
    pure (either (Says . aboutKnown (Just found) . failureText "hook") id result)
