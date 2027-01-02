-- | What a hook answers: the gate's denials, a stop, a hand-back, a resumed session, a grown context.
module App.Shell.HookAnswer (
    begunText,
    denialLogged,
    boundGate,
    unboundGate,
    spawnUnadmitted,
    wantAnswer,
    bindAnswer,
    agentsEnded,
    observedInSession,
) where

import App.Command (failureText)
import App.Effects.Log (Log)
import App.Effects.Log qualified as Log
import App.Next (Advice (..), Facts (..), handsBackOn, nothingRead)
import App.Render qualified as Render
import App.Resume qualified as Resume
import App.Route (Lead (..), StateCall (..), leadOf, route, stateCalls)
import App.Route qualified as Route
import App.Shell.Commit (
    Loaded (..),
    LockedRun (..),
    Output (..),
    Plan (..),
    Stamp (..),
    Written (..),
    commit,
    keptEvents,
    keptLines,
    loggedAs,
    printed,
    record,
    recordedLines,
    refusedText,
 )
import App.Shell.Handback (handbackAnswer)
import App.Shell.Here (contextLimits, relayLauncher)
import App.Shell.HookStart (
    AdviceReads (..),
    boundOrHere,
    hookAdvice,
    leadStarted,
    linkSpan,
    liveHere,
    onHookRun,
    readForAdvice,
    selfBound,
    spanHead,
    spawnAnswer,
    spawnRefusalIn,
    subagentSpan,
    targetAt,
    workerStarted,
 )
import App.Shell.OnRun (Ran (..), leaving, onLog, onRunLog, runWorktreesRemoved)
import App.Shell.Program (Shell)
import App.Shell.Replay (standingRun, startedAs, unreadText, worktreeOf)
import App.Shell.Settled (relayEnding, settledAdvice)
import App.Show (beginText, showRun)
import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (rights)
import Data.Foldable (toList, traverse_)
import Data.Functor ((<&>))
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Effectful (Eff, (:>))
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (Parent (..), Principal (..))
import Engine.Run.Stored.Span (Model, SpanEnding (NoHandback))
import Engine.Run.Stored.Span qualified as Event (Response (..), unreported)
import Facts.Usage.Api (parseUsageRow)
import Facts.Usage.Api qualified as Usage
import Numeric.Natural (Natural)
import Processes.Handbacks.Api (endingOf)
import Processes.Handover.Api (SelfResume (..), drainPace)
import Processes.Handover.Api qualified as Handover
import Processes.Handover.Api qualified as Relay
import Processes.Hooks.Api (
    Answer (..),
    Bind (..),
    Bound (..),
    Call (..),
    Called (..),
    Caller (..),
    Delivery (..),
    Denial (..),
    End (..),
    Gate (..),
    GrownContext (..),
    HookHandback (..),
    HookName (..),
    HookSpawn (..),
    LeadSkill (..),
    Requests (..),
    Slot,
    SpanLink (..),
    Spawn (..),
    ToolCallId,
    Want (..),
    aboutKnown,
    aboutRun,
    answerText,
    bindingFile,
    callOf,
    delivery,
    denialRun,
    goalFile,
    handbackAsked,
    hookName,
    isLead,
    keyOf,
    leadFile,
    leadSkillName,
    mapSaid,
    modelFile,
    observedSource,
    parseHookEvent,
    renderModel,
    restartOf,
    selfResumeSource,
    sessionOf,
    sliceHalted,
    spanEnd,
    stashFile,
    stopFile,
    stopTold,
    wantRun,
 )
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Api qualified as Observation
import Processes.Hooks.Workflows.Slot (
    callerBinding,
    ledRun,
    readBinding,
    sessionAgents,
    sessionRuns,
    skillBegun,
    slotBinding,
    slotFor,
    slotSpan,
    writeBinding,
    writeWhole,
 )
import Processes.Hooks.Workflows.Telling (answering, telling)
import Run.Claim (latestClaim)
import Run.Event (Envelope (..), Event (..), Source (..))
import Run.Fold qualified as Fold
import Run.Place qualified as Place
import Run.State (RunState (..))
import Run.Strictness (strictness)
import Run.Table (Steps)
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Stored.Id (AgentId (..), Key (..), RunId, SessionId (..))
import Shared.Stored.StepArtifact (runFlowName)
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Words (tshow)

{- | Why the caller's calls are denied, its bound run taken over by another
session ('Route.takenOver'). A caller with no session, or a log that does
not read, is not told so: the route goes on as before.
-}
takenOverOf ::
    (Log :> es) => Call -> RunId -> [StateCall] -> Eff es (Maybe Text)
takenOverOf call run calls = case call.session of
    Nothing -> pure Nothing
    Just session ->
        Log.readUntil run Nothing <&> \case
            Right logged ->
                Route.takenOver run session (latestClaim logged.events) calls
            Left _ -> Nothing

-- | What a beginning agent is told: how its work begins, after the marks it leaves.
begunText :: (Shell es) => Steps -> Call -> Hook.Begin -> Eff es Text
begunText steps call begin = case begin of
    Hook.TypedSkill skill typed ->
        (unlinked <>) <$> ((<>) <$> markLead call skill <*> stashGoal call typed)
    Hook.CalledSkill skill -> (unlinked <>) <$> markLead call skill
    Hook.SpawnedLead -> unlinked <$ leadStarted call
    Hook.SpawnedWorker role ->
        (\run -> beginText steps run begin) <$> workerStarted steps call role
  where
    unlinked = beginText steps Nothing begin

{- | Why the gate denies a call of a caller bound to this run: a root's init of
the run's child, its run taken over, a @state@ call that strays to another
run, or a spawn the run holds.
-}
boundGate :: (Shell es) => Steps -> Call -> Gate -> RunId -> Eff es (Maybe Text)
boundGate steps call gate run = case gate of
    RunsShell command
        | Root _ <- call.caller
        , Just why <- Route.ownChildInit steps run command ->
            pure (Just why)
        | otherwise -> case stateCalls steps call.cwd command of
            [] -> pure Nothing
            -- A removed worktree's run is done: no call strays from it.
            calls -> maybe (pure Nothing) (callsHeld call run calls) =<< standingRun run
    Edits _ -> pure Nothing
    Writes _ -> pure Nothing
    Spawns spawned toolCall -> spawnHeld call.session run spawned toolCall

-- | Why these @state@ calls are denied, their caller's run standing at this worktree.
callsHeld ::
    (Shell es) => Call -> RunId -> [StateCall] -> FilePath -> Eff es (Maybe Text)
callsHeld call run calls at =
    takenOverOf call run calls >>= \case
        Just why -> pure (Just why)
        Nothing ->
            route run at <$> traverse (\c -> (c,) <$> targetAt c.dir) calls

{- | Why the gate denies a call of a caller bound to no run ('Route.gate'):
none for an agent that leads nothing.
-}
unboundGate :: (Shell es) => Call -> Maybe Slot -> Gate -> Eff es (Maybe Text)
unboundGate call slot gate = do
    began <- skillBegun slot
    let lead = leadOf call.caller began
    resumable <- case lead of
        SkillLead _ -> liveHere call.cwd
        RoleLead -> pure Nothing
        RootLead _ -> pure Nothing
        NotLead -> pure Nothing
    pure (Route.gate lead resumable gate)

{- | Why the run holds its lead's spawn of this role ("Processes.Handover.Logic.Relay"),
naming the run: none for a run whose log does not read.
-}
spawnHeld ::
    (Shell es) =>
    Maybe SessionId ->
    RunId ->
    Maybe AgentRole ->
    Maybe ToolCallId ->
    Eff es (Maybe Text)
spawnHeld session run spawned toolCall = do
    launcher <- relayLauncher
    onLog (\_ loaded -> ([], Right (heldText launcher loaded))) run
        <&> either (const Nothing) (fmap (aboutRun run))
  where
    heldText launcher loaded =
        Relay.spawnHeldText
            (strictness loaded.state.start)
            (Relay.modeOf session (keptLines loaded))
            ( relayEnding
                launcher
                loaded.state
                (worktreeOf loaded.state.start loaded.logged)
                (keptEvents loaded)
            )
            <$> spawnRefusalIn session loaded spawned toolCall

{- | Why the spawn hook denies this call of the lead's: the ready list's
refusal its own write logged for it ('runAnswer'), naming the run. A relay's
refusal is the route hook's to tell ('spawnHeld'); a log that does not read
denies nothing.
-}
spawnUnadmitted :: (Log :> es) => RunId -> ToolCallId -> Eff es (Maybe Text)
spawnUnadmitted run toolCall =
    Log.readUntil run Nothing <&> \case
        Right logged ->
            aboutRun run
                <$> listToMaybe
                    [ told
                    | envelope <- toList logged.events
                    , SelfResumed step@(SpawnRefused _ why) <- [envelope.event]
                    , envelope.source == selfResumeSource run (Just toolCall) step
                    , Just told <- [Relay.unadmittedText why]
                    ]
        Left _ -> Nothing

{- | A blocked call, logged once in the run 'denialRun' gives, in any state: a
run that stopped too. The dispatcher waits less than two store operations may
take, so this makes one.
-}
denialLogged :: (Shell es) => Steps -> Call -> Denial -> Eff es ()
denialLogged steps call denial = do
    bound <- boundOfSession call
    traverse_ (onLog logged) (denialRun (isLead steps call.agent) bound denial)
  where
    logged stamp loaded =
        loggedAs
            (observedSource loaded.state.run denial.toolCall seen)
            (Stamp stamp.ts stamp.head call.session)
            loaded
            (Observed seen)
    seen = Observation.CallDenied denial

-- | The caller's own binding, else its session's lead's.
boundOfSession ::
    (Environment :> es, RoFileSystem :> es) => Call -> Eff es Bound
boundOfSession call =
    callerBinding call >>= \case
        (_, Just own) -> pure (OwnRun own)
        (_, Nothing) ->
            maybe Nowhere SessionRun <$> (slotBinding =<< slotFor call.session Main)

-- | Marks the caller a lead of the skill it began; a disk error is told, the skill begins regardless.
markLead :: (Shell es) => Call -> LeadSkill -> Eff es Text
markLead call skill =
    inSlot BeginHook call $ \slot ->
        writeWhole (leadFile slot) (leadSkillName skill <> "\n")

{- | Keeps the goal typed with a lead skill in the caller's slot, for the
bind of its @state init@ to log ('App.Shell.HookStart.sessionBound'). A take-over, or no words,
removes an older one, so a stale goal never reaches a run. A disk error is
told.
-}
stashGoal :: (Shell es) => Call -> Maybe Hook.Typed -> Eff es Text
stashGoal call typed =
    inSlot BeginHook call $ \slot -> case typed of
        Just (Hook.Goal goal) -> writeWhole (goalFile slot) (verbatimText goal)
        Just Hook.Resume -> FileSystem.removeFile (goalFile slot)
        Nothing -> FileSystem.removeFile (goalFile slot)

{- | Keeps the model a session started with in the caller's slot, for the
bind of its @state init@ to log ('App.Shell.HookStart.sessionBound'): the session starts before
its run does. A start that names none removes an older one. A disk error is
told.
-}
stashModel :: (Shell es) => HookName -> Call -> Maybe Model -> Eff es Text
stashModel name call model =
    inSlot name call $ \slot -> case model of
        Just named -> writeWhole (modelFile slot) (renderModel named)
        Nothing -> FileSystem.removeFile (modelFile slot)

-- | Changes the caller's slot, if it has one: silent, but a disk error is told.
inSlot :: (Shell es) => HookName -> Call -> (Slot -> Eff es ()) -> Eff es Text
inSlot name call change =
    slotFor call.session (keyOf call.agent)
        >>= maybe (pure "") (telling name Nothing . ("" <$) . change)

-- | What a want says at the run its caller answers to ('wantRun'), or where it waits ('delivery').
wantAnswer ::
    (Shell es) =>
    Steps ->
    HookName ->
    BS.ByteString ->
    Call ->
    Want ->
    Maybe Slot ->
    Maybe RunId ->
    Eff es Answer
wantAnswer steps name input call want slot bound = do
    linked <- slotSpan slot
    led <- maybe (pure Nothing) ledRun slot
    let answerer = wantRun want led bound linked
    case delivery want (keyOf call.agent) slot answerer linked of
        Stash at -> do
            -- Stashed before the binding and span are read again, as the spawner's hook links
            -- them before it reads the stash: whichever runs second sees the other's file.
            writeWhole (stashFile at) (decodeUtf8Lenient input)
            boundNow <- readBinding (bindingFile at)
            relinked <- slotSpan (Just at)
            ledNow <- ledRun at
            let answererNow = wantRun want ledNow boundNow relinked
            case delivery want (keyOf call.agent) slot answererNow relinked of
                Stash _ -> pure (Says "")
                ToRun -> Says <$> replayStash steps name at
        ToRun -> wantAt steps name call want answerer linked

{- | A want where it goes: a subagent's hand-back off the flow to the span it
ends, every other to the caller's run.
-}
wantAt ::
    (Shell es) =>
    Steps ->
    HookName ->
    Call ->
    Want ->
    Maybe RunId ->
    Maybe SpanLink ->
    Eff es Answer
wantAt steps name call want bound linked = case want of
    SpanHandback message usage ->
        Says
            <$> maybe (pure "") (endLinked call.session (endingOf message) usage) linked
    Hook.HandedBack {} -> atRun steps name call want bound
    ResumeRun opened ->
        mapSaid . (<>)
            <$> stashModel name call opened.model
            <*> atRun steps name call want bound
    -- The route hook denies an unbound lead's spawn: no agent runs, so its run records none.
    SpawnRole role spawn _ _ -> case bound of
        Just _ -> atRun steps name call want bound
        Nothing -> do
            slot <- slotFor call.session (keyOf call.agent)
            unboundGate call slot (Spawns role ((.toolCall) <$> spawn)) >>= \case
                Just _ -> pure (Says "")
                Nothing -> atRun steps name call want bound
    StartsSpan _ -> atRun steps name call want bound
    ContextGrew {} -> atRun steps name call want bound

{- | Ends the span so, logged once ('Processes.Hooks.Logic.Source.spanEndedSource') and only while it is
open ('Fold.endSpan'): what was recorded, or why not.
-}
endLinked ::
    (Shell es) =>
    Maybe SessionId -> SpanEnding -> Event.Response -> SpanLink -> Eff es Text
endLinked = endLinkedWith (\_ _ -> [])

{- | 'endLinked', with what else its end records in the same write, given
the run as the span ends: nothing for a span that ended already.
-}
endLinkedWith ::
    (Shell es) =>
    (RunState -> SpanLink -> [(Source, Event)]) ->
    Maybe SessionId ->
    SpanEnding ->
    Event.Response ->
    SpanLink ->
    Eff es Text
endLinkedWith also session spanEnding usage link = do
    head' <- spanHead link
    either (aboutRun link.run . failureText "span") (.text)
        <$> onLog (end head') link.run
  where
    end head' stamp run =
        let more = case spanEnd run.state link.spanId spanEnding usage head' of
                Just ended -> ended : also run.state link
                Nothing -> []
         in record
                (Stamp stamp.ts stamp.head session)
                run
                (map fst more)
                ( Right
                    ( Plan
                        (map snd more)
                        (\_ written -> printed (aboutRun link.run (recordedLines written)))
                    )
                )

-- | A bind: the caller to the run its init printed, or a worker it spawned to the caller's run.
bindAnswer ::
    (Shell es) =>
    Steps -> HookName -> Call -> Bind -> Maybe Slot -> Maybe RunId -> Eff es Text
bindAnswer steps name call bind slot bound = case bind of
    BindSelf run -> telling name (Just run) (selfBound steps call slot run)
    BindSpawned child toolCall worker -> do
        spawner <- boundOrHere call bound
        -- A removed worktree's run is done: it takes no worker.
        placed <- maybe (pure Nothing) (\run -> (run <$) <$> standingRun run) spawner
        childSlot <- slotFor call.session (AgentKey child)
        case (placed, childSlot) of
            (Just run, Just at) -> telling name (Just run) $ do
                -- Linked, then bound, before a stashed hand-back or stop replays, so it ends the span.
                linked <- maybe (pure "") (linkSpan run child at) toolCall
                traverse_ (\_ -> writeBinding (bindingFile at) run) worker
                stashed <- replayStash steps name at
                pure (aboutRun run (foldMap (worksHere child) worker) <> linked <> stashed)
            (Nothing, _) -> pure ""
            (_, Nothing) -> pure ""
  where
    worksHere child role =
        "state: " <> roleText role <> " " <> child.agentIdText <> " works in this run\n"

{- | What an agent's stop ends: the stopped agent's span, unless its
hand-back ended it, and its child run ('agentEnded'), and the stopper's
children not running on. A stopper waits on its foreground children, so a
child of its run absent from the agents running ended unseen, as a lead's
stop of its child tells nothing at the child. Each is told only when its log
refuses or does not read.
-}
agentsEnded ::
    (Shell es) => Steps -> BS.ByteString -> Call -> End -> Eff es Text
agentsEnded steps input call = \case
    -- The lead stopped it: a slice's worker it was is stopped too.
    StopsAgent agent -> stopped sliceHalted (const True) agent
    Stops key running usage message waits requests -> do
        waited <-
            maybe
                (pure "")
                (observed . fmap Observation.WatchdogWaited)
                (NonEmpty.nonEmpty waits)
        own <- ownEnded key usage message
        stopper <- boundOrHere call . snd =<< callerBinding call
        unseen <- maybe (pure "") (unseenEnded key running) stopper
        -- Last: a store that refuses the counts has ended every span already.
        usageStored call.session key requests
        pure (waited <> own <> unseen)
    -- Ends as a stop with no closing message would; the harness sends no running list, so no other agent ends.
    Fails key kind detail ->
        (<>)
            <$> observed (pure (Observation.AgentErrored key kind detail))
            <*> ownEnded key Event.unreported Nothing
    EndsSession reason peak -> observed (pure (Observation.SessionEnded reason peak))
  where
    observed = observedInSession input call.session
    -- The session's other agents, no longer running: each one's span and child run in the stopper's run.
    unseenEnded key running run = do
        agents <- sessionAgents call.session
        Text.concat
            <$> traverse
                (stopped (\_ _ -> []) (== run))
                [agent | agent <- agents, agent `notElem` running, AgentKey agent /= key]
    stopped also under agent =
        (<>)
            <$> spanStopped also call.session under agent
            <*> agentEnded steps call.session under agent
    -- A subagent's own end: its span and child run. The lead's ends neither.
    ownEnded key usage message = case key of
        AgentKey agent ->
            (<>)
                <$> ownStop agent usage message
                <*> agentEnded steps call.session (const True) agent
        Main -> pure ""
    -- A foreground agent stops before its spawner's hook links its span: its stop waits for it.
    ownStop agent usage message =
        slotFor call.session (AgentKey agent) >>= \case
            Nothing -> pure ""
            Just at ->
                slotSpan (Just at) >>= \case
                    Just link -> endLinked call.session (NoHandback message) usage link
                    Nothing -> do
                        writeWhole (stopFile at) (decodeUtf8Lenient input)
                        slotSpan (Just at) >>= maybe (pure "") (const (replayStash steps StopHook at))

{- | The requests a stop reported, stored as this agent's of the session,
beside every run. One that makes no row, or every one of a stop of no known
session, is counted on stderr, so an adapter's bug never reads as no usage.
-}
usageStored ::
    (Console :> es, Log :> es) => Maybe SessionId -> Key -> Requests -> Eff es ()
usageStored session key requests = do
    let parsed known = rights . map (parseUsageRow . Usage.normalized known key) $ requests.reported
        rows = foldMap parsed session
        made = genericLength requests.reported + requests.unread :: Natural
        dropped = made - genericLength rows
    traverse_ Log.appendUsage (NonEmpty.nonEmpty rows)
    Monad.when (dropped > 0) $
        Console.err
            ( "state-hook stop: dropped "
                <> tshow dropped
                <> " of "
                <> tshow made
                <> " requests' token counts\n"
            )

{- | The observations the hook's input told, logged in every run the session
is bound to, by its lead or any of its agents, in any state: a run that
stopped too. Each is keyed on the input and its place in it, so a hook fired
twice logs nothing new. Each run whose log refuses or does not read is told.
-}
observedInSession ::
    (Shell es) =>
    BS.ByteString ->
    Maybe SessionId ->
    NonEmpty Observation.Observation ->
    Eff es Text
observedInSession input session seen =
    sessionRuns session >>= fmap Text.concat . traverse observedIn
  where
    observedIn run =
        either (aboutRun run . failureText "stop") (const "")
            <$> onLog
                ( \stamp loaded ->
                    record
                        (Stamp stamp.ts stamp.head session)
                        loaded
                        sources
                        (Right (Plan events (\_ _ -> mempty)))
                )
                run
    events = Observed <$> toList seen
    sources = Hook.observedInputSources (decodeUtf8Lenient input)

{- | The agent's span ended with no hand-back, when it is linked to one in a
run this takes and still open, with what else its end records
('endLinkedWith'). Seen from another agent's hook, its tokens are unknown.
-}
spanStopped ::
    (Shell es) =>
    (RunState -> SpanLink -> [(Source, Event)]) ->
    Maybe SessionId ->
    (RunId -> Bool) ->
    AgentId ->
    Eff es Text
spanStopped also session under agent =
    slotFor session (AgentKey agent)
        >>= slotSpan
        >>= maybe
            (pure "")
            (endLinkedWith also session (NoHandback Nothing) Event.unreported)
            . Monad.mfilter (under . (.run))

{- | An agent ended with no hand-back, logged once: 'AgentEnded' in the child
run it leads ('ledRun'), when a parent the test takes started it, then in
that parent the child's stop, when the child is untasked
('Fold.agentEndedIn'). An agent leading no child run, a plain worker or one
in a child run, records nothing: a return would fake its hand-back. Nor does
a child run whose @state next@ hands back now: one over, asking up or
awaiting made its hand-back, or makes it once resumed. The run's own
worktree goes when the run is over ('leaving'): its lead runs no more there.
-}
agentEnded ::
    (Shell es) =>
    Steps -> Maybe SessionId -> (RunId -> Bool) -> AgentId -> Eff es Text
agentEnded steps session under agent =
    slotFor session (AgentKey agent) >>= maybe (pure Nothing) ledRun >>= \case
        Nothing -> pure ""
        Just run ->
            onRunLog end run >>= \case
                NoRun -> pure ""
                Ran (Left failure) -> pure (failureText "stop" failure)
                Ran (Right (parent, gone)) -> do
                    told <-
                        maybe
                            (pure "")
                            (fmap (either (failureText "stop") (const "")) . onLog (stopping run))
                            parent
                    (told <>) <$> maybe (pure "") runWorktreesRemoved gone
  where
    sessioned stamp = Stamp stamp.ts stamp.head session
    noted = Right . (`Plan` (\_ _ -> mempty))
    end stamp run =
        let (new, result) = ended stamp run
         in (new, (,leaving Place.LeadEnded run new) <$> result)
    ended stamp run = case run.state.start.principal of
        ByRole parent _ _
            | under parent.run && not (handsBackNow steps stamp run) ->
                fmap
                    (Just parent.run <$)
                    ( record
                        (sessioned stamp)
                        run
                        [Hook.agentEndedSource run.state.run agent]
                        (noted [OfEngine (AgentEnded agent)])
                    )
        ByRole {} -> ([], Right Nothing)
        ByUser _ -> ([], Right Nothing)
        ByCaller _ -> ([], Right Nothing)
    stopping child stamp run =
        record
            (sessioned stamp)
            run
            [Hook.agentReturnedSource run.state.run agent]
            (noted (maybeToList (Fold.agentEndedIn run.state child agent)))

-- | Whether the run's @state next@ hands it back now, read with no GitHub facts: what it delivers ('App.Next.handsBack').
handsBackNow :: Steps -> Stamp -> Loaded -> Bool
handsBackNow steps stamp run = handsBackOn settled.state.start advice.action
  where
    (_, settled, _, advice) = settledAdvice steps nothingRead stamp run

{- | The hand-back, then the stop, stashed in a subagent's slot, recorded
where its binding and span are now, each then removed; nothing when none is.
Recorded twice when two hooks replay them at once, each is logged once
("Processes.Hooks.Logic.Source"'s 'loggedAlready' and 'spanEndedSource'), and a stop after its hand-back ends no
span.
-}
replayStash :: (Shell es) => Steps -> HookName -> Slot -> Eff es Text
replayStash steps name slot = do
    bound <- readBinding (bindingFile slot)
    linked <- slotSpan (Just slot)
    let told what file =
            aboutKnown
                (bound <|> ((.run) <$> linked))
                ( "state: the "
                    <> what
                    <> " stashed at "
                    <> Text.pack file
                    <> " is no "
                    <> what
                    <> "; removed\n"
                )
    led <- ledRun slot
    handedBack <- replayFile (stashFile slot) (told "hand-back") $ \event ->
        handbackAsked steps event <&> \want ->
            answerText
                <$> wantAt steps name (callOf event) want (wantRun want led bound linked) linked
    stoppedSo <- replayFile (stopFile slot) (told "stop") $ \event ->
        stopTold event <&> \(message, usage) ->
            maybe
                (pure "")
                (endLinked (callOf event).session (NoHandback message) usage)
                linked
    pure (handedBack <> stoppedSo)

-- | The hook event stashed in this file, recorded by this act, then removed; one the act takes not is told.
replayFile ::
    (Shell es) =>
    FilePath ->
    (FilePath -> Text) ->
    (Hook.HookEvent -> Maybe (Eff es Text)) ->
    Eff es Text
replayFile file told act =
    FileSystem.readText file >>= \case
        Nothing -> pure ""
        Just stash -> do
            said <- case act
                =<< either (const Nothing) Just (parseHookEvent (LBS.fromStrict (encodeUtf8 stash))) of
                Just recording -> recording
                Nothing -> pure (told file)
            FileSystem.removeFile file
            pure said

{- | What the caller's run says to a want, in the worktree the store places
it at; nothing when it has none, or its worktree was removed.
-}
atRun ::
    (Shell es) => Steps -> HookName -> Call -> Want -> Maybe RunId -> Eff es Answer
atRun steps name call want bound =
    boundOrHere call bound >>= \case
        Nothing -> pure (Says "")
        Just run ->
            standingRun run >>= \case
                Just top -> FileSystem.inDirectory top (hookAnswer steps name call want run)
                Nothing -> pure (Says "")

{- | What the worktree's run says to a hook's want, naming it, a disk or git
error too. A log holding a row this state cannot read, as a newer one wrote
it, the hook records nothing in: a spawn or hand-back hook names the
fallbacks (#475), as that record is lost, and the others stay silent (#360).
-}
hookAnswer ::
    (Shell es) => Steps -> HookName -> Call -> Want -> RunId -> Eff es Answer
hookAnswer steps name call want run =
    Log.firstEvent run >>= \case
        Nothing -> pure (Says "")
        Just (Left unread) -> pure (Says (unreadByHook name unread))
        Just (Right _) -> answering name (Just run) (runAnswer steps call run want)

-- | A log this state cannot read: the hook records nothing, so a spawn or hand-back is recorded by hand.
unreadByHook :: HookName -> Log.Unread -> Text
unreadByHook name unread = case name of
    SpawnHook -> byHand
    HandbackHook -> byHand
    ResumeHook -> ""
    BindHook -> ""
    RouteHook -> ""
    BeginHook -> ""
    StopHook -> ""
    SentHook -> ""
    ContextHook -> ""
    DeniedHook -> ""
    MessagesHook -> ""
  where
    byHand =
        "state hook "
            <> hookName name
            <> ": the run has an event this state cannot read, "
            <> unreadText unread
            <> ", so the hook records nothing\nfix: with the state that wrote the log, state record <step>.spawned, or pipe the hand-back into state handback <role>\n"

-- | What the run found says to a hook's want, recording what it must; empty when silent, a failure as its text.
runAnswer :: (Shell es) => Steps -> Call -> RunId -> Want -> Eff es Answer
runAnswer steps call found want = case want of
    -- A hook reads no registered file, so a flow its advice ends re-snapshots none (a known gap).
    ResumeRun opened -> resumeAnswer steps call found opened
    SpawnRole role spawn origin earlier ->
        spawnAnswer steps call found (HookSpawn role origin earlier) spawn
    StartsSpan spawn -> subagentSpan steps call found spawn
    Hook.HandedBack message agent role usage ->
        handbackAnswer steps call found (HookHandback message agent role usage)
    -- Recorded at its span alone ('wantAt'): no run's flow reads it.
    SpanHandback _ _ -> pure (Says "")
    {- Past its first line, the log is read only for a call that may tell of the context
    ('Resume.contextCalls'), or once the context reached a limit: the hook
    runs after every tool. What a call tells is logged with no limits set.
    The lead sees its context under a @state@ call, and at each crossing
    before its notice. That line comes first, before any failure to log what
    the call told.
    -}
    ContextGrew toolCall called tokens ->
        Says <$> contextTold steps call found (GrownContext toolCall called tokens)

-- | What a lead's grown context says: its own line, then what the run it leads says.
contextTold ::
    (Shell es) => Steps -> Call -> RunId -> GrownContext -> Eff es Text
contextTold steps call found grown =
    contextLimits >>= \case
        Left why -> (why <>) <$> logged Nothing
        Right Nothing -> logged Nothing
        Right (Just limits) -> do
            own <- case call.agent of
                -- A subagent, even one with no role, never takes its lead's flow row.
                Just agent -> pure (Relay.limitsFor limits agent.role)
                Nothing ->
                    maybe limits.main (Relay.flowLimits limits . runFlowName . (.flow))
                        <$> startedAs found
            let line = Relay.contextLine own grown.tokens
                shown = if calledState grown.called then line else ""
             in case Relay.reached own grown.tokens of
                    [] -> (shown <>) <$> logged Nothing
                    -- The run says something only at a crossing: its notice or refusal follows the line.
                    _ : _ ->
                        (\said -> (if Text.null said then shown else line) <> said)
                            <$> logged (Just own)
  where
    -- One write, so one failure to read the log is told once.
    logged reached = case (Resume.contextCalls steps grown.called, reached) of
        ([], Nothing) -> pure ""
        _ ->
            answerText
                <$> onHookRun
                    found
                    call.session
                    Nothing
                    (fmap Says . contextLogged steps grown reached)

calledState :: Called -> Bool
calledState = \case
    CalledShell command -> Route.callsState command
    CalledRead _ -> False
    CalledTool _ -> False

{- | What the lead's call told of its context, then the limits it crossed,
each logged once in its own run (a seq is per run), and what the
crossings tell it.
-}
contextLogged ::
    Steps ->
    GrownContext ->
    Maybe Relay.Limits ->
    LockedRun ->
    ([Envelope], Text)
contextLogged steps grown reached (LockedRun stamp run) =
    case written of
        Left refusal -> ([], refusedText "context" run refusal)
        Right (observed, selfResumed) ->
            ( map (.envelope) (observed <> selfResumed)
            , recordedLines selfResumed
                <> foldMap (Relay.crossingText (drainPace run.state.start.flow)) crossed
            )
  where
    kept = keptLines run
    seen =
        [ (observedSource run.state.run grown.toolCall o, Observed o)
        | o <-
            Resume.contextObserved
                steps
                stamp.session
                run.state
                kept
                grown.called
                grown.tokens
        ]
    crossed =
        foldMap (\own -> Relay.crossings own grown.tokens stamp.session kept) reached
    crossings =
        [ (selfResumeSource run.state.run grown.toolCall step, SelfResumed step)
        | step <- Relay.crossedStep grown.tokens <$> crossed
        ]
    written = do
        (observed, after) <- commit stamp run seen
        (\(selfResumed, _) -> (observed, selfResumed)) <$> commit stamp after crossings

-- | A session started on the run: logged, and told where the run is and what is next.
resumeAnswer ::
    (Shell es) => Steps -> Call -> RunId -> Hook.Opened -> Eff es Answer
resumeAnswer steps call found opened = do
    reads' <- readForAdvice
    onHookRun found call.session reads'.facts.pr $ \(LockedRun stamp run) ->
        Says <$> case commit stamp run (map (Cli,) (startedOn run.state)) of
            Left refusal -> ([], refusedText "resume" run refusal)
            Right (restart, after) ->
                let owed = Handover.due stamp.session (keptLines after)
                    -- With a page due the next step waits, and state next derives its events again.
                    (new, next) = case owed of
                        Just _ -> ([], "")
                        Nothing ->
                            let (advised, _, out) = hookAdvice steps reads' stamp after
                             in (advised, out.text)
                 in ( map (.envelope) restart <> new
                    , -- First: past 10,000 characters Claude Code shows only the first 2,000.
                      Text.unlines
                        (Handover.sessionStartLines run.state.run opened.source owed)
                        <> recordedLines restart
                        <> showRun steps after.g after.state after.logged
                        <> fuelAgain after.state
                        <> next
                    )
  where
    startedOn state =
        OfEngine (SessionStarted (sessionOf call opened))
            : maybeToList (restartOf steps opened.source state)
    -- A compaction dropped the rows @state next@ printed once: print them again.
    fuelAgain state =
        foldMap
            ("\n" <>)
            (Render.fuelBlock (runFlowName state.start.flow) =<< state.fuel)
