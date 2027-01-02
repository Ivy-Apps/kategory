{- | The effect shell of @state@, its entry: 'main' runs one command, 'hook'
one hook event. Each is dispatched to the module of its topic, an
@App.Shell.<Name>@. These read the worktree, git and GitHub, decide in pure
code, then append to the log and print. Every decision is the kernel's; the
shell moves data between them and the effects.
-}
module App.Shell (main, hook) where

import App.ChiefHold (waitsForPages)
import App.Command (
    Command (..),
    RunCommand (..),
    anyEvent,
    failureText,
    help,
    parseCommand,
    parseHook,
    roleFamilies,
    sqlRefused,
 )
import App.Command qualified as Command (Command (Chief))
import App.Effects.Log qualified as Log
import App.Record (Recording (..))
import App.Render qualified as Render
import App.Route qualified as Route
import App.Search qualified as Search
import App.Shell.Artifacts (readAt, registerArtifact, rereadable)
import App.Shell.Autonomous (chiefSwitchesMode)
import App.Shell.ChiefArchive (chiefArchive, chiefArchiveDead)
import App.Shell.ChiefGitHub (chiefCloseIssue, chiefMerge)
import App.Shell.ChiefInbox (
    chiefAnswer,
    chiefDid,
    chiefOpen,
    chiefSent,
    chiefTell,
    chiefWatch,
    relayAnswers,
 )
import App.Shell.ChiefLog (answererHere, chiefActs, chiefLaunched, chiefRunHere)
import App.Shell.ChiefStart (
    chiefRevived,
    chiefStartsAdmin,
    chiefStartsNew,
    chiefStartsRevive,
    chiefStartsRound,
 )
import App.Shell.Commit (LockedRun (..), Output (..))
import App.Shell.Gather (sliceCounts)
import App.Shell.Handback (aheadOfWorked, commandEnding, pipedIn)
import App.Shell.Handover (
    awaitResumes,
    handOver,
    relayAwait,
    relayEnded,
    relaySuccessor,
    wake,
 )
import App.Shell.Here (inWorktree, loadSteps)
import App.Shell.HookAnswer (
    agentsEnded,
    begunText,
    bindAnswer,
    boundGate,
    denialLogged,
    spawnUnadmitted,
    unboundGate,
    wantAnswer,
 )
import App.Shell.HookStart (boundOrHere, lateBind)
import App.Shell.Init (initRun, moveRun, reopenedFirst, takeOverRun)
import App.Shell.Links (changeGap, closeNeed)
import App.Shell.Messages (messagesSaved)
import App.Shell.OnRun (
    Ran (..),
    appendingOn,
    endedBy,
    handingBack,
    listenOn,
    noRun,
    noRunAware,
    orNoRun,
    runWorktreesRemoved,
 )
import App.Shell.Program (
    Shell,
    Told (..),
    exitOf,
    outageAware,
    refusalAware,
    saying,
    toldOut,
    usageOut,
 )
import App.Shell.Reading (
    decisionsBlock,
    dump,
    rendered,
    resumedPage,
    showLine,
    showPart,
    showSummary,
    tasks,
 )
import App.Shell.Reads (
    CommandReads (..),
    ReadBefore (..),
    WasRead (..),
    childJudgedHere,
    evidenceOf,
    linesAtHeadHere,
    portsAbsent,
    readBefore,
    reportReview,
    reviewingHere,
    stdinText,
    unstored,
 )
import App.Shell.Roadmap (
    chiefActedOnItem,
    chiefDraftedItem,
    roadmapEdited,
    roadmapShown,
    roadmapTaken,
 )
import App.Shell.RoadmapStart (chiefStartsItem)
import App.Shell.Takeover (everyPageRead, nextStep)
import App.ShowTarget (ShowTarget (..))
import Control.Applicative ((<|>))
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (traverse_)
import Data.Functor (($>), (<&>))
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Effectful (Eff)
import Effectful.Exception (try)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Store.Query (DecisionsForm (..), boundsAt)
import Facts.Review.Api (Tiered (..), lockedNames, lockedReviewers)
import Facts.Workgraph.Api (Retrying (..), SliceMove (..))
import Processes.Chief.Api (ChiefStep (..))
import Processes.Chief.Api qualified as ChiefEvent
import Processes.Handbacks.Api (PipedIn (..), Worked (..))
import Processes.Hooks.Api (
    Answer (..),
    Call (..),
    Gate (..),
    HookName (..),
    Job (..),
    Reply (..),
    callOf,
    encodeReply,
    flowSkill,
    hookName,
    leadSkillName,
    parseHookEvent,
    replyOf,
    spawnCallOf,
    toldOf,
    wants,
 )
import Processes.Hooks.Workflows.Slot (callerBinding)
import Processes.Hooks.Workflows.Telling (answering, hookError, telling)
import Run.Table (Steps)
import Shared.Console (Failure (..))
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console qualified as Console
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.Id (RunId, SliceId, runIdText)
import Shared.Stored.StepArtifact (Sha)
import System.Exit (ExitCode (..))

-- | Run one command from argv; a failure goes to stderr with its exit code.
main :: (Shell es) => [Text] -> Eff es ExitCode
main argv =
    loadSteps >>= \case
        Left failure -> failed "steps" failure
        Right steps -> case parseCommand steps argv of
            Left said -> usageOut "state" said
            Right (sub, parsed) ->
                either
                    (pure . Left)
                    (noRunAware argv . outageAware . refusalAware . execute steps)
                    parsed
                    >>= either (failed sub) toldOut
  where
    failed sub failure = Console.err (failureText sub failure) $> exitOf failure.exit

{- | @state-hook <name>@: one hook event on stdin, its reply on stdout. Bad
usage or stdin exits 2; past that it never fails the agent: a worktree with no
run it reads is silence, a refusal or an error is context (fail open and tell).
-}
hook :: (Shell es) => [Text] -> Eff es ExitCode
hook argv = case parseHook argv of
    Left said -> usageOut "state-hook" said
    Right name -> do
        input <- Console.readStdin
        case parseHookEvent (LBS.fromStrict input) of
            Left why -> usage ("state-hook " <> hookName name <> ": " <> why)
            Right event ->
                loadSteps >>= \case
                    Left failure ->
                        Console.err (failureText ("hook " <> hookName name) failure) $> ExitFailure 1
                    Right steps -> case wants steps name event of
                        Left why -> usage why
                        Right job ->
                            traverse_ (jobTold steps name input (callOf event)) job $> ExitSuccess
  where
    usage line = Console.err (line <> "\n") $> ExitFailure 2

-- | Print a job's reply; a refusal or a disk or git error is told as the reply.
jobTold ::
    (Shell es) => Steps -> HookName -> BS.ByteString -> Call -> Job -> Eff es ()
jobTold steps name input call job = do
    said <- try (refusalAware (Right <$> jobReply steps name input call job))
    -- aeson encodes UTF-8, so the reply decodes whole.
    traverse_ (Console.out . decodeUtf8 . LBS.toStrict) . encodeReply $ case said of
        Right (Right reply) -> reply
        Right (Left failure) -> toldOf job (failureText ("hook " <> hookName name) failure)
        Left e -> toldOf job (hookError name e)

{- | A hook's reply to its job: how work begins needs no run, a lead skill
marking its agent a lead; a route denies a @state@ call at another run than
the caller's, a subagent's chief command, a root's @state init@ of its own run's
child, a @state init@ with a command after it and an unbound lead's write; the rest is what the caller's run says. A disk or git error is context naming the run once one is
known: the bound one, then the one found. One before either, such as reading
the caller's binding, names none, as no run is known yet.
-}
jobReply ::
    (Shell es) => Steps -> HookName -> BS.ByteString -> Call -> Job -> Eff es Reply
jobReply steps name input call job = case job of
    Begins begin -> replyOf job <$> begunText steps call begin
    -- A subagent's parentless init is told first: its fix is a new init line.
    -- Neither subagent denial reads the binding, so one bound to no run is told too.
    Routes (RunsShell command)
        | Just why <-
            (call.agent *> Route.parentlessInit steps command)
                <|> (call.agent *> Route.chiefOnly steps command)
                <|> Route.initNotLast command ->
            pure (Deny why)
    Routes gate ->
        lateBind steps call *> callerBinding call >>= \(slot, bound) ->
            maybe NoReply Deny
                <$> maybe (unboundGate call slot gate) (boundGate steps call gate) bound
    Asks want ->
        lateBind steps call *> callerBinding call >>= \(slot, bound) -> do
            answer <-
                answering name bound (wantAnswer steps name input call want slot bound)
            -- Asked after the spawn's own write: what it logged decides the deny.
            unadmitted <- case spawnCallOf want of
                Just toolCall ->
                    boundOrHere call bound >>= maybe (pure Nothing) (`spawnUnadmitted` toolCall)
                Nothing -> pure Nothing
            pure $ case (unadmitted, answer) of
                (Just why, _) -> Deny why
                (Nothing, Says said) -> replyOf job said
                (Nothing, Denies why _) -> Deny why
    Binds bind ->
        callerBinding call >>= \(slot, bound) ->
            replyOf job
                <$> telling name bound (bindAnswer steps name call bind slot bound)
    Ends end -> replyOf job <$> agentsEnded steps input call end
    -- Another session than chief's refuses it: the usual case, and told to nobody.
    Sends sent -> NoReply <$ chiefSent call.session sent
    -- The call is answered already, so a run that refuses the row is told to nobody.
    Records denial -> NoReply <$ denialLogged steps call denial
    Saves messages -> NoReply <$ messagesSaved call messages

execute :: (Shell es) => Steps -> Command -> Eff es (Either Failure Told)
execute steps = \case
    -- Its exit 2 wakes the lead, so a failure, a 'BadInput' one too, exits 1.
    Wake step ->
        Right . either (Unwatched . failureText "wake") id
            <$> outageAware (refusalAware (wake step))
    AwaitResumes -> awaitResumes steps
    Command.Chief step -> executeChief step
    Help -> saying $ pure (Right (help steps))
    ListRoles -> saying $ pure (Right (roleFamilies steps))
    Render block flow -> saying $ pure (Right (rendered steps block flow))
    RenderFuel fuelRole -> saying $ pure (Right (Render.fuelRendered fuelRole))
    Reviewers fuel tiered groups ->
        saying . pure . Right $
            "locked reviewers: "
                <> lockedNames (lockedReviewers fuel tiered.tier tiered.facts groups)
    Init args ->
        saying $ inWorktree (initRun steps args)
    InitResume run reopen -> saying $ inWorktree (takeOverRun steps run reopen)
    Move target -> saying $ inWorktree (`moveRun` target)
    Tasks -> saying tasks
    HandOver handover review -> saying $ handOver steps handover review
    RelaySuccessor site -> saying $ relaySuccessor steps site
    RelayEnded run -> saying $ relayEnded run
    RelayAwait wait seconds run -> relayAwait wait seconds run
    ShowStored target -> saying $ case target of
        SummaryOf run -> showSummary run
        PartOf run part cursor -> showPart run part cursor
        LineOf ref cursor -> showLine ref cursor
    ChangeGap ref change -> saying $ changeGap ref change
    OnRun (Record (NeedDone ref note)) -> saying $ closeNeed ref note
    Register location from by labels tier -> saying $ registerArtifact location from by labels tier
    Dump run -> saying $ dump run
    Report kind window -> saying $ Right <$> Log.report kind window
    ReportGaps window repo format -> saying $ Right <$> Log.gapsReport window repo format
    ReportUsage range run groups ->
        saying $
            Clock.now >>= \at -> Right <$> Log.usageReport (boundsAt at range) run groups
    ReportFriction since ->
        saying $ Clock.now >>= \at -> Right <$> Log.frictionReport at since
    ReportDecisions form ->
        saying $ case form of
            DecisionsTable window -> Right <$> Log.decisionsReport window
            DecisionsBlock run -> decisionsBlock run
    Search words' window ->
        saying $
            Right
                <$> Log.search
                    Search.Query {words', window, chief = leadSkillName (flowSkill Fleet)}
    ReportReview pr format -> reportReview pr format
    Sql statement -> saying $ Bifunctor.first sqlRefused <$> Log.sql statement
    Listen port -> listenOn port
    Resume run cursor -> saying $ resumedPage run cursor
    Next format -> saying (nextStep steps id format)
    HandbackOf role child worked -> saying $ handedBackHere steps role child worked
    ConcernRaise cid ->
        saying . runExceptT $
            ExceptT . onRunCommand steps . RaiseFrom cid
                =<< ExceptT (stdinText "the findings")
    MergeSlice slice sha -> saying $ sliceMergedHere steps slice sha
    -- The child's reopened first, then the lead's records of it.
    OnRun command@(Retry task Reopen why) ->
        saying . runExceptT $
            ExceptT (reopenedFirst task why) *> ExceptT (onRunCommand steps command)
    OnRun command -> saying $ onRunCommand steps command
    RelayAnswers relayed -> relayAnswers relayed
    ShowRoadmap -> saying roadmapShown
    EditRoadmap edit -> saying $ roadmapEdited edit
    TakeRoadmap from -> saying $ roadmapTaken from

executeChief :: (Shell es) => ChiefStep -> Eff es (Either Failure Told)
executeChief step = runExceptT $ do
    Monad.when (waitsForPages step) (ExceptT everyPageRead)
    ExceptT (chiefStep step)

chiefStep :: (Shell es) => ChiefStep -> Eff es (Either Failure Told)
chiefStep = \case
    CheckChief -> saying $ fmap ((<> "\n") . runIdText) <$> chiefRunHere
    LogLaunch launch building -> saying $ chiefLaunched launch building
    LogRevive run session item -> saying $ chiefRevived run session item
    LogRound handle -> saying $ chiefActs ChiefEvent.RoundStarted (pure handle)
    MergeChief pr judged -> saying $ chiefMerge pr judged
    WatchChief -> Right <$> chiefWatch
    SeeItems handles -> saying $ chiefActs ChiefEvent.Seen handles
    TakeItem handle -> saying $ chiefActs ChiefEvent.Taken (pure handle)
    TellRun run handle text -> saying $ chiefTell run handle text
    AnswerChief relayed -> chiefAnswer relayed
    OpenChief named -> chiefOpen named
    ListActs -> saying chiefDid
    StartNew agent -> saying $ chiefStartsNew agent
    StartItem asked -> chiefStartsItem asked
    StartRound asked -> saying $ chiefStartsRound asked
    StartRevive asked -> chiefStartsRevive asked
    StartAdmin asked -> saying $ chiefStartsAdmin asked
    CloseIssue closing -> saying $ chiefCloseIssue closing
    ArchiveRun run ended -> saying $ chiefArchive run ended
    ArchiveDead -> chiefArchiveDead
    ActOnItem item act -> saying $ chiefActedOnItem item act
    DraftItem item repo -> saying $ chiefDraftedItem item repo
    SwitchMode command -> saying $ chiefSwitchesMode command

{- | @state handback@: the message on stdin recorded on the run here, then the
worktrees of a run it ended removed.
-}
handedBackHere ::
    (Shell es) =>
    Steps ->
    AgentRole ->
    Maybe RunId ->
    Maybe Worked ->
    Eff es (Either Failure Text)
handedBackHere steps role child worked = runExceptT $ do
    message <- ExceptT (stdinText "the hand-back")
    again <- lift rereadable
    -- Read before the lock, as the hook reads it. Its failure waits: no run here,
    -- then a strict run's refusal, is told first.
    ahead <- lift (aheadOfWorked worked message)
    let piped = PipedIn {role, child, worked, message}
    (out, ended) <-
        ExceptT . fmap orNoRun . appendingOn . endedBy $ \stamp run ->
            pipedIn steps again piped ahead (LockedRun stamp run)
    lift $ (out.text <>) <$> maybe (pure "") runWorktreesRemoved ended

-- | A slice's merge recorded with its changed lines. When they are unknown, why is told first.
sliceMergedHere ::
    (Shell es) => Steps -> SliceId -> Sha -> Eff es (Either Failure Text)
sliceMergedHere steps slice sha = do
    (counted, warned) <- sliceCounts slice
    fmap (warned <>)
        <$> onRunCommand steps (Record (MovesSlice slice (const (SliceMerged sha counted))))

-- | A command on the run here: what it needs read first, then planned and recorded under the lock.
onRunCommand ::
    (Shell es) => Steps -> RunCommand -> Eff es (Either Failure Text)
onRunCommand steps command = runExceptT $ do
    reads' <- ExceptT (commandReads command)
    again <- lift rereadable
    ExceptT $
        handingBack
            steps
            (\stamp run -> commandEnding steps again reads' command (LockedRun stamp run))
            <&> \case
                -- With no run, nothing says where the run is: every event is named.
                NoRun | RecordUnknown name <- command -> Left (anyEvent name)
                NoRun -> Left noRun
                Ran result -> result

-- | What the command needs, read before the lock, as GitHub is.
commandReads ::
    (Shell es) => RunCommand -> Eff es (Either Failure CommandReads)
commandReads command = runExceptT $ do
    (reviewing, wordsRead) <- case readBefore command of
        ReadsFile path -> (,) <$> ExceptT reviewingHere <*> lift (FileRead <$> readAt path)
        ReadsJudgement -> besideReviewing (fmap JudgementRead <$> childJudgedHere)
        ReadsLines pointed -> besideReviewing (fmap LinesRead <$> linesAtHeadHere pointed)
        ReadsNothing -> (,NothingRead) <$> ExceptT reviewingHere
    lift $ do
        answerer <- answererHere command
        unknown <- Monad.filterM unstored (evidenceOf command)
        -- The gaps a filed gap may repeat: read before it is logged, never itself.
        roots <- concat <$> sequenceA [Log.openGaps | Record (Filing _) <- [command]]
        absent <- portsAbsent command
        pure
            CommandReads
                { wordsRead
                , unstored = unknown
                , roots
                , absent
                , reviewing
                , answerer
                }
  where
    -- One 'ExceptT' over the two: the second is read even when the first fails.
    besideReviewing second = ExceptT $ liftA2 (,) <$> reviewingHere <*> second
