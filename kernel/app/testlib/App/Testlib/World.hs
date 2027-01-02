{- | The world @state@ and @state-hook@ run in, made of the test doubles: a
worktree on branch @feat@ at @/work@ whose base @main@ is on origin, its
notes dir @/notes@, and a GitHub with no PR for the branch yet. Each call is
one process: it runs a shell program in the world and leaves it changed, as
the e2e specs' calls do a temp repo.
-}
module App.Testlib.World (
    World (..),
    Ran (..),
    newWorld,
    joinFamily,
    state,
    stateIn,
    inWorld,
    ranProgram,
    hook,
    succeeded,
    called,
    succeeds,
    succeedsIn,
    hookSucceeds,
    shouldRefuseWith,
    shouldRefuseSaying,
    shouldSucceedCleanly,
    complainsOf,
    shouldSay,
    gainedSince,
    saysAll,
    sectionOf,
    sectionFrom,
    askedQId,
    askedToUser,
    askedHere,
    codeFor,
    askedWithAdvice,
    fixesOf,
    fixLines,
    refusal,
    refusesAll,
    rowsOfBoth,
    ranAsWritten,
    ranFilled,
    startedRun,
    startedIn,
    startedFleet,
    chiefOf,
    chiefElsewhere,
    besideChief,
    onlyRunning,
    addRequirements,
    requirementAdded,
    requirementsAdded,
    atPlanAt,
    atPlanOf,
    atPlanOverFiles,
    atPlanWithDiff,
    addShard,
    addShardWith,
    thirteenFiles,
    shardsAdded,
    stopRun,
    runStopped,
    withChanges,
    withFolder,
    putFile,
    putBytes,
    removeFile,
    tenXAtFanOut,
    tenXAtFanOutOf,
    tenXAtFanOutBy,
    childInit,
    childRun,
    spawnedChildOf,
    childReview,
    childReviewed,
    bothMet,
    reviewerRole,
    readyReview,
    spawnReviewer,
    spawnReviewerAs,
    spawnedAndBound,
    agentBound,
    sliceBound,
    sliceSpawned,
    implementing,
    reportedBy,
    reviewerHandsBack,
    reviewersHandBackClean,
    researched,
    researchedLoops,
    childJudged,
    plantedReviewers,
    cleanHandback,
    childHandback,
    keeping,
    delegating,
    untaskedChild,
    atWorktree,
    briefStored,
    adding,
    autonomousMode,
    later,
    clockOf,
    cdInto,
    addWorktree,
    inOtherRun,
    inRunAt,
    inRunWith,
    byOthersAgent,
    byOthersSession,
    bySession,
    handsOver,
    readied,
    readiedWith,
    withOrigin,
    otherNotes,
    filedGap,
    harnessGap,
    removeWorktree,
    deleteWorktreeDir,
    childWorktree,
    logged,
    loggedIn,
    eventsOf,
    runOf,
    parsedRunId,
    storeDown,
    storeDownFor,
    loggedEvents,
    loggingNothing,
    loggedEventsIn,
    reviewSources,
    headOf,
    draftPr,
    prOn,
    onGitHub,
    prDiff,
    prReplyOf,
    prReplyWith,
    prHead,
    tracking,
    trackerNow,
    editLog,
    editLogIn,
    closedByChiefIn,
    appendUnread,
    appendSpan,
    appendEvent,
    appendEventAfter,
    forgetReviewedHead,
    gatheredConversation,
    lessUnread,
    unknownType,
    newerStart,
    logRows,
    logRowsIn,
    fileBytes,
    prUrl,
    notes,
    boundRun,
    leadStarted,
    takenOverBy,
    takenOver,
    resumedAt,
    movedTo,
    asGitIsAsked,
    threeLevels,
    directLevels,
    forwardedByMid,
    climbed,
    midNotes,
    grandNotes,
    midWorktree,
    grandWorktree,
    takenOverFirst,
    sessionExported,
    exported,
    launchOf,
    replacing,
    drained,
    unreviewedHandover,
    reviewedHandover,
    userHandover,
    relaySuccessor,
    relayDir,
    limited,
    limitedAt,
    limitedByFlow,
    contextAt,
    calledAt,
    sessionStart,
    sessionStartIn,
    asSession,
    editedEvent,
    byAgent,
    contextOf,
    denialOf,
    transcriptFile,
    handedBack,
    handedBackBy,
    spawnedWith,
    bySpawner,
    deniedEarlier,
    spawnCall,
    spawned,
    spawnedAs,
    spawnedSlice,
    slicePrompt,
    withPrompt,
    spawnedSliceBy,
    agentStarted,
    agentStartedAs,
    stateCall,
    stateCallFrom,
    subagentOf,
    editCall,
    spawnResult,
    spawnResultOf,
    spawnResultBy,
    initRan,
    initRanBy,
    leadInitRan,
    leadInitRanIn,
    initPrinted,
    typedSkill,
    agentStop,
    stopFields,
    agentStopAnsweredBy,
    agentStopSaying,
    agentStopRequesting,
    leadStop,
    stopCall,
    sentTo,
    sentFields,
    acceptedSend,
    Act (..),
    drive,
    driveOut,
    driveOn,
    recorded,
    ready,
    reviewed,
    simplified,
    toImplement,
    toSimplifyPr,
    balancedPath,
    atReview,
    toSliceStep,
    atImplement,
    built,
    fixSlice,
    fixed,
    oneSlice,
    oneSliceTranscript,
    refinePasses,
    throughDerisk,
    atResearch,
    hookEvent,
    nextIn,
    nextAt,
    nextPage,
    pageLines,
    pagesFrom,
    longRun,
    longNote,
    ownWorktreeNamed,
) where

import App.Cli (exitNumber)
import App.Effects.Log qualified as RunLog
import App.Next (PullRequest (..))
import App.Record (fillWith)
import App.Shell qualified as Shell
import App.Shell.Program qualified as Program
import App.Testlib.Doubles.Log (interceptingLog, runLogInMemory)
import App.Testlib.PrintedPr (printedPr)
import App.Testlib.SlotFill (filler)
import Control.Applicative ((<|>))
import Control.Monad (guard, void, (<=<), (>=>))
import Control.Monad qualified as Monad (when)
import Data.Aeson (
    Object,
    Value (..),
    decode,
    decodeStrict,
    decodeStrictText,
    encode,
    object,
    (.=),
 )
import Data.Aeson.Key (Key, fromText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_, traverse_)
import Data.Functor (($>))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (find, isPrefixOf, unsnoc)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Data.Word (Word8)
import Effectful (Eff, runPureEff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Effectful.Exception (handleJust)
import Effectful.State.Static.Local (runState)
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Engine.Run.Stored.Child (Stop (..), StopCause (ClosedByChief))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanOrigin (..),
    SpanStart (SpanStart),
 )
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.EventRow qualified as Row
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Testlib.Doubles.Log (
    Access (..),
    Runs,
    editRows,
    noRuns,
    rowsOf,
    withAccess,
 )
import Engine.Store.Upcast (Upcasts, shipped)
import Facts.Delivery.Api (Readiness (..))
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (AutonomousInstruction),
    NoteEvent (Instructed),
 )
import Facts.Review.Api (
    DiffFolder (..),
    Hunk (..),
    ReviewEvent (..),
    gatherQuery,
 )
import Facts.Review.Api qualified as Conversation
import Facts.Review.Api qualified as Log (
    BodyKind (..),
    Diff (..),
    Source (..),
    SourceKind (..),
    SourceOrigin (..),
    sourceKind,
    sourceKindText,
 )
import Facts.Review.Api qualified as Review
import Facts.Review.Api qualified as Reviewer
import Facts.Review.Effects.Ctx (CtxDiff (..))
import Facts.Review.Testlib.Doubles.Ctx (runCtxScripted)
import Facts.Review.Testlib.Fixtures qualified as Fixtures
import Numeric.Natural (Natural)
import Processes.Chief.Api (
    Activity (Resting),
    Listing (..),
    LiveSession,
    leaderOf,
 )
import Processes.Chief.Effects.Sessions (SessionState)
import Processes.Chief.Testlib.Doubles.Sessions (runSessionsScripted)
import Processes.Chief.Testlib.GithubPulls (GitHub, noPulls, runGitHubPulls)
import Processes.Chief.Testlib.LineageGen qualified as LineageGen (
    live,
    running,
 )
import Processes.Chief.Testlib.PullGen qualified as PullGen (repo)
import Processes.Hooks.Api (
    Observation (SessionEnded),
    SessionEndReason (EndedByChiefsClose),
 )
import Processes.Hooks.Testlib.Doubles.Listener (runListenerIdle)
import Processes.RoadmapStart.Testlib.DraftReads (draftReply)
import Run.Codec (Decoded (..), decodeRow, eventRow)
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Shared.Effects.Clock (Clock (..))
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.Git (Git, Since (..))
import Shared.Effects.Github (RateLimit (..))
import Shared.FixLine (Slot)
import Shared.Github.GraphQl (GraphQl)
import Shared.Github.PrView (PrView (..))
import Shared.ShellCommand (Segment (..), segments)
import Shared.Stored.FilePath (Path, pathText)
import Shared.Stored.FlowName (FlowName (TenXFlow))
import Shared.Stored.Id (RunId, SessionId (..), parseRunId, runIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    PrAddress (..),
    Repo (..),
    Sha (..),
    Task (..),
    Url (..),
    parseRepo,
 )
import Shared.Stored.StepArtifact qualified as Task (Task (flow))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Clock (interceptingClock, runClockFake)
import Shared.Testlib.Doubles.Console (
    Stdout (..),
    Streams (..),
    runConsoleCaptured,
 )
import Shared.Testlib.Doubles.Environment (runEnvironmentGiven)
import Shared.Testlib.Doubles.FileSystem (Disk (..), runFileSystemInMemory)
import Shared.Testlib.Doubles.Git (
    Checkouts (..),
    OtherTops (..),
    Reach (..),
    Trees,
    Worktree (
        Worktree,
        branch,
        committed,
        gitDir,
        head,
        history,
        mergeBases,
        numstats,
        onOrigin,
        originBranches,
        originTips,
        pullHeads,
        reaches,
        trees
    ),
    interceptingGit,
    noCheckouts,
    noTrees,
    runGitMissing,
    runGitScripted,
 )
import Shared.Testlib.Doubles.Git qualified as Git (Worktree (origin))
import Shared.Testlib.Doubles.Github (Tracker, noTracker, runGhScripted)
import Shared.Testlib.Doubles.Random (runRandomFixed)
import Shared.Testlib.Spelled (absolutePath, verbatim)
import Shared.Testlib.TaskFixtures (breakdownArgs, plainTask)
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath (splitDirectories, (</>))
import System.IO.Error (isFullError)
import Test.Hspec (
    Expectation,
    HasCallStack,
    expectationFailure,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

{- | Everything outside the process. The worktree's commits on @feat@ are
counted: each changes one line, as the e2e's do.
-}
data World = World
    { env :: Map String String
    , stdoutTo :: Stdout
    -- ^ What every call's stdout goes to.
    , disk :: Disk
    , runs :: Runs
    -- ^ The run store's runs, apart from the disk as the real store's are.
    , upcasts :: Upcasts
    -- ^ How the kernel reads the store's rows of older versions.
    , storeRefuses :: Maybe OpenRefusal
    -- ^ Why every open of the run store is refused, as the real one's is on a file it cannot take.
    , gitDir :: Either Text FilePath
    , others :: [FilePath]
    -- ^ The tops of other worktrees, apart from the one calls run in.
    , checkouts :: Checkouts
    -- ^ What each worktree git placed is on, its lock, and the repo's other branches.
    , reaches :: Map FilePath Reach
    -- ^ Where each worktree's HEAD is besides here, by top, where it is not simply pushed.
    , gitOnPath :: Bool
    -- ^ Without it every git call throws, as a missing binary's spawn does.
    , origin :: Maybe Text
    -- ^ The URL of the remote @origin@, if the repo has one.
    , originBranches :: [Branch]
    -- ^ Origin's branches, its default first.
    , originTips :: [(Branch, Sha)]
    -- ^ Where those of them are that are not at HEAD.
    , branch :: Maybe Branch
    , commits :: Int
    , pr :: PrView
    , graphql :: [(GraphQl, Value)]
    -- ^ GitHub's reply to each GraphQL query; any other is an outage.
    , tracker :: Tracker
    -- ^ The issues of one repository on GitHub.
    , originShas :: [Sha]
    -- ^ The commits origin serves by sha that the repo lacks.
    , originPulls :: [(Natural, Sha)]
    -- ^ Origin's @pull/<n>/head@ refs, each at its PR's head.
    , committed :: [((Sha, Text), Text)]
    -- ^ Each file's text at a commit the repo has, by its path from the top.
    , mergeBases :: [((Sha, Branch), Sha)]
    -- ^ The merge base of a commit and a base; a pair not listed shares no history.
    , trees :: Trees
    , ctxDiffs :: [((Branch, Sha), CtxDiff)]
    -- ^ What @ctx diff <base> <head>@ writes for each pair; any other fails.
    , github :: GitHub
    -- ^ Its repository @o/r@, whose PRs a watch and a merge read.
    , sessions :: [(SessionId, SessionState)]
    -- ^ Each session's state; nobody can tell of any other.
    , live :: Listing
    -- ^ The sessions that run, as far as anybody can tell.
    , clock :: UTCTime
    , entropy :: [Word8]
    }

{- | The world, holding the flows' step table and the roles' families the
build exports as @STATE_STEPS@ and @STATE_ROLES@ (kernel/default.nix).
-}
newWorld :: IO (IORef World)
newWorld = do
    steps <- BS.readFile =<< getEnv "STATE_STEPS"
    roles <- BS.readFile =<< getEnv "STATE_ROLES"
    newIORef
        World
            { env =
                Map.fromList
                    [("STATE_STEPS", stepsPath), ("STATE_ROLES", rolesFile), ("HOME", "/home")]
            , stdoutTo = ToFile
            , disk =
                Disk
                    { files = Map.fromList [(stepsPath, steps), (rolesFile, roles)]
                    , dirs = Set.fromList ["/", "/etc", "/work", "/work/.git"]
                    , cwd = "/work"
                    }
            , runs = noRuns
            , upcasts = shipped
            , storeRefuses = Nothing
            , gitDir = Right "/work/.git"
            , others = []
            , checkouts = noCheckouts
            , reaches = Map.empty
            , gitOnPath = True
            , origin = Nothing
            , originBranches = [Branch "main"]
            , originTips = []
            , branch = Just (Branch "feat")
            , commits = 0
            , pr = PrViewFailed "no pull requests found for branch \"feat\"\n"
            , graphql = []
            , tracker = noTracker
            , originShas = []
            , originPulls = []
            , committed = []
            , mergeBases = []
            , trees = noTrees
            , ctxDiffs = []
            , github =
                noPulls
                    (Repo "o" "r")
                    PullGen.repo
                    (RateLimit 5000 (UTCTime (fromGregorian 2026 11 13) 3600))
            , sessions = []
            , live = Partial "no live sessions are scripted" []
            , clock = UTCTime (fromGregorian 2026 11 13) 0
            , entropy = cycle [0 .. 255]
            }
  where
    stepsPath = "/etc/steps.json"

-- | Where the world keeps the roles' families @STATE_ROLES@ names ('joinFamily').
rolesFile :: FilePath
rolesFile = "/etc/roles.json"

-- | The world's roles list this role, a member of this family, as a role's @family@ in its role.nix lists it.
joinFamily :: IORef World -> Text -> Text -> IO ()
joinFamily world member family =
    editFiles world (Map.alter (Just . withMember) rolesFile)
  where
    withMember = LBS.toStrict . encode . Map.insert member family . listed
    listed :: Maybe ByteString -> Map Text Text
    listed = fromMaybe Map.empty . (decodeStrict =<<)

-- | One call: its exit code, its output line by line, and its stdout as written.
data Ran = Ran {code :: Int, out :: [Text], err :: [Text], stdout :: ByteString}

state :: IORef World -> [Text] -> IO Ran
state world = stateIn world ""

stateIn :: IORef World -> ByteString -> [Text] -> IO Ran
stateIn world input argv = run world input (Shell.main argv)

-- | One @state-hook <name>@ call, fed the hook event on stdin.
hook :: IORef World -> Text -> LBS.ByteString -> IO Ran
hook world name input = run world (LBS.toStrict input) (Shell.hook [name])

run ::
    IORef World ->
    ByteString ->
    (forall es. (Program.Shell es) => Eff es ExitCode) ->
    IO Ran
run world input program = atomicModifyIORef' world $ \w ->
    let ((code, streams), after) = withDoubles input (endedByFullDisk program) w
     in ( after
        , Ran
            (exitNumber code)
            (Text.lines (decodeUtf8Lenient streams.stdout))
            (Text.lines streams.stderr)
            streams.stdout
        )

{- | The program, ended as the runtime ends a process whose stdout is on a full
disk: the error on stderr, exit 1. What it did before that stays done.
-}
endedByFullDisk :: (Console :> es) => Eff es ExitCode -> Eff es ExitCode
endedByFullDisk = handleJust (\e -> e <$ guard (isFullError e)) $ \e ->
    Console.err (tshow e <> "\n") $> ExitFailure 1

-- | A shell program run in the world, as a call runs it but for its streams: what it returns.
inWorld :: IORef World -> (forall es. (Program.Shell es) => Eff es a) -> IO a
inWorld world program = atomicModifyIORef' world $ \w ->
    let ((a, _), after) = withDoubles "" program w in (after, a)

-- | A program's run with nothing on stdin, its output kept, unlike 'inWorld'.
ranProgram ::
    IORef World -> (forall es. (Program.Shell es) => Eff es ExitCode) -> IO Ran
ranProgram world = run world ""

withDoubles ::
    ByteString ->
    (forall es. (Program.Shell es) => Eff es a) ->
    World ->
    ((a, Streams), World)
withDoubles input program w =
    let ( ((((((opened, github), tracker), OtherTops others), checkouts), disk), streams)
            , clock
            ) =
                runPureEff
                    . runClockFake w.clock
                    . runConsoleCaptured w.stdoutTo input
                    . runEnvironmentGiven w.env
                    . runState w.disk
                    . runState w.checkouts
                    . runState (OtherTops w.others)
                    . runFileSystemInMemory
                    . runState w.tracker
                    . runCtxScripted w.ctxDiffs
                    . runSessionsScripted w.sessions w.live
                    . runState w.github
                    . runGhScripted w.branch w.pr replies
                    . runGitHubPulls
                    . (if w.gitOnPath then runGitScripted (worktreeOf w) else runGitMissing)
                    . runListenerIdle
                    . runErrorNoCallStack @OpenRefusal
                    . runState w.runs
                    . runLogInMemory w.upcasts
                    . runRandomFixed w.entropy
                    $ maybe program (`refusingStore` program) w.storeRefuses
        replies tracked query = lookup query w.graphql <|> draftReply tracked query
        -- Only 'refusingStore' refuses an open, and the program tells it.
        ((a, entropy), runs) = either (error . show) id opened
     in ( (a, streams)
        , w {clock, entropy, runs, disk, others, checkouts, tracker, github}
        )

-- | The program, each of its opens of the run store refused so.
refusingStore ::
    (Error OpenRefusal :> es, RunLog.Log :> es) =>
    OpenRefusal -> Eff es a -> Eff es a
refusingStore why = interceptingLog (\_ _ -> throwError why)

worktreeOf :: World -> Worktree
worktreeOf w =
    Worktree
        { gitDir = w.gitDir
        , head = Just (headOf w.commits)
        , branch = w.branch
        , numstats =
            ((NamedRef (Branch hexBase), prHead), prNumstat)
                : [ ( (since, headOf w.commits)
                    , if w.commits == 0 then "" else Text.pack (show w.commits) <> "\t0\tchange.txt\n"
                    )
                  | since <-
                        [OriginBranch (Branch "main"), BaseCommit (headOf 0), NamedRef (Branch "main")]
                  ]
        , Git.origin = w.origin
        , history = map headOf [0 .. w.commits - 1]
        , onOrigin = w.originShas
        , pullHeads = w.originPulls
        , committed = w.committed
        , mergeBases = w.mergeBases
        , trees = w.trees
        , originBranches = w.originBranches
        , originTips = w.originTips
        , reaches = w.reaches
        }

-- | HEAD after this many commits on @feat@; 0 is @main@'s.
headOf :: Int -> Sha
headOf = Sha . Text.justifyRight 40 '0' . tshow

-- | The section of the output titled so, and its indented lines.
sectionOf :: Text -> [Text] -> [Text]
sectionOf title = takeSection . dropWhile (/= title)

-- | The section of the output whose title starts so, and its indented lines.
sectionFrom :: Text -> [Text] -> [Text]
sectionFrom prefix = takeSection . dropWhile (not . Text.isPrefixOf prefix)

-- | The first line, a section's title, and the indented lines right after it.
takeSection :: [Text] -> [Text]
takeSection = \case
    heading : rest -> heading : takeWhile ("  " `Text.isPrefixOf`) rest
    [] -> []

-- | The output of a call that must succeed.
succeeded :: (HasCallStack) => Ran -> IO [Text]
succeeded ran
    | ran.code == 0 = pure ran.out
    | otherwise =
        []
            <$ expectationFailure
                ("exit " <> show ran.code <> ": " <> Text.unpack (Text.unlines ran.err))

-- | What a @state@ call that must succeed printed.
called :: (HasCallStack) => IORef World -> [Text] -> IO [Text]
called world = succeeded <=< state world

-- | 'called', for what it changes: its output is dropped.
succeeds :: IORef World -> [Text] -> IO ()
succeeds world = void . called world

-- | 'succeeds' of a call fed this on stdin.
succeedsIn :: IORef World -> ByteString -> [Text] -> IO ()
succeedsIn world input = void . succeeded <=< stateIn world input

-- | 'succeeds' of a @state-hook <name>@ call, fed the hook event on stdin.
hookSucceeds :: IORef World -> Text -> LBS.ByteString -> IO ()
hookSucceeds world name = void . succeeded <=< hook world name

-- | The call is refused: exit 2, these lines and no other on stderr.
shouldRefuseWith :: (HasCallStack) => Ran -> [Text] -> Expectation
shouldRefuseWith ran printed = (ran.code, ran.err) `shouldBe` (2, printed)

-- | The call is refused: exit 2, this first line on stderr, whatever follows it.
shouldRefuseSaying :: (HasCallStack) => Ran -> Text -> Expectation
shouldRefuseSaying ran said = (ran.code, take 1 ran.err) `shouldBe` (2, [said])

-- | The call succeeds with nothing on stderr: its output is not looked at.
shouldSucceedCleanly :: (HasCallStack) => Ran -> Expectation
shouldSucceedCleanly ran = (ran.code, ran.err) `shouldBe` (0, [])

-- | The call says this on stderr.
complainsOf :: (HasCallStack) => Ran -> Text -> Expectation
complainsOf ran said = Text.unlines ran.err `shouldSatisfy` Text.isInfixOf said

-- | The text holds this part. A failure shows the text.
shouldSay :: (HasCallStack) => Text -> Text -> Expectation
said `shouldSay` part = (part `Text.isInfixOf` said, said) `shouldBe` (True, said)

-- | What a run's log, listed so, gained after this earlier listing of it: @loggedEvents world `gainedSince` before'@.
gainedSince :: IO [a] -> [a] -> IO [a]
gainedSince listed earlier = drop (length earlier) <$> listed

-- | A text that says each of these phrases.
saysAll :: [Text] -> Text -> Bool
saysAll phrases said = all (`Text.isInfixOf` said) phrases

-- | @state ask@ with these words, which must succeed: the qid it prints.
askedQId :: IORef World -> [Text] -> IO Text
askedQId world = fmap fst . askedWithAdvice world

-- | The id of a Design question this run asks the user.
askedToUser :: IORef World -> IO Text
askedToUser world = askedQId world ["--kind", "Design", "--to", "user", "which", "store?"]

-- | A question asked in the run 'inOtherRun' starts: the run's id and the question's.
askedHere :: IORef World -> IO (Text, Text)
askedHere world = do
    qid <- askedToUser world
    loggedIn world otherNotes >>= \case
        first : _ -> pure (runIdText first.run, qid)
        [] -> fail "no run logged"

-- | The code of the question with this id, in a repo whose name starts with this letter.
codeFor :: Text -> Text -> Text
codeFor letter qid = letter <> Text.takeWhileEnd (/= ':') qid

-- | 'askedQId', with the advice the ask prints after its qid.
askedWithAdvice :: IORef World -> [Text] -> IO (Text, [Text])
askedWithAdvice world argv =
    called world ("ask" : argv) >>= \case
        asked : advice | Just qid <- Text.stripPrefix "asked " asked -> pure (qid, advice)
        out -> ("", []) <$ expectationFailure ("no asked line: " <> show out)

-- | The fix lines of a refused call, each as written: one at least.
fixesOf :: IORef World -> [Text] -> IO [Text]
fixesOf world = fmap snd . refusal world ""

-- | A call's refusal, fed this on stdin: its first line, what it refused and why, then its fix lines.
refusal :: IORef World -> ByteString -> [Text] -> IO (Text, [Text])
refusal world input argv = do
    ran <- stateIn world input argv
    case (ran.code, ran.err) of
        (2, said : printed)
            | fixes@(_ : _) <- fixLines printed -> pure (said, fixes)
        _ ->
            ("", [])
                <$ expectationFailure
                    ("not refused with a fix: " <> show (argv, ran.code, ran.err))

-- | The answer is refused for this reason, and neither run logs a line: the one here and 'inOtherRun'.
refusesAll :: IORef World -> Text -> [Text] -> IO ()
refusesAll world why argv = do
    before' <- rowsOfBoth world
    ran <- state world ("answer" : argv)
    after' <- rowsOfBoth world
    (ran.code, ran.out, after' == before') `shouldBe` (2, [], True)
    ran `complainsOf` why

rowsOfBoth :: IORef World -> IO ([EventRow], [EventRow])
rowsOfBoth world = (,) <$> logRows world <*> logRowsIn world otherNotes

-- | The fix lines among a refusal's lines, each as written.
fixLines :: [Text] -> [Text]
fixLines = mapMaybe (Text.stripPrefix "fix: ")

ranAsWritten :: IORef World -> Text -> IO ()
ranAsWritten world = ranFilled world filler

{- | The fix line run as a shell runs it, the agent's own slots filled so:
each command in turn must exit 0, a @cd@ moves the commands after it, and
an @echo@ piped into a state command is its stdin.
-}
ranFilled :: IORef World -> (Slot -> Text) -> Text -> IO ()
ranFilled world value fix = case segments filled of
    Just found@(_ : _) -> ran found
    _ -> expectationFailure ("no command in " <> show fix)
  where
    filled = fillWith (Just . value) fix
    ran = \case
        [] -> pure ()
        Segment _ ("echo" : said) : Segment _ ("state" : argv) : rest
            | " | state " `Text.isInfixOf` filled -> do
                succeedsIn world (encodeUtf8 (Text.unwords said <> "\n")) argv
                ran rest
        segment : rest -> do
            case segment.tokens of
                ["cd", dir] -> cdInto world (Text.unpack dir)
                "state" : argv -> succeeds world argv
                _ -> expectationFailure ("neither cd nor state: " <> show segment.written)
            ran rest

-- | @init@ in the worktree's notes; the run's id.
startedRun :: IORef World -> IO Text
startedRun world = startedIn world []

{- | @init@ with these arguments, in the worktree's notes unless they name
others; the run's id. A run started in a worktree of its own is followed
there, as its @cd@ line says: later calls run in it.
-}
startedIn :: IORef World -> [Text] -> IO Text
startedIn world argv =
    called world ("init" : inNotes) >>= \case
        [line, _, "next: state next"] | Just runId <- Text.stripPrefix "started " line -> pure runId
        [line, _, next]
            | Just runId <- Text.stripPrefix "started " line
            , Just top <- ownWorktreeNamed next ->
                runId <$ cdInto world (Text.unpack top)
        other -> fail ("not started: " <> show other)
  where
    inNotes
        | "--notes" `elem` argv = argv
        | otherwise = "--notes" : Text.pack notes : argv

-- | The next line of a child run in its own worktree at this path.
nextIn :: FilePath -> Text
nextIn top = "next: " <> nextAt top

-- | The last line of a takeover's page, for a run in the worktree at this path.
nextAt :: FilePath -> Text
nextAt top = "cd " <> Text.pack top <> " && state next"

-- | The worktree a child's next line names: @next: cd <path> && state next@.
ownWorktreeNamed :: Text -> Maybe Text
ownWorktreeNamed = Text.stripPrefix "next: cd " >=> Text.stripSuffix " && state next"

{- | What this call prints, then what each command under a page prints, up to
the last page.
-}
pagesFrom :: (HasCallStack) => IORef World -> [Text] -> IO [[Text]]
pagesFrom world argv = do
    page <- called world argv
    (page :) <$> case nextPage page of
        [] -> pure []
        next -> pagesFrom world next

{- | The arguments of the @state@ command under a page, none under the last or
under an output that is no page. A takeover's pages end in
@cd <worktree> && state next@, the last too: the step it leads to is no page.
-}
nextPage :: [Text] -> [Text]
nextPage page = case Text.words . command . snd <$> unsnoc page of
    Just ("state" : argv) | not (null (pageLines page)) -> argv
    _ -> []
  where
    command line
        | "cd " `Text.isPrefixOf` line = snd (Text.breakOnEnd " && " line)
        | otherwise = line

-- | The lines that number an output as a page: none for a step or a packet of one page.
pageLines :: [Text] -> [Text]
pageLines = filter ("page " `Text.isPrefixOf`)

-- | A run whose packet takes three pages: its id.
longRun :: IORef World -> IO Text
longRun world =
    startedIn world ["--goal", "ship the packet"] <* succeeds world longNote

-- | The call that logs a core note of 40,000 letters, which makes a run's packet three pages long.
longNote :: [Text]
longNote =
    ["note", "--tier", "core", "--topic", "long", Text.replicate 40000 "n"]

-- | A fleet run started here, bound to no session.
startedFleet :: IORef World -> IO Text
startedFleet world = startedIn world ["--flow", "fleet"]

-- | A fleet run session @s1@ started and leads.
chiefOf :: IORef World -> IO Text
chiefOf world = do
    sessionExported world
    fleet <- startedFleet world
    fleet <$ takenOverBy world "s1" Null fleet

-- | Chief's fleet run in a worktree of its own, so another run can start at @/work@.
chiefElsewhere :: IORef World -> IO ()
chiefElsewhere world = do
    atWorktree world "/other"
    fleet <- startedIn world ["--flow", "fleet", "--notes", Text.pack otherNotes]
    takenOverBy world "s1" Null fleet
    atWorktree world "/work"

-- | Only these sessions run, and chief's own.
besideChief :: IORef World -> [LiveSession] -> IO ()
besideChief world = onlyRunning world . (LineageGen.live "s1" Resting :)

-- | Only these sessions run.
onlyRunning :: IORef World -> [LiveSession] -> IO ()
onlyRunning world sessions = modifyIORef' world $ \w ->
    w {live = Whole (LineageGen.running "/home/u/.claude" sessions)}

-- | Later calls run in this directory, as a @cd@ moves them: git finds the worktree it is in.
cdInto :: IORef World -> FilePath -> IO ()
cdInto world dir = modifyIORef' world $ \w -> w {disk = w.disk {cwd = dir}}

-- | Requirements R1 and R2, @One@ and @Two@, added to the run here.
addRequirements :: IORef World -> IO ()
addRequirements world = traverse_ (requirementAdded world) ["One", "Two"]

-- | This many more requirements from the plan, each taking the next id.
requirementsAdded :: IORef World -> Int -> IO ()
requirementsAdded world n =
    traverse_ (requirementAdded world . ("Holds " <>) . tshow) [1 .. n]

-- | A requirement of this text added from the plan.
requirementAdded :: IORef World -> Text -> IO ()
requirementAdded world text =
    succeeds world ["requirement", "add", "--source", "plan", text]

{- | A review run of this target at this Fuel, in the world 'onGitHub'
gives, ctx giving the same diff of the branch from @main@; @state next@'s
advice at @review_plan@ ('atPlanOf').
-}
atPlanAt :: Text -> IORef World -> [Text] -> IO [Text]
atPlanAt = atPlanOf id

{- | 'atPlanAt' in the world 'onGitHub' gives, ctx giving the same diff of
the branch from @main@, then changed by this: @state next@ gathers, then the
risk loop takes a skeptic's READY with facts and ends by its records
('researchedLoops').
-}
atPlanOf :: (World -> World) -> Text -> IORef World -> [Text] -> IO [Text]
atPlanOf edit fuel world target = do
    modifyIORef' world (edit . fromMain . onGitHub)
    _ <- startedIn world (["--flow", "review"] <> target)
    succeeds world ["record", "fuel.set", fuel]
    succeeds world ["next"]
    _ <- researchedLoops world
    called world ["next"]
  where
    fromMain w = w {ctxDiffs = ((Branch "main", headOf w.commits), prDiff) : w.ctxDiffs}

-- | 'atPlanOverFiles' with R1 and R2.
atPlanWithDiff :: Text -> IORef World -> [Text] -> IO ()
atPlanWithDiff fuel world files = do
    atPlanOverFiles fuel world files
    addRequirements world

-- | A review of 'prUrl' at @review_plan@ at this Fuel with a gathered diff of these files, each modified, and no requirement.
atPlanOverFiles :: Text -> IORef World -> [Text] -> IO ()
atPlanOverFiles fuel world files =
    void $
        atPlanOf
            (withChanges [(Fixtures.path file, Hunk 1 1) | file <- files])
            fuel
            world
            ["--pr", prUrl]

-- | One file more than a reviewer reads whole.
thirteenFiles :: [Text]
thirteenFiles = ["src/F" <> tshow n <> ".hs" | n <- [1 .. 13 :: Int]]

-- | These shards added in this order, each assigned its paths.
shardsAdded :: IORef World -> [(Text, [Text])] -> IO ()
shardsAdded world shards =
    for_ shards $ \(shard, assigned) -> succeeded =<< addShard world shard assigned

-- | @state shard add@ of this shard, assigning these paths.
addShard :: IORef World -> Text -> [Text] -> IO Ran
addShard = addShardWith []

-- | 'addShard' with these switches too, last.
addShardWith :: [Text] -> IORef World -> Text -> [Text] -> IO Ran
addShardWith switches world shard assigned =
    state world $
        ["shard", "add", shard, "--title", "the " <> shard, "--why", "it changes"]
            <> foldMap (\path -> ["--assign", path]) assigned
            <> switches

-- | The run stopped: 'runStopped' is what a later record is told.
stopRun :: IORef World -> IO ()
stopRun world = succeeds world ["stop", "failed", "no", "access"]

runStopped :: Text
runStopped = "state record: the event - the run stopped: failed no access"

-- | ctx giving a diff of these files, each modified in this one hunk.
withChanges :: [(Path, Hunk)] -> World -> World
withChanges = withFolder . changed

-- | ctx writing this folder for each diff it gives.
withFolder :: DiffFolder -> World -> World
withFolder folder w =
    w {ctxDiffs = [(pair, diff {folder}) | (pair, diff) <- w.ctxDiffs]}

{- | ctx's folder for a diff of these files, each modified in this one hunk:
per file an index row over two diff lines, its header and its hunk header.
-}
changed :: [(Path, Hunk)] -> DiffFolder
changed files =
    DiffFolder
        { index = Text.unlines (zipWith row [1 :: Int, 3 ..] paths)
        , status = Text.unlines (map ("M\t" <>) paths)
        , diff = Text.unlines (foldMap fileLines files)
        , attributes = ""
        }
  where
    paths = map (pathText . fst) files
    row first path = Text.unwords [path, tshow first, tshow (first + 1)]
    fileLines (path, hunk) =
        [ "diff --git a/" <> pathText path <> " b/" <> pathText path
        , "@@ -1 +" <> tshow hunk.start <> "," <> tshow hunk.count <> " @@"
        ]

notes :: FilePath
notes = "/notes"

-- | A file written outside @state@, as an agent writes the breakdown.
putFile :: IORef World -> FilePath -> Text -> IO ()
putFile world path = putBytes world path . encodeUtf8

-- | 'putFile' of bytes, in no encoding.
putBytes :: IORef World -> FilePath -> ByteString -> IO ()
putBytes world path = editFiles world . Map.insert path

-- | The brief stored by this run, which calls run in now: its worktree's top and its notes.
briefStored :: IORef World -> FilePath -> FilePath -> Text -> IO Text
briefStored world top dir run' = do
    putFile world (top </> "brief.md") "the brief\n"
    succeeds
        world
        ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    stored <- length <$> loggedEventsIn world dir
    pure (run' <> ":" <> Text.pack (show stored))

-- | @state roadmap add@ of this item, with this brief.
adding :: Text -> Text -> [Text]
adding item brief = ["roadmap", "add", item, "--brief", brief, "--role", "engineer"]

-- | The user turned the autonomous mode on.
autonomousMode :: Event
autonomousMode =
    OfNote $
        Instructed
            (Instruction AutonomousInstruction (verbatim "decide for me") Nothing)
            Nothing

-- | A file deleted outside @state@.
removeFile :: IORef World -> FilePath -> IO ()
removeFile world = editFiles world . Map.delete

editFiles ::
    IORef World -> (Map FilePath ByteString -> Map FilePath ByteString) -> IO ()
editFiles world edit = modifyIORef' world $ \w ->
    w {disk = w.disk {files = edit w.disk.files}}

{- | A 10x run at its fan-out with tasks @t1@ and @t2@, @t2@ depending on
@t1@, @t2@ heavy; the run's id.
-}
tenXAtFanOut :: IORef World -> IO Text
tenXAtFanOut world =
    tenXAtFanOutOf world [plainTask "t1" [], (plainTask "t2" ["t1"]) {heavy = True}]

-- | A 10x run at its fan-out with these tasks; the run's id.
tenXAtFanOutOf :: IORef World -> [Task] -> IO Text
tenXAtFanOutOf world = tenXAtFanOutBy world []

-- | A 10x run started with these further init arguments, at its fan-out with these tasks; the run's id.
tenXAtFanOutBy :: IORef World -> [Text] -> [Task] -> IO Text
tenXAtFanOutBy world argv tasks = do
    tenX <- startedIn world (["--flow", "10x"] <> argv)
    traverse_ (succeeds world) (breakdownArgs tasks)
    pure tenX

{- | The child run a parent's brief starts for this task, in the notes dir
given, in 'childWorktree', where later calls run; its id.
-}
childRun :: IORef World -> Text -> FilePath -> Text -> IO Text
childRun world parent dir task = do
    atWorktree world childWorktree
    startedIn world ["--notes", Text.pack dir, "--parent", parent, "--task", task]

-- | The init of task @t1@'s child run in @/child@, with these flags, under this parent.
childInit :: [Text] -> Text -> [Text]
childInit flags parent =
    ["init", "--notes", "/child"] <> flags <> ["--parent", parent, "--task", "t1"]

{- | The child of this 10x run's task t1, recorded spawning: its run's id.
Later calls run in the child's worktree.
-}
spawnedChildOf :: IORef World -> Text -> IO Text
spawnedChildOf world parent = do
    succeeds world ["record", "spawning", "t1"]
    childRun world parent "/child" "t1"

{- | A child review run of this run, at its review fork, of the PR, with
no hook, its blockers reviewer raising this many findings, the triage
keeping each, with these @triage.done@ arguments too ('childJudged'), then
handed back by the child's lead, which settles the parent's await. Later calls run in the
parent's worktree again. The child's id.
-}
childReview :: IORef World -> Text -> [Text] -> Int -> [Text] -> IO Text
childReview world parent groups kept judgement = do
    child <- childJudged world parent groups kept judgement
    -- The child's @state next@ past its hand_back is what hands it back.
    traverse_ (succeeds world) [["record", "handback.done"], ["next"]]
    atWorktree world "/work"
    pure child

-- | The child review run of this engineer, both requirements met, handed back by its own lead; its id.
childReviewed :: IORef World -> Text -> IO Text
childReviewed world engineer = childReview world engineer ["R1,R2"] 0 bothMet

-- | A judgement that finds R1 and R2 met.
bothMet :: [Text]
bothMet = ["--verdict", "R1=met", "--verdict", "R2=met"]

{- | A child review run of this run, of the PR, with no hook: started in
the parent's worktree, it works in one of its own, where later calls run,
moved past its gather, at Low on a code tier, these requirement groups
recorded, each reviewer it plants sent and handed back by the lead's
records, its blockers reviewer raising this many findings
('childHandback'), then triaged with these @triage.done@ arguments, each
finding kept. The child's id.
-}
childJudged :: IORef World -> Text -> [Text] -> Int -> [Text] -> IO Text
childJudged world parent groups kept judgement = do
    -- A finished run's notes dir starts no other: a later child takes the next one free.
    fresh <- freshReviewNotes . (.disk.dirs) <$> readIORef world
    child <-
        startedIn world $
            ["--notes", Text.pack fresh, "--parent", parent]
                <> ["--flow", "review", "--pr", prUrl]
    traverse_
        (succeeds world)
        [ ["record", "fuel.set", "low"]
        , ["override", "review_plan", "the sources are gathered"]
        , ["record", "review_plan.done", "code"] <> groups
        ]
    tasks <- called world ["tasks"]
    let reviewers = plantedReviewers tasks
    for_ reviewers $ \reviewer -> succeeds world ["reviewer", "spawned", reviewer]
    for_ reviewers $ \reviewer ->
        succeeded
            =<< stateIn
                world
                (encodeUtf8 (childHandback kept tasks reviewer))
                ["handback", reviewerRole reviewer, "--reviewer", reviewer]
    succeeds world $ ["record", "triage.done"] <> keeping kept <> judgement
    pure child

-- | The first of @/review@, @/review-2@ and so on that is none of these directories.
freshReviewNotes :: Set.Set FilePath -> FilePath
freshReviewNotes taken =
    fromMaybe "/review" . find (`Set.notMember` taken) $
        "/review" : ["/review-" <> show n | n <- [2 :: Int ..]]

{- | The ids the kernel gives the findings a child review's blockers
reviewer raises when it raises this many ('childHandback'): a child
review's first round, numbered from 1. Each is a row of its judgement.
-}
childFindings :: Int -> [Text]
childFindings kept = ["1.blockers." <> tshow k | k <- [1 .. kept]]

-- | The @triage.done@ arguments keeping each of 'childFindings'.
keeping :: Int -> [Text]
keeping = foldMap (\fid -> ["--decide", fid <> "=kept:major:other"]) . childFindings

-- | The ids of @state tasks@' @reviewer <id> (...): planned@ lines.
plantedReviewers :: [Text] -> [Text]
plantedReviewers = foldMap $ \line -> case Text.words line of
    "reviewer" : reviewer : _ -> [reviewer]
    _ -> []

{- | A clean review's hand-back by this reviewer, planted as these @state
tasks@ lines list it: it read no file, found nothing, and judges met each
requirement its group lists. Enough on a diff reviewed whole, where no slot
hands over.
-}
cleanHandback :: [Text] -> Text -> Text
cleanHandback = childHandback 0

{- | 'cleanHandback', but the blockers reviewer raises this many findings,
each on the file it lists read: the ones 'childFindings' names.
-}
childHandback :: Int -> [Text] -> Text -> Text
childHandback kept tasks reviewer =
    Text.unlines
        (["READY", "## Coverage"] <> read' <> ["## Findings"] <> findings <> verdicts)
  where
    (read', findings) = case (reviewer, kept) of
        ("blockers", n) | n > 0 -> (["src/Lib.hs"], foldMap finding [1 .. n])
        _ -> ([], ["none"])
    finding k =
        [ "F" <> tshow k <> " src/Lib.hs:" <> tshow k <> " Major the check is gone"
        , "   a blank input reaches the write"
        , "   Fix: check the input again"
        ]
    verdicts = case foldMap grouped tasks of
        [] -> []
        listed -> "## Requirements" : [requirement <> " Met it holds" | requirement <- listed]
    -- @reviewer G1 (group of R1 R2): planned@
    grouped line = case Text.words line of
        "reviewer" : named : "(group" : "of" : rest
            | named == reviewer ->
                let (before, closing) = break (Text.isSuffixOf "):") rest
                 in before <> map (Text.dropEnd 2) (take 1 closing)
        _ -> []

-- | The lead spawns reviewer @agent@ on this reviewer, its spawner's hook binding it.
spawnReviewer :: IORef World -> Text -> Text -> IO ()
spawnReviewer world agent reviewer = spawnReviewerAs world (reviewerRole reviewer) agent reviewer

-- | 'spawnReviewer' of an agent of this role.
spawnReviewerAs :: IORef World -> Text -> Text -> Text -> IO ()
spawnReviewerAs world role agent reviewer =
    spawnedAndBound world role agent ("Reviewer: " <> reviewer <> "\nReview it.\n")

-- | The lead spawns an agent of this role and id with this prompt, its spawner's hook binding it.
spawnedAndBound :: IORef World -> Text -> Text -> Text -> IO ()
spawnedAndBound world role agent prompt = do
    _ <- succeeded =<< harnessSpawn world (spawnedWith role agent prompt)
    hookSucceeds world "bind" (spawnResultOf role agent)

-- | 'sliceSpawned', the implementer bound.
sliceBound :: IORef World -> IO ()
sliceBound world = do
    sliceSpawned world
    hookSucceeds world "bind" (spawnResult "implementer")

-- | 'implementing', slice s1's implementer @a1@ spawned, its spawner's bind yet to come.
sliceSpawned :: IORef World -> IO ()
sliceSpawned world = do
    implementing world
    hookSucceeds world "spawn" (spawnedSlice "s1")

-- | A Balanced engineer run at its implement step, slice s1 there to build.
implementing :: IORef World -> IO ()
implementing world = void $ drive world (Record ["fuel.set", "balanced"] : atImplement)

-- | The lead spawns an agent of this role and id, the spawn and bind hooks seeing it.
agentBound :: IORef World -> Text -> Text -> IO ()
agentBound world role agent = do
    hookSucceeds world "spawn" (spawnedAs role agent)
    hookSucceeds world "bind" (spawnResultOf role agent)

-- | 'spawnedAndBound', then the agent hands back this report, its hook recording it.
reportedBy :: IORef World -> Text -> Text -> Text -> Text -> IO ()
reportedBy world role agent prompt report = do
    spawnedAndBound world role agent prompt
    hookSucceeds world "handback" (handedBackBy role agent report)

-- | 'spawnReviewer', then the agent hands back this report, its hook recording it.
reviewerHandsBack :: IORef World -> Text -> Text -> Text -> IO ()
reviewerHandsBack world agent reviewer report = do
    spawnReviewer world agent reviewer
    hookSucceeds
        world
        "handback"
        (handedBackBy (reviewerRole reviewer) agent report)

{- | Each reviewer these @state tasks@ lines plant spawned and handing back
clean, each by its hook, as a strict run takes them.
-}
reviewersHandBackClean :: IORef World -> [Text] -> IO ()
reviewersHandBackClean world tasks =
    for_ (plantedReviewers tasks) $ \reviewer ->
        reviewerHandsBack
            world
            ("of-" <> reviewer)
            reviewer
            (cleanHandback tasks reviewer)

-- | A researcher of this role and agent id spawned and handing back this report, each by its hook.
researched :: IORef World -> Text -> Text -> Text -> IO ()
researched world role agent = reportedBy world role agent (workPrompt role)

{- | A review's risk loop walked as a strict run plans on: its research,
its skeptic 'researched' with READY and facts, its enough and its
notes.done. The output of each of those two last records, in order.
-}
researchedLoops :: IORef World -> IO [[Text]]
researchedLoops world = do
    succeeds world ["record", "risk.research"]
    researched world "skeptic" "skeptic-1" "READY\nThe facts.\n"
    traverse
        (called world . ("record" :))
        [["risk.enough"], ["risk/notes.done"]]

-- | The role a reviewer of this slot runs as, as its SPAWN names it.
reviewerRole :: Text -> Text
reviewerRole slot =
    maybe
        (error ("no reviewer slot: " <> Text.unpack slot))
        (\parsed -> roleText (Reviewer.roleOf parsed.reviewer))
        (Review.parseSlot slot)

-- | A reviewer's READY hand-back that read these files and lists these finding lines.
readyReview :: [Text] -> [Text] -> Text
readyReview files findings =
    Text.unlines (["READY", "## Coverage"] <> files <> ["## Findings"] <> findings)

-- | An architect run whose engineer's prompt hands the work to a child engineer: at the fork that spawns it.
delegating :: IORef World -> IO Text
delegating world = do
    architect <- startedIn world ["--flow", "architect"]
    traverse_
        (succeeds world . ("record" :))
        [ ["fuel.set", "balanced"]
        , ["architect.prompt"]
        , ["prompt_kind.engineer"]
        , ["prompt_how.spawn"]
        , ["spawn/brief.written", "/notes/prompt-store.md"]
        ]
    pure architect

-- | A child run of the parent that names no task, in 'childWorktree', where later calls run; its id.
untaskedChild :: IORef World -> Text -> IO Text
untaskedChild world parent = do
    atWorktree world childWorktree
    startedIn world ["--notes", "/child", "--parent", parent]

-- | The worktree a child runs in, apart from the parent's at @/work@.
childWorktree :: FilePath
childWorktree = "/child-work"

-- | Later calls run in this worktree, on the disk from now on: its git dir is its top's @.git@.
atWorktree :: IORef World -> FilePath -> IO ()
atWorktree world top = modifyIORef' world $ \w ->
    let disk = w.disk
     in w
            { gitDir = Right (top </> ".git")
            , disk = disk {dirs = disk.dirs <> Set.fromList [top, top </> ".git"], cwd = top}
            }

-- | The clock moved on these seconds: later calls stamp and read the time so.
later :: IORef World -> NominalDiffTime -> IO ()
later world seconds = modifyIORef' world (\w -> w {clock = addUTCTime seconds w.clock})

-- | The time on the world's clock.
clockOf :: IORef World -> IO UTCTime
clockOf world = (.clock) <$> readIORef world

-- | Another worktree at this top, its git dir its top's @.git@; calls run where they did.
addWorktree :: IORef World -> FilePath -> IO ()
addWorktree world top = modifyIORef' world $ \w ->
    let disk = w.disk
     in w
            { others = top : w.others
            , disk = disk {dirs = disk.dirs <> Set.fromList [top, top </> ".git"]}
            }

{- | These calls in a run started in a worktree of its own, at @/other@ with
'otherNotes'; later calls run at @/work@ again.
-}
inOtherRun :: IORef World -> IO a -> IO a
inOtherRun world calls = inRunAt world "/other" otherNotes (const calls)

{- | These calls, given its id, in a run started in a worktree of its own at this
top with these notes; later calls run at @/work@ again.
-}
inRunAt :: IORef World -> FilePath -> FilePath -> (Text -> IO a) -> IO a
inRunAt world = inRunWith world []

-- | 'inRunAt', the run started with these options too.
inRunWith ::
    IORef World -> [Text] -> FilePath -> FilePath -> (Text -> IO a) -> IO a
inRunWith world options top dir calls = do
    addWorktree world top
    atWorktree world top
    done <- calls =<< startedIn world (["--notes", Text.pack dir] <> options)
    done <$ atWorktree world "/work"

-- | The agent of the run 'inOtherRun' started runs this in its session, @s2@.
byOthersAgent :: IORef World -> [Text] -> IO [Text]
byOthersAgent world argv =
    byOthersSession world "/other" (called world argv)

-- | These calls at this worktree in session @s2@; later calls run at @/work@ in the session exported before.
byOthersSession :: IORef World -> FilePath -> IO a -> IO a
byOthersSession world = bySession world "s2"

-- | 'byOthersSession', in this session.
bySession :: IORef World -> String -> FilePath -> IO a -> IO a
bySession world session top calls = do
    before' <- (Map.!? "STATE_SESSION") . (.env) <$> readIORef world
    atWorktree world top
    exported world "STATE_SESSION" session
    done <- calls
    modifyIORef' world $ \w -> w {env = Map.alter (const before') "STATE_SESSION" w.env}
    done <$ atWorktree world "/work"

-- | The run of this worktree hands 'prUrl' over and finishes.
handsOver :: IORef World -> IO ()
handsOver world = do
    readied world
    succeeds world ["record", "gaps.done"]

-- | The run of this worktree has 'prUrl' ready.
readied :: IORef World -> IO ()
readied world = readiedWith world prUrl

-- | The run of this worktree has the PR at this URL ready.
readiedWith :: IORef World -> Text -> IO ()
readiedWith world url =
    for_
        [ ["record", "fuel.set", "max"]
        , ["override", "ready", "to", "hand", "over"]
        , ["record", "ready.done", url]
        ]
        (succeeds world)

-- | Runs started from now on name this remote's repository.
withOrigin :: IORef World -> Text -> IO ()
withOrigin world url = modifyIORef' world (\w -> w {origin = Just url})

-- | The notes of the run 'inOtherRun' starts.
otherNotes :: FilePath
otherNotes = "/other-notes"

{- | A gap of this source and text recorded in the run of these notes: its
@run:seq@ and what @state@ printed.
-}
filedGap :: IORef World -> FilePath -> Text -> Text -> IO (Text, [Text])
filedGap world dir source text = do
    out <-
        called
            world
            [ "record"
            , "gap"
            , "--source"
            , source
            , "--kind"
            , "kernel"
            , "--severity"
            , "papercut"
            , text
            ]
    rows <- logRowsIn world dir
    case reverse rows of
        row : _ -> pure (row.runId <> ":" <> Text.pack (show row.seq), out)
        [] -> fail ("no line logged in " <> dir)

-- | A harness gap with this text recorded in the run of these notes, as run:seq ('filedGap').
harnessGap :: IORef World -> FilePath -> Text -> IO Text
harnessGap world dir text = fst <$> filedGap world dir "harness" text

-- | The worktree at this top removed, as @git worktree remove@ does once its PR merged: its directory gone.
removeWorktree :: IORef World -> FilePath -> IO ()
removeWorktree world top = modifyIORef' world $ \w ->
    let disk = w.disk
     in w
            { others = filter (/= top) w.others
            , disk =
                disk {dirs = disk.dirs `Set.difference` Set.fromList [top, top </> ".git"]}
            }

-- | The worktree at this top deleted by hand, as @rm -rf@ does: its directory gone, git still recording it until a prune.
deleteWorktreeDir :: IORef World -> FilePath -> IO ()
deleteWorktreeDir world top = modifyIORef' world $ \w ->
    let disk = w.disk
        within dir = splitDirectories top `isPrefixOf` splitDirectories dir
     in w {disk = disk {dirs = Set.filter (not . within) disk.dirs}}

-- | The log of the worktree's notes' run as written, decoded row by row; it must read.
logged :: IORef World -> IO [Envelope]
logged world = loggedIn world notes

-- | The log of the run started in these notes as written, decoded row by row; it must read.
loggedIn :: IORef World -> FilePath -> IO [Envelope]
loggedIn world dir =
    either doesNotRead pure . traverse envelopeOf . zip [1 ..]
        =<< logRowsIn world dir
  where
    envelopeOf (n, row) = case decodeRow shipped row of
        Known e -> Right e
        other -> Left (n :: Int, other)
    doesNotRead (n, why) =
        []
            <$ expectationFailure
                ("the log's row " <> show n <> " does not read: " <> show why)

-- | The events 'logged' gives, in order.
eventsOf :: IORef World -> IO [Event]
eventsOf world = map (.event) <$> logged world

-- | The id of the worktree's notes' run.
runOf :: IORef World -> IO Text
runOf world =
    logged world >>= \case
        first : _ -> pure (runIdText first.run)
        [] -> "" <$ expectationFailure "no run logged"

-- | The run id this text is.
parsedRunId :: Text -> IO RunId
parsedRunId text = maybe (fail ("no run id: " <> show text)) pure (parseRunId text)

loggedEvents :: IORef World -> IO [Text]
loggedEvents world = loggedEventsIn world notes

-- | What this gives, the run's log holding the same events after it as before.
loggingNothing :: (HasCallStack) => IORef World -> IO a -> IO a
loggingNothing world act = do
    before' <- loggedEvents world
    done <- act
    loggedEvents world `shouldReturn` before'
    pure done

-- | The event types of the log of the run started in these notes.
loggedEventsIn :: IORef World -> FilePath -> IO [Text]
loggedEventsIn world dir = map (eventType . (.event)) <$> loggedIn world dir

-- | Each review source among these events, in order: its kind, origin and body; a diff index shows none.
reviewSources :: [Event] -> [(Text, Log.SourceOrigin, Text)]
reviewSources events =
    [ (Log.sourceKindText (Log.sourceKind source), origin, bodyOf source)
    | OfReview (ReviewGathered origin source) <- events
    ]
  where
    bodyOf = \case
        Log.Body _ text -> text
        Log.Conversation c -> Conversation.render c
        Log.Description _ _ text -> text
        Log.DiffIndex _ -> ""

prUrl :: Text
prUrl = "https://github.com/o/r/pull/1"

-- | What @gh pr view@ prints for the branch's PR into @main@.
draftPr :: Readiness -> PrView
draftPr = prOn "main"

-- | What @gh pr view@ prints for the branch's PR into this base, at @main@'s first commit.
prOn :: Text -> Readiness -> PrView
prOn base =
    printedPr
        . PullRequest (DraftPr (Url prUrl) (Branch base) (Branch "feat")) (headOf 0)

-- | GitHub holding the PR at 'prUrl', origin both its commits, and ctx their diff, 'prDiff'.
onGitHub :: World -> World
onGitHub w =
    w
        { graphql = [(gatherQuery (PrAddress repo 1), prReplyWith [])]
        , origin = Just "https://github.com/o/r"
        , originShas = [prBase]
        , originPulls = [(1, prHead)]
        , ctxDiffs = [((Branch hexBase, prHead), prDiff)]
        }
  where
    repo = fromMaybe (error "a repo") (parseRepo "o/r")

-- | ctx's folder for a diff of no file, under one rule file, with no earlier commit.
prDiff :: CtxDiff
prDiff = CtxDiff (DiffFolder "" "" "" "") "CLAUDE.md\n" ""

-- | GitHub's Gather reply for the PR at 'prUrl': its title, body and refs, these reviews, no issue or thread.
prReplyWith :: [Value] -> Value
prReplyWith = prReplyOf "Fixes the parser."

-- | 'prReplyWith', with this body.
prReplyOf :: Text -> [Value] -> Value
prReplyOf body reviews =
    object
        [ "data"
            .= object
                [ "repository"
                    .= object
                        [ "nameWithOwner" .= ("o/r" :: Text)
                        , "pullRequest"
                            .= object
                                [ "title" .= ("Parse the config" :: Text)
                                , "viewerDidAuthor" .= False
                                , "author" .= object ["login" .= ("dev" :: Text)]
                                , "authorAssociation" .= ("MEMBER" :: Text)
                                , "createdAt" .= ("2026-01-01T00:00:00Z" :: Text)
                                , "body" .= body
                                , "baseRefOid" .= hexBase
                                , "headRefOid" .= hexHead
                                , "comments" .= none
                                , "closingIssuesReferences" .= none
                                , "reviews" .= object ["totalCount" .= length reviews, "nodes" .= reviews]
                                , "reviewThreads" .= none
                                ]
                        ]
                ]
        ]
  where
    none = object ["totalCount" .= (0 :: Int), "nodes" .= ([] :: [Value])]

hexBase, hexHead :: Text
hexBase = Text.replicate 40 "a"
hexHead = "0123456789abcdef0123456789abcdef01234567"

prBase :: Sha
prBase = Sha hexBase

-- | The PR's head commit.
prHead :: Sha
prHead = Sha hexHead

-- | @git diff --numstat@ of the PR's head against its base: a binary file and a lockfile change no line.
prNumstat :: Text
prNumstat = "12\t3\tsrc/Config.hs\n-\t-\tlogo.png\n40\t40\tflake.lock\n"

tracking :: IORef World -> (Tracker -> Tracker) -> IO ()
tracking world change = modifyIORef' world (\w -> w {tracker = change w.tracker})

trackerNow :: IORef World -> IO Tracker
trackerNow world = (.tracker) <$> readIORef world

-- | Edit the log of the worktree's notes' run by hand, row by row, as a store's rows are.
editLog :: IORef World -> ([EventRow] -> [EventRow]) -> IO ()
editLog world = editLogIn world notes

-- | Edit the log of the run started in these notes by hand, row by row.
editLogIn :: IORef World -> FilePath -> ([EventRow] -> [EventRow]) -> IO ()
editLogIn world dir edit = modifyIORef' world $ \w ->
    w
        { runs =
            maybe
                (withAccess Writable w.runs)
                (\found -> editRows (runIdText found) edit w.runs)
                (runIn w dir)
        }

{- | The rows and one more after them that this kernel does not read, as
another kernel could write it: an event type it does not know.
-}
appendUnread :: [EventRow] -> [EventRow]
appendUnread rows =
    rows
        <> [ lastRow {Row.seq = lastRow.seq + 1, Row.eventType = unknownType, payload = "{}"}
           | Just (_, lastRow) <- [unsnoc rows]
           ]

{- | The rows and a @span_started@ of this role after them, as the spawn hook
logs one: no command writes it.
-}
appendSpan :: Text -> [EventRow] -> [EventRow]
appendSpan role =
    appendEvent
        ( OfEngine
            ( SpanStarted
                ( SpanStart
                    (AgentRole role)
                    (AgentRole role)
                    (Harness "claude-code")
                    ("brief of " <> role)
                    Nothing
                    Nothing
                    Nothing
                    NoRepo
                    Fresh
                )
            )
        )

-- | The rows and this event after them, as a hook or an older kernel logs it.
appendEvent :: Event -> [EventRow] -> [EventRow]
appendEvent = appendEventAfter 0

{- | The run of these notes closed by chief, as a sweep of its dead runs logs it:
the end of the session that leads it, then chief's stop.
-}
closedByChiefIn :: IORef World -> FilePath -> IO ()
closedByChiefIn world dir = editLogIn world dir $ \rows ->
    ( appendedIn
        (Just (SessionId "s1"))
        (OfEngine (Stopped (Stop ClosedByChief "its session is gone")))
        . appendedIn (leaderIn rows) (Observed (SessionEnded EndedByChiefsClose Nothing))
    )
        rows
  where
    leaderIn rows =
        leaderOf =<< nonEmpty [e | Known e <- map (decodeRow shipped) rows]
    appendedIn session event = appendLine (\e -> e {session, event})

-- | 'appendEvent', this long after the last row.
appendEventAfter :: NominalDiffTime -> Event -> [EventRow] -> [EventRow]
appendEventAfter after event = appendLine (\e -> e {ts = addUTCTime after e.ts, event})

-- | The rows and one more after them: the last, changed so, as the CLI logs it.
appendLine :: (Envelope -> Envelope) -> [EventRow] -> [EventRow]
appendLine change rows =
    rows
        <> [ eventRow (change e) {source = Cli, seq = e.seq + 1}
           | Just (_, lastRow) <- [unsnoc rows]
           , Known e <- [decodeRow shipped lastRow]
           ]

-- | The rows, each gathered diff with no head commit: as a kernel before the head was logged wrote them.
forgetReviewedHead :: [EventRow] -> [EventRow]
forgetReviewedHead = editSources $ \case
    Log.DiffIndex diff -> Just (Log.DiffIndex diff {Log.headSha = Nothing})
    _ -> Nothing

-- | The rows, the gathered conversation this one: as a gather of a PR with it would log.
gatheredConversation :: Conversation.Conversation -> [EventRow] -> [EventRow]
gatheredConversation conversation = editSources $ \source ->
    if Log.sourceKind source == Log.BodyOf Log.EarlierThreads
        then Just (Log.Conversation conversation)
        else Nothing

-- | The rows, each review source gathered changed so; one with no change keeps its row as written.
editSources :: (Log.Source -> Maybe Log.Source) -> [EventRow] -> [EventRow]
editSources edit = map $ \row -> case decodeRow shipped row of
    Known e
        | OfReview (ReviewGathered origin source) <- e.event
        , Just edited <- edit source ->
            eventRow e {event = OfReview (ReviewGathered origin edited)}
    _ -> row

-- | The rows less those 'appendUnread' added.
lessUnread :: [EventRow] -> [EventRow]
lessUnread = filter ((/= unknownType) . (.eventType))

unknownType :: Text
unknownType = "no_such_event"

-- | The run's first row alone, of payload version 2, as a newer kernel could write it.
newerStart :: [EventRow] -> [EventRow]
newerStart rows = [row {Row.schemaVersion = 2} | row <- take 1 rows]

-- | The log of the worktree's notes' run as the rows the store holds.
logRows :: IORef World -> IO [EventRow]
logRows world = logRowsIn world notes

logRowsIn :: IORef World -> FilePath -> IO [EventRow]
logRowsIn world dir =
    ( \w ->
        maybe
            []
            (\found -> fromMaybe [] (lookup (runIdText found) (rowsOf w.runs)))
            (runIn w dir)
    )
        <$> readIORef world

-- | The run whose first row starts it in these notes.
runIn :: World -> FilePath -> Maybe RunId
runIn w dir =
    listToMaybe
        [ found
        | (_, first : _) <- rowsOf w.runs
        , Known Envelope {run = found, event = OfEngine (Started start)} <-
            [decodeRow shipped first]
        , start.notes == dir
        ]

-- | The run store takes no write from now on, as on a disk failure; it still reads.
storeDown :: IORef World -> IO ()
storeDown world = modifyIORef' world (\w -> w {runs = withAccess ReadOnly w.runs})

-- | The run store takes no write to the run started in these notes; every other write lands.
storeDownFor :: IORef World -> FilePath -> IO ()
storeDownFor world dir = modifyIORef' world $ \w ->
    w
        { runs =
            maybe
                w.runs
                (\found -> withAccess (ReadOnlyFor (runIdText found)) w.runs)
                (runIn w dir)
        }

-- | A file's bytes as written, if it exists.
fileBytes :: IORef World -> FilePath -> IO (Maybe ByteString)
fileBytes world path = Map.lookup path . (.disk.files) <$> readIORef world

{- | The neutral hook event of the lead's (a @Null@ agent) or a subagent's
Claude Code session in the worktree, its transcript 'transcriptFile',
launched where the hook fires.
-}
hookEvent :: Value -> [Pair] -> LBS.ByteString
hookEvent = hookEventIn "/work"

hookEventIn :: FilePath -> Value -> [Pair] -> LBS.ByteString
hookEventIn cwd agent fields =
    encode
        ( object
            ( [ "session" .= String "s1"
              , "cwd" .= cwd
              , "agent" .= agent
              , "lead_role" .= Null
              , "harness" .= String "claude-code"
              , "transcript_path" .= transcriptFile
              , "launch_dir" .= cwd
              ]
                <> fields
            )
        )

-- | The @context@ of the reply printed, if any.
contextOf :: Ran -> Maybe Text
contextOf = replyField "context"

-- | The reason of the deny printed, if the hook denied the call.
denialOf :: Ran -> Maybe Text
denialOf said = case replyField "decision" said of
    Just "deny" -> replyField "reason" said
    _ -> Nothing

replyField :: Text -> Ran -> Maybe Text
replyField key said = case decodeStrictText (Text.concat said.out) of
    Just (Object reply) | Just (String value) <- KeyMap.lookup (fromText key) reply -> Just value
    _ -> Nothing

-- | A hook event as another session of the harness, by its id, sends it.
asSession :: Text -> LBS.ByteString -> LBS.ByteString
asSession session = editedEvent (KeyMap.insert "session" (String session))

-- | A hook event with its top-level fields edited.
editedEvent :: (Object -> Object) -> LBS.ByteString -> LBS.ByteString
editedEvent edit event = case decode event of
    Just (Object fields) -> encode (Object (edit fields))
    Just other -> error ("a test's hook event is no object: " <> show other)
    Nothing -> error "a test's hook event is no JSON"

-- | A hook event as this agent ('subagentOf') sends it.
byAgent :: Value -> LBS.ByteString -> LBS.ByteString
byAgent = editedEvent . KeyMap.insert "agent"

-- | A run started here and bound to session @s1@, whose shell names it as the SessionStart hook exports it; its id.
boundRun :: IORef World -> IO Text
boundRun world = do
    leadStarted world ["--notes", "/notes"]
    sessionExported world
    runOf world

-- | The lead's session bound to the run its @state init@ with these arguments starts.
leadStarted :: IORef World -> [Text] -> IO ()
leadStarted world arguments = do
    started <- called world ("init" : arguments)
    hookSucceeds world "bind" . leadInitRan . Text.unlines $ started

-- | The run taken over by @state init --resume@ in this session, by its lead ('Null') or this subagent.
takenOverBy :: IORef World -> Text -> Value -> Text -> IO ()
takenOverBy world session agent run' = do
    printed <- called world ["init", "--resume", run']
    hookSucceeds world "bind" . asSession session . initRanBy agent $
        Text.unlines printed

{- | A top 10x at its fan-out over a 10x task, that task's 10x child at its
own fan-out, and an engineer grandchild under it, each in its own worktree;
later calls run in the grandchild's. The three runs' ids, top first.
-}
threeLevels :: IORef World -> IO (Text, Text, Text)
threeLevels world = do
    top <- tenXAtFanOutOf world [(plainTask "t1" []) {Task.flow = TenXFlow}]
    atWorktree world midWorktree
    mid <-
        startedIn world ["--notes", Text.pack midNotes, "--parent", top, "--task", "t1"]
    traverse_ (succeeds world) (breakdownArgs [plainTask "t1" []])
    atWorktree world grandWorktree
    grand <-
        startedIn
            world
            ["--notes", Text.pack grandNotes, "--parent", mid, "--task", "t1"]
    pure (top, mid, grand)

{- | A 10x run at no fan-out, an engineer its direct child, and an engineer
that one's direct child, each in its own worktree; later calls run in the
grandchild's. Their ids, top first.
-}
directLevels :: IORef World -> IO (Text, Text, Text)
directLevels world = do
    top <- startedIn world ["--flow", "10x"]
    atWorktree world midWorktree
    mid <- startedIn world ["--notes", Text.pack midNotes, "--parent", top]
    atWorktree world grandWorktree
    grand <- startedIn world ["--notes", Text.pack grandNotes, "--parent", mid]
    pure (top, mid, grand)

{- | The grandchild asks a Design question, the middle run forwards it, and
the top forwards it to the user; later calls run in the top's worktree.
Its qid.
-}
climbed :: IORef World -> IO Text
climbed world = do
    qid <- forwardedByMid world
    succeeds world ["forward", qid]
    pure qid

{- | The grandchild asks a Design question and the middle
run forwards it; later calls run in the top's worktree. Its qid.
-}
forwardedByMid :: IORef World -> IO Text
forwardedByMid world = do
    qid <- askedQId world ["--kind", "Design", "which", "store?"]
    atWorktree world midWorktree
    succeeds world ["forward", qid]
    atWorktree world "/work"
    pure qid

midNotes, grandNotes, midWorktree, grandWorktree :: FilePath
midNotes = "/mid"
grandNotes = "/grand"
midWorktree = "/mid-work"
grandWorktree = "/grand-work"

{- | Session @s2@ takes the run over as the program reads the clock: after its
unlocked read of the run, before its lock.
-}
takenOverFirst ::
    (Clock :> es, RunLog.Log :> es) => RunId -> Eff es a -> Eff es a
takenOverFirst run' = interceptingClock $ \below -> \case
    Now -> takenOver "s2" run' *> below Now
    other -> below other

-- | This session takes the run over inside another program: its last bind again, for this session.
takenOver :: (RunLog.Log :> es) => Text -> RunId -> Eff es ()
takenOver session = boundAgain (\bound -> bound {session = Just (SessionId session)})

-- | The session that leads the run resumes it then, inside another program.
resumedAt :: (RunLog.Log :> es) => UTCTime -> RunId -> Eff es ()
resumedAt at = boundAgain (\bound -> bound {ts = at})

-- | The run moves to this worktree inside another program.
movedTo :: (RunLog.Log :> es) => FilePath -> RunId -> Eff es ()
movedTo top =
    boundAgain
        (\bound -> bound {event = OfEngine (WorktreeMoved (absolutePath top) Nothing)})

-- | The program, this done first each time it asks git so: after its unlocked reads, before its lock.
asGitIsAsked ::
    (Git :> es) =>
    (forall m b. Git m b -> Bool) -> Eff es () -> Eff es a -> Eff es a
asGitIsAsked asked act = interceptingGit $ \below call ->
    Monad.when (asked call) act *> below call

-- | The run's last bind again, changed so.
boundAgain :: (RunLog.Log :> es) => (Envelope -> Envelope) -> RunId -> Eff es ()
boundAgain change run' = RunLog.locked run' ((,()) . foldMap bindOf)
  where
    bindOf before' =
        [ (change bound) {seq = lastOne.seq + 1, source = Cli}
        | Just (_, lastOne) <- [unsnoc before'.events]
        , Just (_, bound) <-
            [ unsnoc [e | e@Envelope {event = OfEngine (SessionStarted _)} <- before'.events]
            ]
        ]

-- | The lead's shell names its session @s1@, as the SessionStart hook exports it.
sessionExported :: IORef World -> IO ()
sessionExported world = exported world "STATE_SESSION" "s1"

-- | An environment variable the commands and hooks the test runs next see.
exported :: IORef World -> String -> String -> IO ()
exported world name value = modifyIORef' world (\w -> w {env = Map.insert name value w.env})

-- | A launch logged by chief under this title, of session @s9@.
launchOf :: Text -> [Text]
launchOf title =
    [ "chief"
    , "launched"
    , "--repo"
    , "acme/widget"
    , "--worktree"
    , "/wt/a"
    , "--branch"
    , "feat-a"
    , "--title"
    , title
    , "--session"
    , "s9"
    ]

-- | These arguments with this option's value replaced.
replacing :: Text -> Text -> [Text] -> [Text]
replacing option value argv = case break (== option) argv of
    (kept, _ : _ : rest) -> kept <> [option, value] <> rest
    _ -> argv

-- | The lead's context past its warn limit alone: the run drains.
drained :: IORef World -> IO ()
drained world = do
    limited world
    hookSucceeds world "context" (contextAt 90 150)

-- | A context handover with this summary, its next step "go on", its index not yet reviewed.
unreviewedHandover :: Text -> [Text]
unreviewedHandover summary =
    ["handover", "--reason", "context", "--summary", summary, "--next", "go on"]

-- | 'unreviewedHandover', its list reviewed.
reviewedHandover :: Text -> [Text]
reviewedHandover summary = unreviewedHandover summary <> ["--reviewed"]

-- | A handover the user asked for, its next step "go on".
userHandover :: [Text]
userHandover = ["handover", "--reason", "user", "--summary", "s", "--next", "go on"]

-- | What a launcher asks before it starts a successor.
relaySuccessor :: [Text]
relaySuccessor =
    [ "relay"
    , "successor"
    , "--tmux-session"
    , "run-1"
    , "--platform"
    , "linux"
    ]

-- | The relay's own worktree of the run, in the repo at @/work@.
relayDir :: Text -> Text
relayDir run' = "/work/.claude/worktrees/relay-" <> run'

-- | Test-sized limits for every caller: hand over from 100 tokens, the hard stop at 200.
limited :: IORef World -> IO ()
limited world = limitedAt world 100 200

-- | These limits for every caller: hand over from the first, the hard stop at the second.
limitedAt :: IORef World -> Natural -> Natural -> IO ()
limitedAt world warn stop = limitedByFlow world warn stop []

-- | 'limitedAt', but for the top-level session of each flow named here: its own limits, warn then stop.
limitedByFlow ::
    IORef World -> Natural -> Natural -> [(Key, (Natural, Natural))] -> IO ()
limitedByFlow world warn stop flows = do
    putBytes
        world
        limitsFile
        ( LBS.toStrict
            ( encode
                ( object
                    [ "main" .= own
                    , "roles" .= object []
                    , "flows" .= object [flow .= uncurry limits row | (flow, row) <- flows]
                    , "other" .= own
                    ]
                )
            )
        )
    exported world "AGENT_CONTEXT_LIMITS" limitsFile
  where
    own = limits warn stop
    limits :: Natural -> Natural -> Value
    limits from final = object ["warn" .= from, "stop" .= final]
    limitsFile = "/etc/context.json"

-- | The lead's tool call done, its context grown from these tokens to these.
contextAt :: Natural -> Natural -> LBS.ByteString
contextAt = calledAt Null "read" (object ["file_path" .= String "/work/a.hs"])

-- | This agent's call of this tool with this input done, its context grown from these tokens to these.
calledAt :: Value -> Text -> Value -> Natural -> Natural -> LBS.ByteString
calledAt agent tool input previous tokens =
    hookEvent
        agent
        [ "event" .= String "afterTool"
        , "tool" .= tool
        , "call" .= Null
        , "input" .= input
        , "output" .= object []
        , "context" .= object ["tokens" .= tokens, "previous" .= previous]
        ]

sessionStart :: LBS.ByteString
sessionStart = sessionStartIn "/work"

-- | The lead's fresh Claude Code session starting in this directory, its transcript 'transcriptFile'.
sessionStartIn :: FilePath -> LBS.ByteString
sessionStartIn cwd =
    hookEventIn
        cwd
        Null
        [ "event" .= String "sessionStart"
        , "source" .= String "startup"
        , "request_model" .= Null
        ]

transcriptFile :: FilePath
transcriptFile = "/home/u/.claude/projects/p/s1.jsonl"

-- | A subagent of this role hands back @READY@.
handedBack :: Text -> LBS.ByteString
handedBack role = handedBackBy role "a1" "READY\nDone.\n"

-- | A subagent of this role and id hands back this report.
handedBackBy :: Text -> Text -> Text -> LBS.ByteString
handedBackBy role agent report =
    hookEvent
        (subagentOf role agent)
        [ "event" .= String "beforeTool"
        , "tool" .= String "handback"
        , "call" .= Null
        , "input" .= object ["message" .= report]
        , "history" .= ([] :: [Text])
        ]

-- | The lead spawns a subagent @a1@ of this role.
spawned :: Text -> LBS.ByteString
spawned role = spawnedAs role "a1"

-- | The lead spawns a subagent of this role that will be this agent, by the call 'spawnCall' names.
spawnedAs :: Text -> Text -> LBS.ByteString
spawnedAs role agent = spawnedWith role agent (workPrompt role)

-- | The prompt of a spawn whose words no test reads.
workPrompt :: Text -> Text
workPrompt role = "Work as the " <> role <> "."

-- | The lead spawns implementer @a1@ with its brief for this slice at v1, as @state brief@ prints it.
spawnedSlice :: Text -> LBS.ByteString
spawnedSlice slice = spawnedSliceBy slice "a1"

-- | The lead spawns an implementer of this id with its brief for this slice at v1.
spawnedSliceBy :: Text -> Text -> LBS.ByteString
spawnedSliceBy slice agent = spawnedWith "implementer" agent (slicePrompt slice)

-- | An implementer's brief for this slice at v1, as @state brief@ prints it.
slicePrompt :: Text -> Text
slicePrompt slice =
    "Slice: "
        <> slice
        <> "\nBrief: v1\nHand back with the line `Brief: v1`.\n\nBuild it.\n"

-- | The lead spawns a subagent of this role and id with this prompt.
spawnedWith :: Text -> Text -> Text -> LBS.ByteString
spawnedWith role agent prompt =
    hookEvent
        Null
        [ "event" .= String "beforeTool"
        , "tool" .= String "delegate"
        , "call" .= spawnCall agent
        , "input" .= object ["subagent_type" .= role, "prompt" .= prompt]
        , "history" .= ([] :: [Text])
        ]

{- | The lead's spawn as its harness starts it: by the harness's spawner
tool where it names one (@STATE_SPAWNER@), which starts every spawn of a
strict run then, else by the lead's own call.
-}
harnessSpawn :: IORef World -> LBS.ByteString -> IO Ran
harnessSpawn world event = do
    named <- Map.member "STATE_SPAWNER" . (.env) <$> readIORef world
    hook world "spawn" (if named then bySpawner event else event)

-- | A spawn as the harness's spawner tool sends it: the event names the spawner its origin.
bySpawner :: LBS.ByteString -> LBS.ByteString
bySpawner = editedEvent (KeyMap.insert "origin" (String "spawner"))

-- | A call a hook before this one denied, as the dispatcher tells each later hook.
deniedEarlier :: LBS.ByteString -> LBS.ByteString
deniedEarlier = editedEvent (KeyMap.insert "denied" (Bool True))

{- | The tool call that spawns this agent: its spawn and its result share it.
Named by the agent, which the harness tells only in the result, so a test
pairs the two.
-}
spawnCall :: Text -> Text
spawnCall agent = "toolu_" <> agent

-- | A subagent @a1@ of this role starting in the worktree.
agentStarted :: Text -> LBS.ByteString
agentStarted role = agentStartedAs role "a1"

-- | A subagent of this role and id starts.
agentStartedAs :: Text -> Text -> LBS.ByteString
agentStartedAs role agent =
    hookEvent
        (subagentOf role agent)
        ["event" .= String "agentStart"]

-- | A subagent's event naming its prompt, as the Claude adapter reads it from the agent's transcript.
withPrompt :: Text -> LBS.ByteString -> LBS.ByteString
withPrompt prompt =
    editedEvent
        ( \fields -> KeyMap.insert "agent" (prompted (KeyMap.lookup "agent" fields)) fields
        )
  where
    prompted = \case
        Just (Object agent) -> Object (KeyMap.insert "prompt" (String prompt) agent)
        other -> error ("a test's hook event names no agent object: " <> show other)

-- | A subagent of this role and id, as a hook event names its agent.
subagentOf :: Text -> Text -> Value
subagentOf role agent = object ["id" .= agent, "role" .= role]

-- | The lead about to edit a file in the worktree.
editCall :: LBS.ByteString
editCall =
    hookEvent
        Null
        [ "event" .= String "beforeTool"
        , "tool" .= String "edit"
        , "call" .= Null
        , "input" .= object ["file_path" .= String "/work/a.hs"]
        , "history" .= ([] :: [Text])
        ]

-- | The lead about to run this shell command in the worktree.
stateCall :: Text -> LBS.ByteString
stateCall = stateCallFrom Null

-- | This agent (the lead: 'Null') about to run this shell command in the worktree.
stateCallFrom :: Value -> Text -> LBS.ByteString
stateCallFrom agent command =
    hookEvent
        agent
        [ "event" .= String "beforeTool"
        , "tool" .= String "shell"
        , "call" .= Null
        , "input" .= object ["command" .= command]
        , "history" .= ([] :: [Text])
        ]

-- | The lead's spawn of a subagent @a1@ of this role, done: its result names the agent.
spawnResult :: Text -> LBS.ByteString
spawnResult role = spawnResultOf role "a1"

-- | The lead's spawn of a subagent of this role and id, done.
spawnResultOf :: Text -> Text -> LBS.ByteString
spawnResultOf = spawnResultFrom Null

-- | A subagent of this role and id spawning one of that role and id, done.
spawnResultBy :: Text -> Text -> Text -> Text -> LBS.ByteString
spawnResultBy spawnerRole spawner = spawnResultFrom (subagentOf spawnerRole spawner)

spawnResultFrom :: Value -> Text -> Text -> LBS.ByteString
spawnResultFrom spawner role agent =
    hookEvent
        spawner
        [ "event" .= String "afterTool"
        , "tool" .= String "delegate"
        , "call" .= spawnCall agent
        , "input" .= object ["subagent_type" .= role]
        , "output"
            .= object
                ["status" .= String "completed", "agentId" .= String agent, "agentType" .= role]
        , "context" .= Null
        ]

-- | A subagent of this role and id ran @state init@, which printed this.
initRan :: Text -> Text -> Text -> LBS.ByteString
initRan role agent = initRanBy (subagentOf role agent)

-- | The lead ran @state init@, which printed this.
leadInitRan :: Text -> LBS.ByteString
leadInitRan = initRanBy Null

-- | The lead, its session launched in this directory, ran @state init@ there, which printed this.
leadInitRanIn :: FilePath -> Text -> LBS.ByteString
leadInitRanIn cwd = initRanIn cwd Null

-- | The lines of @state init@ that name the run it started.
initPrinted :: Text -> Text
initPrinted run' = "started " <> run' <> "\nrun " <> run' <> "\n"

initRanBy :: Value -> Text -> LBS.ByteString
initRanBy = initRanIn "/work"

initRanIn :: FilePath -> Value -> Text -> LBS.ByteString
initRanIn cwd agent stdout =
    hookEventIn
        cwd
        agent
        [ "event" .= String "afterTool"
        , "tool" .= String "shell"
        , "call" .= Null
        , "input" .= object ["command" .= String "state init"]
        , "output" .= object ["stdout" .= stdout, "stderr" .= String ""]
        , "context" .= Null
        ]

-- | The lead typing @/<skill>@, with these words after it when the harness gives them.
typedSkill :: Text -> Maybe Text -> LBS.ByteString
typedSkill skill args =
    hookEvent
        Null
        ["event" .= String "promptExpansion", "skill" .= skill, "args" .= args]

-- | A subagent of this role and id stops, these agents running in the session.
agentStop :: Text -> Text -> [Text] -> LBS.ByteString
agentStop role agent = agentStopAnsweredBy role agent Null

-- | 'agentStop', answered by this model (@Null@: unknown).
agentStopAnsweredBy :: Text -> Text -> Value -> [Text] -> LBS.ByteString
agentStopAnsweredBy role agent model = stopOf (subagentOf role agent) model Null

-- | 'agentStop', none running, its agent leaving this closing message.
agentStopSaying :: Text -> Text -> Text -> LBS.ByteString
agentStopSaying role agent message = stopOf (subagentOf role agent) Null (String message) []

-- | 'agentStop', none running, its agent reporting these requests.
agentStopRequesting :: Text -> Text -> [Value] -> LBS.ByteString
agentStopRequesting role agent requests =
    hookEvent
        (subagentOf role agent)
        (("requests" .= requests) : stopFields Null Null [])

-- | The lead stops, these agents running in the session.
leadStop :: [Text] -> LBS.ByteString
leadStop = stopOf Null Null Null

stopOf :: Value -> Value -> Value -> [Text] -> LBS.ByteString
stopOf agent model message running =
    hookEvent agent (stopFields model message running)

stopFields :: Value -> Value -> [Text] -> [Pair]
stopFields model message running =
    [ "event" .= String "agentStop"
    , "running" .= running
    , "response_model" .= model
    , "final_message" .= message
    , "waits" .= ([] :: [Value])
    ]

-- | The lead's call stopping the agent of this id, done.
stopCall :: Text -> LBS.ByteString
stopCall agent =
    hookEvent
        Null
        [ "event" .= String "afterTool"
        , "tool" .= String "stopAgent"
        , "call" .= Null
        , "input" .= object ["task_id" .= agent]
        , "output" .= object ["message" .= String "stopped"]
        , "context" .= Null
        ]

-- | The lead's message to a session at this address, by this call, taken there.
sentTo :: Text -> Text -> Text -> LBS.ByteString
sentTo toolCall address = hookEvent Null . sentFields toolCall address

-- | A message to a session at this address, by this call, taken there.
sentFields :: Text -> Text -> Text -> [Pair]
sentFields toolCall address message =
    [ "event" .= String "afterTool"
    , "tool" .= String "continueAgent"
    , "call" .= toolCall
    , "input" .= object ["to" .= address, "message" .= message]
    , "output" .= acceptedSend
    , "context" .= Null
    ]

-- | What Claude Code's SendMessage gives back once another session took the message.
acceptedSend :: Value
acceptedSend =
    object
        [ "success" .= True
        , "message" .= String "Message sent to the session"
        , "display" .= String "Sent"
        , "msg_id" .= String "m1"
        ]

-- | What a scenario does between two @state next@ calls.
data Act
    = Record [Text]
    | -- | A role's hand-back on stdin, given the worktree's HEAD.
      Handback Text (Text -> Text)
    | -- | A commit of one changed line.
      Commit
    | -- | The draft PR GitHub reports from now on: @next@ records @draft.done@ from it.
      OpenPr
    | Override Text
    | -- | The lead writes its plan to the notes dir and records @plan.done@.
      Planned
    | -- | @state slice@ with these arguments.
      Slicing [Text]
    | -- | This slice's implementer's hand-back on stdin, given the worktree's HEAD.
      SliceHandback Text (Text -> Text)
    | -- | This fix slice's fixer's hand-back on stdin, given the worktree's HEAD.
      FixerHandback Text (Text -> Text)
    | -- | The lead merged this slice's branch: @state slice merged@ at the worktree's HEAD.
      Merged Text
    | -- | The lead merged every fix slice: @state record fix.done@ at the worktree's HEAD.
      FixJoined
    | {- | A child review run of the run, with no hook: its requirement
      groups, the findings it keeps, then its triage's other arguments
      ('childReview').
      -}
      ChildReview [Text] Int [Text]

{- | Starts the run, then each act and a @state next@ after it, every call
exiting 0. The @recorded@ lines they print, without their sequence numbers.
-}
drive :: IORef World -> [Act] -> IO [Text]
drive world acts = recorded . concat <$> driveOut world acts

-- | As 'drive', each call's whole output: the first @next@'s, then each act's with its @next@.
driveOut :: IORef World -> [Act] -> IO [[Text]]
driveOut world acts = do
    _ <- startedRun world
    first <- called world ["next"]
    (first :) <$> driveOn world acts

-- | As 'driveOut' on the run started already: each act's whole output with its @next@.
driveOn :: IORef World -> [Act] -> IO [[Text]]
driveOn world = traverse (\act -> (<>) <$> perform act <*> next)
  where
    next = called world ["next"]
    perform = \case
        Record argv -> called world ("record" : argv)
        Handback role report -> handsBack report [role]
        Commit -> [] <$ modifyIORef' world (\w -> w {commits = w.commits + 1})
        OpenPr -> [] <$ modifyIORef' world (\w -> w {pr = draftPr IsDraft})
        Override to -> called world ["override", to, "the", "test", "starts", "here"]
        Planned -> do
            putFile world plan "the plan"
            called world ["record", "plan.done", Text.pack plan]
        Slicing argv -> called world ("slice" : argv)
        SliceHandback slice report -> handsBack report ["implementer", "--slice", slice]
        FixerHandback slice report -> handsBack report ["fixer", "--slice", slice]
        Merged slice -> do
            sha <- headSha
            called world ["slice", "merged", slice, sha]
        FixJoined -> do
            sha <- headSha
            called world ["record", "fix.done", sha]
        ChildReview groups kept judgement -> do
            parent <- runOf world
            [] <$ childReview world parent groups kept judgement
    plan = notes </> "plan.md"
    handsBack report argv = do
        sha <- headSha
        succeeded =<< stateIn world (encodeUtf8 (report sha)) ("handback" : argv)
    headSha = do
        Sha sha <- headOf . (.commits) <$> readIORef world
        pure sha

-- | The @recorded <seq> <event> -> <state>@ lines of an output, without their sequence numbers.
recorded :: [Text] -> [Text]
recorded = foldMap $ \line -> case Text.words line of
    ["recorded", _, event, "->", at] -> [event <> " -> " <> at]
    _ -> []

ready, reviewed, simplified :: Text -> Text
ready _ = "READY\nDone.\n"
reviewed sha = "| # | Finding |\n|---|---|\nReviewed head: " <> sha <> "\n"
simplified sha = "READY\nSimplified: " <> sha <> "\n"

-- | Balanced, moved to the review's fork by override.
atReview :: [Act]
atReview = [Record ["fuel.set", "balanced"], Override "spawn_review"]

-- | From the start through the draft PR, a first commit on it, one slice built and merged.
toImplement :: [Act]
toImplement = atImplement <> built

-- | A Balanced run to its first Simplify of the PR.
toSimplifyPr :: [Act]
toSimplifyPr =
    Record ["fuel.set", "balanced"]
        : toImplement
            <> [ ChildReview [] 0 []
               , Record ["pick.final"]
               , Handback "pr-describer" ready
               , Handback "pr-visualizer" ready
               ]

balancedPath :: [Act]
balancedPath =
    toSimplifyPr
        <> [ Handback "pr-simplifier" simplified
           , Record ["await_ci.green"]
           , Record ["ready.done", prUrl]
           , Record ["gaps.done"]
           ]

-- | One slice drawn, its implementer sent, done and merged: from @slice@ past the slices' await.
oneSlice :: [Act]
oneSlice = drawn <> built

-- | 'oneSlice''s path, from the draft PR's done to the merge leaving the slices' await and its join by itself.
oneSliceTranscript :: [Text]
oneSliceTranscript =
    [ "draft.done -> slice"
    , "slice_added -> slice"
    , "slice.done -> implementers"
    , "slice_spawned -> implementers"
    , "slice_handed_back -> implementers"
    , "slice_merged -> skip_refactor"
    ]

-- | Slice s1 drawn and its implementer sent: from @slice@ to the slices' await.
drawn :: [Act]
drawn =
    [ Slicing ["add", "s1", "Build", "it"]
    , Record ["slice.done"]
    , Slicing ["spawned", "s1"]
    ]

-- | Slice s1's implementer done and its branch merged.
built :: [Act]
built = [SliceHandback "s1" ready, Merged "s1"]

-- | A fix slice of this id drawn at the pick, fixing these problems as @--row@ and @--unmet@ flags.
fixSlice :: Text -> [Text] -> Act
fixSlice slice problems = Slicing (["add", slice] <> problems <> ["Fix", "it"])

-- | This fix slice's fixer sent, done and merged, then the fix's join: from the fixers' await to @re_review@.
fixed :: Text -> [Act]
fixed slice =
    [Slicing ["spawned", slice], FixerHandback slice ready, Merged slice, FixJoined]

-- | From the start to the slices' await: the draft PR, a first commit, one slice drawn and its implementer sent.
atImplement :: [Act]
atImplement = toSliceStep <> drawn

-- | From the start to @slice@: the plan confirmed, the draft PR and a first commit on it.
toSliceStep :: [Act]
toSliceStep =
    [ Record ["gather.research"]
    , Record ["gather/research.spawned"]
    , Handback "researcher" ready
    ]
        <> throughDerisk
        <> [Planned]
        <> refinePasses
        <> [Record ["confirm.confirmed"], OpenPr, Commit]

-- | Each refine pass hands back, then the lead presents the plan: from @plan@'s done to @confirm@.
refinePasses :: [Act]
refinePasses =
    [ Handback "simplify-plan" ready
    , Handback "generalizer" ready
    , Handback "standards-plan" ready
    , Handback "align-plan" ready
    , Record ["present.done"]
    ]

-- | At Balanced, the gather's research picked: a researcher's spawn is recorded here.
atResearch :: [Act]
atResearch = [Record ["fuel.set", "balanced"], Record ["gather.research"]]

-- | The gather, then derisk, ended with no researcher open: each await goes on by itself to its notes, then on to @plan@.
throughDerisk :: [Act]
throughDerisk =
    [ Record ["gather.enough"]
    , Record ["gather/notes.done"]
    , Record ["derisk.enough"]
    , Record ["derisk/notes.done"]
    ]
