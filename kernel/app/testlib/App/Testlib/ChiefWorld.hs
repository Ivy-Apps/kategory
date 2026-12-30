-- | A chief and the run that handed it an approved PR, over the doubles, and GitHub as it changes.
module App.Testlib.ChiefWorld (
    heldActs,
    neverHeld,
    handedOver,
    handedOverThen,
    otherRun,
    registersPr,
    clearedTo,
    launchedOnto,
    inLaunchedRun,
    launchedS2,
    launchedSession,
    approverFile,
    approverSet,
    watchedAWhile,
    headings,
    firstAfter,
    allAfter,
    consumed,
    sawAll,
    lastVoided,
    acts,
    deeds,
    toldS2,
    ranFor,
    asksIn,
    asksTextIn,
    during,
    appendsIn,
    chiefLogs,
    roadmapLogs,
    upperOnLower,
    lowerMerged,
    lowerHead,
    inRepo,
    modeWords,
    switchedOn,
    switchedOff,
    byMode,
    answersIn,
    change,
    plan,
    onPull,
    onOpen,
    onHead,
    gitHubShowsPr,
    shownPr,
) where

import App.Effects.Log (Log (LastPosition))
import App.Effects.Log qualified as RunLog
import App.Shell qualified as Shell
import App.Shell.Program qualified as Program
import App.Testlib.Doubles.Log (interceptingLog)
import App.Testlib.World
import Control.Arrow ((&&&))
import Control.Monad (when)
import Data.Aeson (Value (Null), object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Effectful (Eff, (:>))
import Effectful.Exception (throwIO)
import Facts.Questions.Api (
    Above (TheUser),
    Asker (Itself),
    Decider,
    Kind (Pick),
    QuestionEvent (Answered, Forwarded),
 )
import Facts.Roadmap.Api (RoadmapEvent (ItemPrSet, PrSeen))
import Facts.Roadmap.Api qualified as Seen (Seen (Merged))
import Facts.Roadmap.Testlib.Fixtures (
    added,
    addedUpper,
    building,
    lower,
    upper,
 )
import Numeric.Natural (Natural)
import Processes.Chief.Api (
    Act (..),
    ActCase,
    Address (..),
    ChiefEvent (Acted, ItemsShown),
    Deed (Told),
    Mark (Seen),
    OpenFacts (..),
    PullFacts (..),
    Receiver (LeadOf),
    Shown (..),
    Stage (..),
    actCase,
    actItems,
    handleText,
    prQuery,
 )
import Processes.Chief.Api qualified as ChiefEvent (Act)
import Processes.Chief.Effects.Sessions (SessionState (..))
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.PullGen (approvable, pull)
import Run.Event (
    Envelope (..),
    Event (Chief, OfQuestion, Roadmap),
    Source (Cli),
 )
import Run.Testlib.EventGen (asksText)
import Shared.Effects.Clock (Clock (..), now)
import Shared.Github.GraphQl (GraphQl)
import Shared.Stored.Id (RunId, SessionId (..), runIdText)
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply)
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Repo (..),
    Sha (..),
    branchText,
 )
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Clock (interceptingClock)
import Shared.Testlib.Spelled (verbatim)
import System.Exit (ExitCode)

-- | A fleet run session @s1@ leads, and a finished run of session @s2@, idle, that handed over an approved PR.
handedOver :: IORef World -> IO Text
handedOver world = handedOverThen world [["gaps.done"]]

-- | 'handedOver', the run of @s2@ ending with these events after its PR was ready.
handedOverThen :: IORef World -> [[Text]] -> IO Text
handedOverThen world events = do
    sessionExported world
    chief <- startedIn world ["--flow", "fleet"]
    takenOverBy world "s1" Null chief
    inOtherRun world $ do
        readied world
        takenOverBy world "s2" Null . runIdText =<< otherRun world
        for_ events (succeeds world . ("record" :))
    approverSet world
    modifyIORef' world $ \w ->
        w
            { sessions = [(SessionId "s2", Idle)]
            , github = w.github {pulls = Map.singleton 1 (pull (UpForMerge approvable))}
            }
    pure chief

-- | The run of session @s2@.
otherRun :: IORef World -> IO RunId
otherRun world =
    maybe (fail "no other run") (pure . (.run)) . listToMaybe
        =<< loggedIn world otherNotes

-- | The run here names the PR in an artifact, and hands nothing over.
registersPr :: IORef World -> IO ()
registersPr world =
    succeeds world ["artifact", prUrl, "--kind", "pr", "--tier", "useful"]

-- | A @/clear@ in the run at @/other@ started this session there.
clearedTo :: IORef World -> Text -> IO ()
clearedTo world session =
    hookSucceeds world "resume"
        . editedEvent (KeyMap.insert "source" "clear")
        . asSession session
        $ sessionStartIn "/other"

-- | Chief launched session @s9@ on this branch of this repository.
launchedOnto :: IORef World -> Text -> Text -> IO ()
launchedOnto world repo branch =
    succeeds world
        . replacing "--repo" repo
        . replacing "--branch" branch
        $ launchOf "a round"

{- | These calls in a run the agent of session @s2@ starts for itself, chief having
launched it; later calls are chief's again.
-}
inLaunchedRun :: IORef World -> IO a -> IO a
inLaunchedRun world calls = do
    exported world "STATE_SESSION" "s2"
    done <- inOtherRun world calls
    sessionExported world
    done <$ launchedS2 world

-- | Chief launched session @s2@.
launchedS2 :: IORef World -> IO ()
launchedS2 = launchedSession "s2"

-- | Chief launched this session.
launchedSession :: Text -> IORef World -> IO ()
launchedSession session world =
    succeeds world . replacing "--session" session $ launchOf "the parser"

approverFile :: FilePath
approverFile = "/etc/approver"

-- | The approver file names @ana@.
approverSet :: IORef World -> IO ()
approverSet world = do
    exported world "STATE_APPROVER_FILE" approverFile
    putFile world approverFile "ana\n"

{- | What a watch prints within some minutes, all that two reads of GitHub take:
one with nothing to print would go on for ever, so the store fails it then.
-}
watchedAWhile :: IORef World -> IO Ran
watchedAWhile world = ranFor 300 world (Shell.main ["chief", "watch"])

-- | What each item a watch printed is.
headings :: [Text] -> [Text]
headings out =
    [ Text.takeWhile (/= ':') line
    | line <- out
    , not (Text.null line)
    , not (any (`Text.isPrefixOf` line) ["item ", "  "])
    ]

-- | The first word of the first line printed that starts so, after that start.
firstAfter :: Text -> Ran -> IO Text
firstAfter start' ran = case allAfter start' ran of
    word : _ -> pure word
    [] -> fail ("no line starts so: " <> show ran.out)

-- | 'firstAfter' of every such line.
allAfter :: Text -> Ran -> [Text]
allAfter start' ran =
    [ word
    | Just rest <- map (Text.stripPrefix start') ran.out
    , word : _ <- [Text.words rest]
    ]

-- | Each act logged, with the handles of its items.
consumed :: IORef World -> IO [(ActCase, [Text])]
consumed world = map (actCase &&& map handleText . actItems) <$> loggedActs world

loggedActs :: IORef World -> IO [ChiefEvent.Act]
loggedActs world = do
    events <- map (.event) <$> logged world
    pure [act | Chief (Acted act) <- events]

-- | Chief acted for good on all it was ever shown.
sawAll :: IORef World -> IO ()
sawAll world = do
    chief <- parsedRunId =<< runOf world
    shown <- map (.event) <$> logged world
    inWorld world $
        for_
            [(.item) <$> items | Chief (ItemsShown items) <- shown]
            (appendsIn chief . const . pure . Chief . Acted . Marked Seen)

-- | The last line of chief's log is voided.
lastVoided :: IORef World -> IO ()
lastVoided world = do
    newest <- (.seq) . last <$> logged world
    succeeds world ["void", tshow newest, "logged in error"]

-- | How chief acted, one for each act logged.
acts :: IORef World -> IO [ActCase]
acts world = map actCase <$> loggedActs world

-- | Each deed logged, with its own data.
deeds :: IORef World -> IO [Deed]
deeds world = do
    logged' <- loggedActs world
    pure [deed | Did deed _ <- logged']

-- | A command told the lead of this run so, at session @s2@'s address.
toldS2 :: RunId -> Text -> Deed
toldS2 run = Told (LeadOf run (Address "uds:/s2")) . verbatim

-- | A watch, its store failing from this long on.
ranFor ::
    NominalDiffTime ->
    IORef World ->
    (forall es. (Program.Shell es) => Eff es ExitCode) ->
    IO Ran
ranFor wait world watch = do
    ends <- addUTCTime wait <$> clockOf world
    ranProgram world (failsFrom ends watch)
  where
    failsFrom :: (Clock :> es, Log :> es) => UTCTime -> Eff es a -> Eff es a
    failsFrom ends = interceptingLog $ \below -> \case
        LastPosition -> do
            at <- now
            if at >= ends
                then throwIO (userError "disk I/O error")
                else below LastPosition
        other -> below other

-- | The run asks the user a question now.
asksIn :: (Clock :> es, Log :> es) => RunId -> Eff es ()
asksIn = asksTextIn "Which?"

-- | The run asks the user this question now.
asksTextIn :: (Clock :> es, Log :> es) => Text -> RunId -> Eff es ()
asksTextIn text asker = appendsIn asker $ \line ->
    let qid = QId asker line
     in [asksText text qid Pick Itself, OfQuestion (Forwarded qid TheUser)]

-- | This is done just before the sleep that passes this time.
during :: (Clock :> es) => UTCTime -> Eff es () -> Eff es a -> Eff es a
during when' act = interceptingClock $ \below -> \case
    Sleep wait -> do
        at' <- now
        when (at' < when' && when' <= addUTCTime wait at') act
        below (Sleep wait)
    other -> below other

-- | The run logs these now, the first at the seq given.
appendsIn ::
    (Clock :> es, Log :> es) => RunId -> (Natural -> [Event]) -> Eff es ()
appendsIn run' events = do
    ts <- now
    RunLog.locked run' $ \before' ->
        ( [ lastOne {seq = at', ts, event, source = Cli}
          | Just (_, lastOne) <- [unsnoc (foldMap (.events) before')]
          , (at', event) <- zip [lastOne.seq + 1 ..] (events (lastOne.seq + 1))
          ]
        , ()
        )

-- | Chief's run logs these now.
chiefLogs :: IORef World -> [Event] -> IO ()
chiefLogs world events = do
    chief <- parsedRunId =<< runOf world
    inWorld world (appendsIn chief (const events))

-- | Chief's run logs these of its roadmap now.
roadmapLogs :: IORef World -> [RoadmapEvent] -> IO ()
roadmapLogs world = chiefLogs world . map Roadmap

-- | Two items, the upper one with this PR and built on the branch of the lower one.
upperOnLower :: PrAddress -> [RoadmapEvent]
upperOnLower pr =
    [ added
    , ItemPrSet lower lowerPr
    , addedUpper
    , building "s2" upper [lower]
    , ItemPrSet upper pr
    ]

-- | The lower PR as the watch saw it, whoever merged it.
lowerMerged :: RoadmapEvent
lowerMerged = PrSeen lower lowerPr lowerHead Seen.Merged

lowerPr :: PrAddress
lowerPr = inRepo 2

lowerHead :: Sha
lowerHead = Sha (Text.replicate 40 "e")

-- | The PR of this number in the one repository GitHub shows.
inRepo :: Natural -> PrAddress
inRepo = PrAddress (Repo "o" "r")

-- | The user's words 'switchedOn' logs.
modeWords :: Text
modeWords = "go on in autonomous mode"

-- | The user switched the autonomous mode on, off until now: the seq of its line.
switchedOn :: IORef World -> IO Natural
switchedOn world = do
    succeeds world ["chief", "autonomous", "on", modeWords]
    (.seq) . last <$> logged world

-- | The user is back: the autonomous mode is off.
switchedOff :: IORef World -> IO ()
switchedOff world = succeeds world ["chief", "autonomous", "off", "I'm back"]

-- | The words after @answer@ that answer this question A on the mode's line.
byMode :: Text -> [Text]
byMode qid = [qid <> " A", "--quote", "autonomous mode"]

-- | The answers the run of these notes logged, and who decided each.
answersIn :: IORef World -> FilePath -> IO [(Reply, Decider)]
answersIn world dir = do
    run <- loggedIn world dir
    pure
        [ (reply, decider)
        | Envelope {event = OfQuestion (Answered _ reply _ decider)} <- run
        ]

-- | GitHub changes so, now.
change :: IORef World -> (GitHub -> GitHub) -> IO ()
change world f = modifyIORef' world $ \w -> w {github = f w.github}

-- | GitHub changes so, this long from now.
plan :: IORef World -> [(NominalDiffTime, GitHub -> GitHub)] -> IO ()
plan world changes = modifyIORef' world $ \w ->
    w
        { github =
            w.github
                { planned = [(addUTCTime after w.clock, f) | (after, f) <- changes]
                }
        }

-- | The query for the branches of this PR, and GitHub's reply: in this state, its head this branch of this repository.
shownPr :: PrAddress -> Branch -> Text -> Text -> (GraphQl, Value)
shownPr pr head' standing from =
    ( prQuery pr
    , object ["data" .= object ["repository" .= object ["pullRequest" .= shown]]]
    )
  where
    shown =
        object
            [ "state" .= standing
            , "headRefName" .= branchText head'
            , "baseRefName" .= ("main" :: Text)
            , "headRepository" .= object ["nameWithOwner" .= from]
            ]

-- | The one PR at another stage.
onPull :: Stage -> GitHub -> GitHub
onPull stage = onPulls (\pr -> pr {stage})

-- | The one PR with these facts changed, while it is open.
onOpen :: (OpenFacts -> OpenFacts) -> GitHub -> GitHub
onOpen f = onPulls (\pr -> pr {stage = opened pr.stage})
  where
    opened = \case
        UpForMerge facts -> UpForMerge (f facts)
        MergedAt at' -> MergedAt at'
        ClosedUnmerged -> ClosedUnmerged
        BasedOn base there -> BasedOn base there
        InDraft -> InDraft

-- | The one PR at another head.
onHead :: Sha -> GitHub -> GitHub
onHead sha = onPulls (\pr -> PullFacts sha pr.stage)

onPulls :: (PullFacts -> PullFacts) -> GitHub -> GitHub
onPulls f hub = hub {pulls = Map.map f hub.pulls}

-- | GitHub shows this PR to @main@ in this state, its head this branch of this repository, and origin has that branch.
gitHubShowsPr :: IORef World -> PrAddress -> Branch -> Text -> Text -> IO ()
gitHubShowsPr world pr head' standing from = modifyIORef' world $ \w ->
    w
        { graphql = shownPr pr head' standing from : w.graphql
        , originBranches = w.originBranches <> [head']
        }

-- | A call of each chief command that waits until its session has every page of a handover.
heldActs :: [[Text]]
heldActs =
    map
        ("chief" :)
        [ ["merge", prUrl]
        , [ "start"
          , "new"
          , "--repo"
          , "/work"
          , "--base"
          , "main"
          , "--branch"
          , "fix/a"
          , "--role"
          , "engineer"
          ]
            <> asked
        , ["start", "round", "--repo", "/work", "--pr", prUrl] <> asked
        , ["start", "item", "lower", "--repo", "/work", "--fuel", "max"]
        , ["start", "revive", "0a1b2c3d"]
        , ["roadmap", "draft", "lower", "--repo", "acme/widget"]
        , ["admin", "--order", "5", "/deploy web"]
        , ["tell", "0a1b2c3d", "go on"]
        , ["answer", "K52 A", "--said", "A"]
        , ["close-issue", "acme/widget#1", "--reason", "completed", "--why", "done"]
        , ["archive", "0a1b2c3d"]
        , ["archive", "--dead"]
        ]
  where
    asked = ["--title", "fix it", "--brief", "0a1b2c3d:5", "--goal", "fix the parser"]

-- | A call of @chief check@ and of each chief command that only writes to chief's log: none waits.
neverHeld :: [[Text]]
neverHeld =
    [ ["chief", "check"]
    , launchOf "main work"
    , ["chief", "revived", "0a1b2c3d", "--session", "s7"]
    , ["chief", "round-started", "ab00"]
    , ["chief", "archive", "0a1b2c3d", "--ended", "gone", "--session", "s7"]
    , ["chief", "roadmap", "deploy", "lower", "requested"]
    , ["chief", "autonomous", "off", "I'm back"]
    ]
