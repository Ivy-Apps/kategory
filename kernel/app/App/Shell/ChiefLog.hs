-- | Chief's own log, GitHub as chief reads it, and what the fleet's runs launched.
module App.Shell.ChiefLog (
    answererHere,
    chiefLaunched,
    onChiefLog,
    onChiefLogOf,
    gitHubAsked,
    openPulls,
    gitHubTells,
    foldedRuns,
    readPulls,
    chiefActs,
    itemOfRun,
    itemOfPr,
    noteActed,
    onChiefInbox,
    fileOnMain,
    stillChief,
    chiefHere,
    launchedOn,
    fleetLaunches,
    chiefRunHere,
    chiefRunOf,
) where

import App.Command (RunCommand (..), failureText)
import App.Shell.Commit (
    Loaded (..),
    Stamp (..),
    keptEvents,
    keptLines,
    loggedOnRun,
 )
import App.Shell.Here (mainBranch, originRepoHere, stateSession, toplevelAt)
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell, orStop, outageAware, refusalAware)
import App.Shell.Reads (Answerer (..))
import App.Shell.Replay (lineageOf, replayed, startedAs, wholeLog, withOwnRun)
import App.Store.Log (Log)
import App.Store.Log qualified as Log
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Aeson qualified as Aeson
import Data.Bifunctor qualified as Bifunctor
import Data.Either (rights)
import Data.Foldable (for_, toList)
import Data.Functor ((<&>))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack)
import Effectful.Exception (try)
import Engine.Run.Stored.Event (AgentLaunch (..), EngineEvent (..), Start (..))
import Engine.Store.Open (OpenRefusal (..))
import Processes.Chief.Api (
    HeldPr (..),
    Lineage (..),
    Pace,
    PullNow (..),
    PullsQuery (..),
    itemNamed,
    launchedItself,
    launchedOtherwise,
    launchesIn,
    notChief,
    openPrsQuery,
    parseOpenPrs,
    parsePulls,
    settledBy,
 )
import Processes.Chief.Api qualified as Acts
import Processes.Chief.Api qualified as ChiefStart
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as InboxText (handleText)
import Processes.Chief.Api qualified as Lineage
import Processes.Chief.Api qualified as ProvenAnswer
import Processes.Chief.Api qualified as Reads
import Processes.Chief.Data.Stored.Event (
    Act (..),
    ChiefEvent (Acted, ItemsShown),
    Handle (..),
    ItemKey,
 )
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent
import Processes.Chief.Effects.Sessions (Sessions)
import Processes.Chief.Logic.Open qualified as Open
import Processes.Chief.Workflows.AtWork (ownersAtWork)
import Processes.Chief.Workflows.ProvenAnswer qualified as Proven
import Processes.Chief.Workflows.ReadNow (approverNamed)
import Processes.Chief.Workflows.Runs (Root (..), Runs (..))
import Run.Caller qualified as Caller
import Run.Event (Envelope (..), Event (..), launches, placeOf)
import Run.Event qualified as Event
import Run.State (RunState (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Github.GraphQl qualified as Gather (GraphQl)
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.FilePath (Path)
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.Id (RunId, SessionId (..), runIdText, sessionText)
import Shared.Stored.QId qualified as Ask (QId)
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Repo,
    RunFlow (..),
 )
import Shared.Stored.StepArtifact qualified as Artifact

{- | Who answers or parks a question, read without the lock as 'reviewingHere'
reads; for any other command, no run is read. A fleet run that does not read
proves nothing, so it never keeps an agent from answering.
-}
answererHere ::
    (Environment :> es, Log :> es) => RunCommand -> Eff es Answerer
answererHere = \case
    Answer {} -> answerer
    Park _ _ -> answerer
    Record _ -> pure NotKnownChief
    RecordUnknown _ -> pure NotKnownChief
    Brief _ _ -> pure NotKnownChief
    ShowRun -> pure NotKnownChief
    Override _ _ -> pure NotKnownChief
    Void _ _ -> pure NotKnownChief
    AskOwn {} -> pure NotKnownChief
    AskFrom {} -> pure NotKnownChief
    RuleOn {} -> pure NotKnownChief
    Forward _ _ -> pure NotKnownChief
    Retry {} -> pure NotKnownChief
    StopRun _ -> pure NotKnownChief
    Pending -> pure NotKnownChief
    ListRequirements -> pure NotKnownChief
    NoteOn {} -> pure NotKnownChief
    MoveEpic _ _ -> pure NotKnownChief
    RaiseFrom _ _ -> pure NotKnownChief
  where
    answerer = either (const NotKnownChief) (const ByChief) <$> chiefRunHere

{- | @state chief launched@: the launch logged to the run this session leads
as chief, found in the store and not by the directory. Chief launches another
session, never its own. A session is launched once: the same launch again logs
nothing, other facts for its session are refused.
-}
chiefLaunched ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    AgentLaunch -> Eff es (Either Failure Text)
chiefLaunched launch =
    onChiefLog launched
  where
    launched stamp run chief
        | stamp.session == Just launch.session = ([], Left (launchedItself launch))
        | otherwise =
            case find ((== launch.session) . (.session)) (launches (keptEvents run)) of
                Just known
                    | known == launch -> ([], Right (saidIn chief))
                    | otherwise -> ([], Left (launchedOtherwise chief launch.session))
                Nothing -> (saidIn chief <$) <$> loggedOnRun stamp run (OfEngine (Launched launch))
    saidIn chief =
        "launch of session "
            <> sessionText launch.session
            <> " is in run "
            <> runIdText chief
            <> "\n"

{- | On the log of the run this session leads as chief, found without the lock
and decided again under it.
-}
onChiefLog ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    (Stamp -> Loaded -> RunId -> ([Envelope], Either Failure a)) ->
    Eff es (Either Failure a)
onChiefLog act = stateSession >>= (`onChiefLogOf` act)

-- | 'onChiefLog' for this session, which its lines are stamped with.
onChiefLogOf ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    Maybe SessionId ->
    (Stamp -> Loaded -> RunId -> ([Envelope], Either Failure a)) ->
    Eff es (Either Failure a)
onChiefLogOf session act = chiefRunOf session >>= either (pure . Left) (onLog leading)
  where
    leading (Stamp ts head' _) run =
        let stamp = Stamp ts head' session
         in either (([],) . Left) (act stamp run) (stillChief stamp run)

-- | The one call to GitHub that is due, if any, and what it told.
gitHubAsked ::
    (Clock :> es, Gh :> es) => UTCTime -> [(Lineage, HeldPr)] -> Pace -> Eff es Pace
gitHubAsked at prs pace = case Reads.nextCall at prs pace of
    Nothing -> pure pace
    Just (Reads.AskPulls key _ query) -> do
        told <- gitHubTells query.request (parsePulls query.numbers)
        done <- Clock.now
        pure (Reads.answered done key told pace)
    Just Reads.AskLimit -> do
        limit <- Gh.rateLimit
        done <- Clock.now
        pure $ case limit of
            Right spent | spent.remaining == 0 -> Reads.limitTold done (Just spent.resetsAt) pace
            _ -> Reads.limitTold done Nothing pace

-- | What GitHub tells of the open PRs of these repositories.
openPulls :: (Gh :> es) => NonEmpty Repo -> Eff es Open.Pulls
openPulls repos =
    either Open.NoAnswer Open.Answered
        <$> gitHubTells (openPrsQuery repos) (parseOpenPrs repos)

-- | GitHub's answer to this query as it parses, or why there is none.
gitHubTells ::
    (Gh :> es) =>
    Gather.GraphQl ->
    (Aeson.Value -> Either String answer) ->
    Eff es (Either Text answer)
gitHubTells query parse =
    try (Gh.graphql query) <&> \answer ->
        Bifunctor.first Text.strip $
            Bifunctor.first (\(Gh.GhOutage why) -> why) answer
                >>= Bifunctor.first Text.pack . parse

{- | The runs, each root read again only when it moved since these: a store
that stands still has the same chief too. The position is read first, so an
event logged while they are read is seen by the next read. The launches come
before the members, so an agent whose run starts in between is in both, never
in neither.
-}
foldedRuns ::
    (Environment :> es, Log :> es) => Maybe Runs -> Eff es (Either Failure Runs)
foldedRuns before = do
    position <- Log.lastPosition
    case before of
        Just runs | runs.position == position -> pure (Right runs)
        _ -> readAnew position
  where
    readAnew position = runExceptT $ do
        chief <-
            ExceptT $ maybe (Left (notChief Caller.NoSession)) Right <$> stateSession
        chiefLog <- ExceptT . wholeLog =<< ExceptT chiefRunHere
        launched <- lift $ traverse withOwnRun =<< fleetLaunches
        still <- lift (unmovedSince before)
        roots <-
            lift $
                traverse (\run -> (run,) <$> maybe (rootRead run) pure (Map.lookup run still))
                    =<< Log.roots
        pure Runs {position, chief, chiefLog, launched, roots}
    unmovedSince = \case
        Just runs | Just at <- runs.position -> do
            moved <- Log.rootsMovedSince at
            pure (Map.withoutKeys (Map.fromList runs.roots) (Set.fromList moved))
        _ -> pure Map.empty
    rootRead run =
        lineageOf run >>= \case
            Left _ -> UnreadableRoot . Reads.unreadRoot run <$> Log.rows run
            Right root -> pure (ReadRoot root)

-- | Where these PRs stand now, or which repository GitHub did not answer for and why.
readPulls ::
    (Environment :> es, Gh :> es, RoFileSystem :> es, Sessions :> es) =>
    Runs -> [(Lineage, HeldPr)] -> Eff es (Either Text (Reads.Replied PullNow))
readPulls runs prs = do
    named <- approverNamed
    replies <- runErrorNoCallStack (traverse (uncurry asked) (Reads.pullsAsked prs))
    for (Reads.replied named prs <$> replies) $ \told ->
        (<$> told) . settledBy <$> ownersAtWork runs told.pulls
  where
    asked repo query =
        fmap (repo,)
            . orStop
            . Bifunctor.first ((Artifact.repoText repo <> ": ") <>)
            =<< gitHubTells query.request (parsePulls query.numbers)

{- | @state chief seen@ and @take@: the items these handles name, marked
so, all or none.
-}
chiefActs ::
    (Shell es) => ChiefEvent.Mark -> NonEmpty Handle -> Eff es (Either Failure Text)
chiefActs mark handles =
    fmap (Text.unlines . map line . toList) <$> markedAs mark handles
  where
    line key = ChiefEvent.markText mark <> " " <> InboxText.handleText key

markedAs ::
    (Shell es) =>
    ChiefEvent.Mark -> NonEmpty Handle -> Eff es (Either Failure (NonEmpty ItemKey))
markedAs mark handles = onChiefLog $ \stamp run _ ->
    case traverse (itemNamed (toList run.logged)) handles of
        Left failure -> ([], Left failure)
        Right keys -> (keys <$) <$> loggedOnRun stamp run (Event.Chief (Acted (Marked mark keys)))

{- | The item a command to this run is for, read only: refused for an item about
another run, which the act would hide, naming the same command to that one.
-}
itemOfRun ::
    (Shell es) =>
    (Text -> Maybe Text -> Text) ->
    RunId ->
    Handle ->
    Eff es (Either Failure ItemKey)
itemOfRun form to = itemWhere $ \logged key ->
    for_ (Inbox.runShownFor logged key) $ \run ->
        Monad.when (run /= to) . Left $
            Failure
                BadInput
                ("item " <> InboxText.handleText key)
                ("it is about run " <> runIdText run <> ", so nothing was logged")
                (pure (form (runIdText run) (Just (InboxText.handleText key))))

-- | The item a round on this PR is for, read only: refused for one that is not about it.
itemOfPr :: (Shell es) => PrAddress -> Handle -> Eff es (Either Failure ItemKey)
itemOfPr pr = itemWhere $ \logged key ->
    Monad.unless (Inbox.shownForPr logged url key) . Left $
        Failure
            BadInput
            ("item " <> InboxText.handleText key)
            ("it is not about " <> Artifact.urlText url <> ", so nothing was started")
            (pure "name the item of that PR, or leave --item out")
  where
    url = Artifact.prUrl pr

itemWhere ::
    (Shell es) =>
    ([Envelope] -> ItemKey -> Either Failure ()) ->
    Handle ->
    Eff es (Either Failure ItemKey)
itemWhere allowed handle = onChiefLog $ \_ run _ ->
    let logged = toList run.logged
     in ( []
        , do
            key <- itemNamed logged handle
            key <$ allowed logged key
        )

{- | A deed that is done, logged in chief's run. One not logged undoes nothing: it
is told on stderr, and its items show again if their cause still holds.
-}
noteActed :: (Shell es) => ChiefEvent.Deed -> [ItemKey] -> Eff es ()
noteActed deed items =
    outageAware (refusalAware (onChiefInbox (Acted (Did deed items))))
        >>= either (Console.err . failureText "chief") pure

-- | Logged in chief's run, but for a deed it holds already: a command run again.
onChiefInbox ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    ChiefEvent -> Eff es (Either Failure ())
onChiefInbox event = onChiefLog $ \stamp run _ ->
    if held stamp.ts (keptLines run)
        then ([], Right ())
        else loggedOnRun stamp run (Event.Chief event)
  where
    held at kept = case event of
        ItemsShown _ -> False
        Acted (Marked _ _) -> False
        Acted (Did deed items) -> Acts.isRepeat at kept deed items

{- | The file as origin's main holds it now, read in the asking run's worktree.
Origin itself names the commit, so no local ref is trusted. One that does not
answer is an outage.
-}
fileOnMain ::
    (Git :> es, RoFileSystem :> es) =>
    Ask.QId -> Lineage -> Path -> Eff es (Either Failure ProvenAnswer.Searched)
fileOnMain qid root path = case placeOf root.state.start (Lineage.keptLines root) of
    (_, Nothing) -> pure (Left (Proven.noRepo qid))
    (top, Just repo) ->
        toplevelAt (absPathText top) >>= \case
            Nothing -> pure (Left (Proven.worktreeGone qid top))
            Just _ -> FileSystem.inDirectory (absPathText top) (readHere top repo)
  where
    readHere top repo = do
        origin <- originRepoHere
        if any (Artifact.sameRepo repo) origin
            then
                tipHere >>= \case
                    Left why -> pure (Left (Proven.notFetched qid why))
                    Right tip -> Right . ProvenAnswer.FileLines repo tip path <$> Git.fileAt tip path
            else pure (Left (Proven.otherRepo qid top repo))
    tipHere = runExceptT $ do
        tip <- ExceptT (Git.originTip mainBranch)
        tip <$ ExceptT (Git.fetchCommit tip Git.ShaOnOrigin)

-- | The locked run, if the caller's session still leads it as chief.
stillChief :: Stamp -> Loaded -> Either Failure RunId
stillChief stamp run =
    Bifunctor.first
        notChief
        (Caller.chiefRun stamp.session [Caller.replayed run.state run.logged])

-- | Chief's own session, which must be the caller's, and what chief launched.
chiefHere ::
    ( Clock :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    ) =>
    Eff es (Either Failure (SessionId, [AgentLaunch]))
chiefHere =
    chiefRunHere
        >>= either (pure . Left) (onLog (\stamp loaded -> ([], known stamp loaded)))
  where
    known stamp loaded = do
        session <- maybe (Left (notChief Caller.NoSession)) Right stamp.session
        (session, launches (keptEvents loaded)) <$ stillChief stamp loaded

{- | What each fleet run logged as launched on this branch, with the run its
session started: a leftover may be an earlier chief's.
-}
launchedOn :: (Log :> es) => Repo -> Branch -> Eff es [ChiefStart.Launched]
launchedOn repo branch =
    traverse withOwnRun . filter (ChiefStart.launchedTo repo branch)
        =<< fleetLaunches

{- | What each fleet run logged as launched. A fleet run whose log does not
read is passed over, as one old broken log would else block every start.
-}
fleetLaunches :: (Log :> es) => Eff es [AgentLaunch]
fleetLaunches = do
    fleets <- Monad.filterM isFleet =<< Log.roots
    foldMap (launchesIn . toList) . rights <$> traverse wholeLog fleets
  where
    isFleet run = any ((== Leads Fleet) . (.flow)) <$> startedAs run

{- | The run this session leads as chief ('Caller.chiefRun'), read without the
lock. Each run's first event tells its flow, so only a fleet run's log is
loaded whole, and one whose first event does not read.
-}
chiefRunHere ::
    (Environment :> es, Log :> es) => Eff es (Either Failure RunId)
chiefRunHere = chiefRunOf =<< stateSession

-- | 'chiefRunHere' for this session.
chiefRunOf :: (Log :> es) => Maybe SessionId -> Eff es (Either Failure RunId)
chiefRunOf session = do
    candidates <- traverse candidate =<< maybe (pure []) Log.ofSession session
    pure (Bifunctor.first notChief (Caller.chiefRun session candidates))
  where
    candidate run =
        startedAs run
            >>= maybe (fleetRun run) pure . (>>= Caller.otherFlow run . (.flow))
    fleetRun run =
        wholeLog run <&> \logged ->
            either Caller.unreadable id $ do
                events <- logged
                (_, state) <- replayed run events
                pure (Caller.replayed state events)
