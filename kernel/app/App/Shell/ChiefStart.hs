-- | Sessions chief starts: a new one, a round on a PR, a dead one revived.
module App.Shell.ChiefStart (
    chiefRevived,
    reviveFixOf,
    chiefStartsNew,
    chiefStartsRound,
    chiefStartsRevive,
    chiefStartsAdmin,
) where

import App.Resume (keptOf)
import App.Shell.ChiefLog (
    chiefHere,
    chiefRunHere,
    fleetLaunches,
    gitHubTells,
    itemOfPr,
    itemOfRun,
    launchedOn,
    noteActed,
    stillChief,
 )
import App.Shell.Commit (Loaded (..), byChief, loggedOnRun)
import App.Shell.Here (isWorktree, newSession, originRepoHere)
import App.Shell.Init (placeRefused, relocatedIf)
import App.Shell.Links (rootRun)
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell, orStop)
import App.Shell.Reading (storedArtifact)
import App.Shell.Replay (
    firstEventsOf,
    heldAt,
    lineageOf,
    liveAt,
    memberOf,
    replayed,
    wholeLog,
 )
import App.Store.Log (Log)
import App.Store.Log qualified as Log
import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Control.Monad qualified as Monad
import Data.Bifunctor qualified as Bifunctor
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, toList)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime (utctDay))
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Engine.Run.Codec (stopText)
import Engine.Run.Stored.Child qualified as Event (StopCause (..))
import Engine.Run.Stored.Event (AgentLaunch (..), Start (..))
import Processes.Chief.Api (
    NamedRepo (..),
    adminRefused,
    branchUnnamed,
    commitUnnamed,
    gitFailed,
    launchText,
    newRefused,
    promptTooLong,
    reviveHelp,
    reviveOnceDead,
    revivedText,
    roundHelp,
    roundRefused,
    startRefused,
    startText,
    worktreeFailed,
 )
import Processes.Chief.Api qualified as ChiefAdmin (startJson)
import Processes.Chief.Api qualified as ChiefStart (parsePullRequest)
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as ProvenAnswer
import Processes.Chief.Data.Stored.Event (Handle (..))
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent
import Processes.Chief.Logic.ChiefAdmin qualified as ChiefAdmin
import Processes.Chief.Logic.ChiefStart (
    Ask (..),
    NewAgent (..),
    Revive (..),
    Round (..),
 )
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..))
import Processes.Handover.Api qualified as Relay
import Processes.Handover.Data.Stored.SelfResume (SelfResume (..))
import Run.Caller qualified as Caller
import Run.Commands (reopenInit, reviveForm)
import Run.Event (Envelope (..), Event (..))
import Run.Place qualified as Place
import Run.State (RunState (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Github (Gh)
import Shared.Effects.Random (Random)
import Shared.FixLine (commented)
import Shared.FixLine qualified as FixLine
import Shared.Show (jsonText)
import Shared.Stored.Artifact (AbsPath, absPathText, pathText)
import Shared.Stored.Id (RunId, SessionId (..), runIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    PrAddress (..),
    Repo,
    nonBlankText,
    runFlowName,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import System.FilePath (takeDirectory, takeFileName)

{- | @state chief revived@: the item of the run's lost session, told as revived.
So is the item the revive was for, such as its PR's. Called once the new session
runs, so a start that fails consumes nothing.
-}
chiefRevived ::
    (Shell es) => RunId -> SessionId -> Maybe Handle -> Eff es (Either Failure Text)
chiefRevived run session handle = runErrorNoCallStack $ do
    _ <- orStop =<< chiefHere
    root <- orStop =<< lineageOf run
    item <- traverse (orStop <=< itemOfRun reviveForm run) handle
    ""
        <$ noteActed
            (ChiefEvent.Revived run session)
            (nubOrd (Inbox.revivedKeys session root <> toList item))

{- | How the run's work goes on once its session is gone: a revive if its gate
takes one, on chief's own word only if chief started it, else what that gate says.
The revive is for the item of this handle, if there is one.
-}
reviveFixOf ::
    (Environment :> es, Error Failure :> es, Log :> es) =>
    Lineage -> Maybe Text -> Eff es Text
reviveFixOf root item = do
    own <- orStop =<< chiefRunHere
    case ChiefStart.revivable own root.state root.logged of
        Left refusal ->
            NonEmpty.head . (.fixes)
                <$> reviveRefused reviveHelp root.state.run refusal
        Right _ -> do
            agents <- fleetLaunches
            first' <-
                maybe
                    (pure Caller.NoOwnRun)
                    (\session -> Caller.ownRun session <$> firstEventsOf session)
                    (NonEmpty.head root.logged).session
            pure $ case ProvenAnswer.launchedBy agents (const first') root of
                Right () -> command
                Left _ ->
                    command
                        `commented` "chief did not start it: show the user first, and run this on their word"
  where
    command = reviveForm (runIdText root.state.run) item

{- | @state chief start new@: a new agent's session, as the JSON object its
launcher starts it from, its worktree placed and locked. Every fact is read,
and every refusal made, before git makes anything. The launcher runs one start
at a time, as two at once could place one branch.
-}
chiefStartsNew :: (Shell es) => NewAgent -> Eff es (Either Failure Text)
chiefStartsNew agent = runErrorNoCallStack $ do
    _ <- orStop =<< chiefRunHere
    _ <- orStop =<< storedArtifact ask.brief
    base <- branchTyped "--base" agent.base
    branch <- branchTyped "--branch" agent.branch
    (mainCheckout, repo) <- orStop =<< repositoryAt asking ask.dir
    path <- FileSystem.resolved (ChiefStart.chiefWorktree mainCheckout branch)
    found <- inRepo (branchFound mainCheckout branch)
    there <- inRepo (atPath path)
    placed <- Log.lastAt (absPathText path)
    earlier <- launchedOn repo branch
    placing <-
        allowed branch path (ChiefStart.placeNew path found there placed earlier)
    case placing of
        ChiefStart.CutsBranch -> pure ()
        ChiefStart.ReusesLeftover -> atBase base branch path
    session <- newSession
    prompt <-
        orStop . Bifunctor.first (promptTooLong asking) $
            ChiefStart.newPrompt session repo base branch agent.lead ask.brief ask.goal
    inRepo . onWorktree path $ \at -> case placing of
        ChiefStart.CutsBranch ->
            Git.worktreePlace byChief at (Git.NewBranch Git.Cut {branch, base})
        ChiefStart.ReusesLeftover -> Git.worktreeLock byChief at
    pure (launchText session ask.title repo path prompt earlier branch Nothing)
  where
    ask = agent.ask
    asking = "chief start new --help"
    -- The leftover worktree is reused only while it stands at the base's tip.
    atBase base branch path = do
        tip <-
            orGitFailed ("--base " <> Artifact.branchText base)
                =<< inRepo (Git.originTip base)
        at <- FileSystem.inDirectory (absPathText path) Git.headSha
        allowed branch path (ChiefStart.leftoverAt base tip at)
    allowed ::
        (Error Failure :> es') =>
        Branch -> AbsPath -> Either ChiefStart.NewRefusal a -> Eff es' a
    allowed branch path =
        orStop . Bifunctor.first (newRefused asking ask.dir branch path)
    inRepo :: (RoFileSystem :> es') => Eff es' a -> Eff es' a
    inRepo = FileSystem.inDirectory (absPathText ask.dir)
    branchTyped option raw = maybe (throwError (noSuchName option raw)) pure =<< Git.branchNamed raw
    noSuchName option raw =
        startRefused asking (option <> " " <> raw) "git takes no such branch name"

{- | @state chief start round@: an engineer's session on an open PR's head
branch, as 'chiefStartsNew' prints one. Its worktree is reused while its
directory stands, else made anew.

A branch here that is behind origin stays so, in a new worktree too: moving
it could lose commits only it has, so the prompt tells the engineer to pull.

Known gap: an active root run whose own log does not read is passed over, so
a round can start on a PR it has.
-}
chiefStartsRound :: (Shell es) => Round -> Eff es (Either Failure Text)
chiefStartsRound asked = runErrorNoCallStack $ do
    _ <- orStop =<< chiefRunHere
    item <- traverse (orStop <=< itemOfPr asked.pr) asked.item
    _ <- orStop =<< storedArtifact ask.brief
    (mainCheckout, repo) <- orStop =<< repositoryAt roundHelp ask.dir
    branches <- roundBranches asked.pr repo
    let branch = branches.head
    path <- FileSystem.resolved (ChiefStart.chiefWorktree mainCheckout branch)
    found <- inRepo (branchFound mainCheckout branch)
    there <- inRepo (atPath path)
    working <- workingAt found
    placing <-
        roundAllowed asked.pr (ChiefStart.placeRound path there found working)
    earlier <- launchedOn repo branch
    session <- newSession
    prompt <-
        orStop
            ( Bifunctor.first
                (promptTooLong roundHelp)
                ( ChiefStart.roundPrompt
                    session
                    repo
                    branches
                    (Artifact.prUrl asked.pr)
                    asked.fuel
                    ask.brief
                    ask.goal
                )
            )
    worktree <- inRepo (roundPlaced path branch placing)
    pure (launchText session ask.title repo worktree prompt earlier branch item)
  where
    ask = asked.ask
    inRepo :: (RoFileSystem :> es') => Eff es' a -> Eff es' a
    inRepo = FileSystem.inDirectory (absPathText ask.dir)

-- | The branches of the PR, once GitHub shows it can take a round and no run at work holds it.
roundBranches ::
    (Error Failure :> es, Shell es) =>
    PrAddress -> Repo -> Eff es ChiefStart.RoundBranches
roundBranches pr repo = do
    roundAllowed pr (ChiefStart.ofRepository repo pr)
    branches <-
        roundAllowed pr . ChiefStart.takesRound repo =<< orStop =<< prShown pr
    -- An active root alone can hold the PR, and only its log says so: to replay every root takes seconds.
    members <- traverse memberOf =<< Log.activeRoots
    roundAllowed
        pr
        (ChiefStart.notHeld pr branches.head [root | Read root <- members])
    pure branches

{- | The root of the live run at the worktree that has the PR's branch: a run may
have it checked out before it logs the PR.
-}
workingAt :: (Log :> es) => ChiefStart.BranchFound -> Eff es (Maybe RunId)
workingAt = \case
    ChiefStart.StandingAt at -> traverse rootRun =<< liveAt (absPathText at)
    ChiefStart.GoneAt _ -> pure Nothing
    ChiefStart.InMainCheckout _ -> pure Nothing
    ChiefStart.InNoWorktree -> pure Nothing
    ChiefStart.NoBranch -> pure Nothing

-- | The round's worktree, git run in the repository: the one that stands locked, or a new one made at the path.
roundPlaced ::
    (Error Failure :> es, Git :> es) =>
    AbsPath -> Branch -> ChiefStart.RoundPlacing -> Eff es AbsPath
roundPlaced path branch = \case
    ChiefStart.Reuses at -> at <$ onWorktree at (Git.worktreeLock byChief)
    ChiefStart.Places -> made
    ChiefStart.Replaces gone -> do
        onWorktree gone (`Git.worktreeRemove` Git.RecordOnly)
        made
  where
    made =
        path
            <$ onWorktree
                path
                (\at -> Git.worktreePlace byChief at (Git.Existing (Git.OnBranch branch)))

roundAllowed ::
    (Error Failure :> es) =>
    PrAddress -> Either ChiefStart.RoundRefusal a -> Eff es a
roundAllowed pr = orStop . Bifunctor.first (roundRefused roundHelp (Artifact.prUrl pr))

{- | @state chief start revive@: a new session for a run whose own is dead, as
'chiefStartsNew' prints one, in the worktree the run's log last names. It is
used as it stands, on whatever branch, or made anew at the same path. A run
chief closed is reopened first, unless another live run is at its worktree by
now. One that goes on is logged as revived. Either is refused if it changed by
now, and keeps @chief archive --dead@ off the run until the new session's own
@state init --resume@ takes the run over. Nothing else is logged.

Known gap: a run that changed meanwhile is refused after git's part, so its
worktree stays locked, or made anew, until an archive unlocks it.
-}
chiefStartsRevive :: (Shell es) => Revive -> Eff es (Either Failure Text)
chiefStartsRevive asked = runErrorNoCallStack $ do
    own <- orStop =<< chiefRunHere
    item <- traverse (orStop <=< itemOfRun reviveForm asked.run) asked.item
    logged <- orStop =<< wholeLog asked.run
    (_, state) <- orStop (replayed asked.run logged)
    revival <- reviveAllowed asked.run (ChiefStart.revivable own state logged)
    launched <- launchOfSession (NonEmpty.head logged).session
    at <- Clock.now
    named' <- traverse repositoryNamed asked.dir
    let (worktree, placedRepo) = revival.place
        known = placedRepo <|> (.repo) <$> launched
        branch = ((.branch) <$> state.drafted) <|> ((.branch) <$> launched)
    reviveUnheld asked.run worktree revival.from
    isWorktree worktree >>= \case
        True -> reviveStanding asked.run worktree known named'
        False -> reviveGone asked.run worktree known named' branch
    -- After every refusal above, as it opens the run and its questions again. A launch
    -- that fails after it leaves a run that merely goes on, which a revive again takes.
    goesOnAgain
        asked.run
        worktree
        (\run -> ChiefStart.unchangedSince own revival run.state run.logged)
        revival.from
    session <- newSession
    pure
        ( startText
            ChiefStart.Starting
                { session
                , title = revivedTitle state logged placedRepo launched at
                , worktree
                , prompt = ChiefStart.revivePrompt revival.flow asked.run
                , dead = [revival.leader]
                , item
                , kind = ChiefStart.TakesOver asked.run revival.successors
                }
        )

repositoryNamed ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    AbsPath -> Eff es NamedRepo
repositoryNamed dir =
    uncurry (NamedRepo dir) <$> (orStop =<< repositoryAt reviveHelp dir)

-- | The title its dead session was launched with, else one made of the run's log at this time.
revivedTitle ::
    RunState ->
    NonEmpty Envelope ->
    Maybe Repo ->
    Maybe AgentLaunch ->
    UTCTime ->
    Relay.Title
revivedTitle state logged placedRepo launched at =
    fromMaybe
        ( Relay.sessionTitle
            (runFlowName state.start.flow)
            state.start.notes
            ((.name) <$> placedRepo)
            state.run
            (utctDay at)
            (Relay.restarts (map (.event) (keptOf logged)))
        )
        (Relay.parseTitle . nonBlankText . (.title) =<< launched)

{- | Refused if another live run is at the worktree of a run to reopen. Before git
locks or makes anything, as a refusal must leave nothing behind. The reopen
judges it again under the store's lock.
-}
reviveUnheld ::
    (Error Failure :> es, Log :> es) =>
    RunId -> AbsPath -> ChiefStart.RevivedFrom -> Eff es ()
reviveUnheld run worktree = \case
    ChiefStart.FromActive -> pure ()
    ChiefStart.FromClosed -> do
        live <- heldAt (absPathText worktree)
        for_ (Place.heldBy run live) $
            throwError . placeRefused (revivedText run) . Place.HeldBy

{- | The standing worktree locked as it is. No repository has to be known: a
10x's run directory has none.
-}
reviveStanding ::
    (Error Failure :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> AbsPath -> Maybe Repo -> Maybe NamedRepo -> Eff es ()
reviveStanding run worktree known named' =
    FileSystem.inDirectory (absPathText worktree) $ do
        for_ named' $ \other -> do
            origin <- originRepoHere
            for_ (known <|> origin) $ \repo ->
                reviveAllowed run (ChiefStart.reviveRepo (Just repo) other.repo)
        onWorktree worktree (Git.worktreeLock byChief)

-- | The gone worktree made anew in the repository named, which must be the run's.
reviveGone ::
    (Error Failure :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> AbsPath -> Maybe Repo -> Maybe NamedRepo -> Maybe Branch -> Eff es ()
reviveGone run worktree known named' branch = do
    occupied <- FileSystem.exists (absPathText worktree)
    Monad.when occupied (reviveAllowed run (Left ChiefStart.NoWorktreeThere))
    other <- reviveAllowed run (maybe (Left ChiefStart.NeedsRepo) Right named')
    reviveAllowed run (ChiefStart.reviveRepo known other.repo)
    remade run other worktree branch

{- | The gone worktree made anew, on what git records it was on, else on the
branch the log names. The record comes first: it is where the worktree truly
was, and commits a detached HEAD alone held would else be left to git's garbage
collection.
-}
remade ::
    (Error Failure :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    RunId -> NamedRepo -> AbsPath -> Maybe Branch -> Eff es ()
remade run named' worktree branch = FileSystem.inDirectory (absPathText dir) $ do
    path <- FileSystem.resolved (absPathText worktree)
    headThere <- onWorktree path Git.worktreeRecord
    (holder, start) <- case headThere <|> (Git.OnBranch <$> branch) of
        Just (Git.OnBranch on) -> do
            holder <-
                reviveAllowed run . ChiefStart.dropsHolder on
                    =<< branchFound named'.mainCheckout on
            pure (holder, Git.Existing (Git.OnBranch on))
        Just at@(Git.Detached _) -> pure (Nothing, Git.Existing at)
        Nothing ->
            (Nothing,) . Git.AtOrigin
                <$> (orGitFailed "origin's default branch" =<< Git.defaultBranch)
    for_ (Set.fromList (toList holder <> (path <$ toList headThere))) $ \gone ->
        onWorktree gone (`Git.worktreeRemove` Git.RecordOnly)
    placed <- Git.worktreePlace byChief (absPathText path) start
    let refused = case headThere of
            Just (Git.Detached sha) -> commitUnnamed run dir path sha
            Just (Git.OnBranch on) -> branchUnnamed dir path on
            Nothing -> worktreeFailed path
    orStop (Bifunctor.first refused placed)
  where
    dir = named'.dir

{- | The run goes on, logged as revived, or reopened if chief closed it: refused
if this check of its log, read under the lock, refuses it.
-}
goesOnAgain ::
    (Error Failure :> es, Shell es) =>
    RunId ->
    AbsPath ->
    (Loaded -> Either ChiefStart.ReviveRefusal ()) ->
    ChiefStart.RevivedFrom ->
    Eff es ()
goesOnAgain run worktree unchanged = \case
    ChiefStart.FromActive -> reviveAllowed run =<< orStop =<< onLog revivedNow run
    ChiefStart.FromClosed ->
        Monad.void . reviveAllowed run
            =<< orStop
            =<< relocatedIf unchanged (revivedText run) run (Just "chief revived it") worktree
  where
    revivedNow stamp loaded = case unchanged loaded of
        Left refusal -> ([], Right (Left refusal))
        Right () -> fmap Right <$> loggedOnRun stamp loaded (SelfResumed Revived)

reviveAllowed ::
    (Error Failure :> es, Log :> es) =>
    RunId -> Either ChiefStart.ReviveRefusal a -> Eff es a
reviveAllowed run = either (throwError <=< reviveRefused reviveHelp run) pure

-- | The launch of this session, as a fleet run logged it last, if one did.
launchOfSession :: (Log :> es) => Maybe SessionId -> Eff es (Maybe AgentLaunch)
launchOfSession session =
    find ((== session) . Just . (.session)) . reverse <$> fleetLaunches

reviveRefused ::
    (Log :> es) => Text -> RunId -> ChiefStart.ReviveRefusal -> Eff es Failure
reviveRefused asking run = \case
    ChiefStart.IsCallers -> pure (ofRun "it is this session's own")
    ChiefStart.IsChildOf parent -> do
        root <- rootRun parent
        pure
            ( fixedBy
                ( "it is a child of run "
                    <> runIdText root
                    <> ", whose lead resumes it: revive that"
                )
                (reviveForm (runIdText root) Nothing)
            )
    ChiefStart.HasStopped stop ->
        pure
            ( fixedBy
                ("it stopped: " <> stopText (Event.Gave <$> stop))
                ( reopenInit run (FixLine.slot FixLine.WhySlot)
                    `commented` "only the user reopens it: ask first"
                )
            )
    ChiefStart.HasFinished ->
        pure
            ( fixedBy
                "it finished: start a new agent"
                ( "chief start round --help"
                    `commented` "a round if its PR is open, else chief start new"
                )
            )
    ChiefStart.ChangedMeanwhile ->
        pure
            ( fixedBy
                "it changed while this revived it, so its agent may be alive"
                (reviveOnceDead run)
            )
    ChiefStart.HasNoLead -> pure (ofRun "it is a review, which no lead resumes: start a new one")
    ChiefStart.LedByNone ->
        pure (ofRun "its log names no session, so none can be checked to be over")
    ChiefStart.NeedsRepo ->
        pure
            (ofRun "its worktree is gone: name a directory of its repository with --repo")
    ChiefStart.RepoUnknown ->
        pure (ofRun "neither its log nor its launch names its repository")
    ChiefStart.RunElsewhere repo ->
        pure
            ( ofRun
                ( "it is of "
                    <> Artifact.repoText repo
                    <> ", not of --repo's repository: name a directory of its own"
                )
            )
    ChiefStart.NoWorktreeThere ->
        pure
            (ofRun "something that is no worktree is at its worktree's path: move it away")
    ChiefStart.BranchLost branch ->
        pure
            ( ofRun
                ( "its worktree is gone, and its branch "
                    <> Artifact.branchText branch
                    <> " is neither here nor on origin: restore it, as its work may be lost"
                )
            )
    ChiefStart.BranchHeldAt branch holder ->
        pure
            ( ofRun
                ( "its worktree is gone, and its branch "
                    <> Artifact.branchText branch
                    <> " is checked out in the worktree "
                    <> pathText holder
                    <> ": switch that to another branch"
                )
            )
  where
    ofRun = startRefused asking ("run " <> runIdText run)
    fixedBy why fix = (ofRun why) {fixes = pure fix}

-- | The PR as GitHub shows it, if it does; or that GitHub gave no answer that reads.
prShown ::
    (Gh :> es) =>
    PrAddress -> Eff es (Either Failure (Maybe ChiefStart.PullRequest))
prShown pr =
    Bifunctor.first outage
        <$> gitHubTells (ChiefStart.prQuery pr) ChiefStart.parsePullRequest
  where
    outage why =
        Failure
            Outage
            ("--pr " <> urlText (Artifact.prUrl pr))
            why
            (pure "run the same command again once GitHub and gh work")

{- | @state chief admin@: the start of the one admin session, as the JSON
object its launcher starts it from. It logs nothing. Chief's run is read under
its lock, as 'chiefCloseIssue' reads it.
-}
chiefStartsAdmin ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, Random :> es) =>
    ChiefAdmin.Ask -> Eff es (Either Failure Text)
chiefStartsAdmin ask = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunHere
    session <- newSession
    start <-
        orStop =<< onLog (\stamp loaded -> ([], decided session stamp loaded)) run
    pure (jsonText (ChiefAdmin.startJson start) <> "\n")
  where
    decided session stamp loaded = do
        run <- stillChief stamp loaded
        Bifunctor.first
            adminRefused
            (ChiefAdmin.admitted session run loaded.state.instructions ask)

-- | The main checkout of the repository a directory is in, and its GitHub repo.
repositoryAt ::
    (Git :> es, RoFileSystem :> es) =>
    Text -> AbsPath -> Eff es (Either Failure (FilePath, Repo))
repositoryAt asking dir =
    FileSystem.exists (absPathText dir) >>= \case
        False -> pure (refused "no such directory")
        True -> FileSystem.inDirectory (absPathText dir) $ do
            common <- Git.commonDir
            repo <- originRepoHere
            pure $ case (common, repo) of
                (Just gitDir, Just found)
                    | takeFileName gitDir == ".git" -> Right (takeDirectory gitDir, found)
                    | otherwise ->
                        refused "its repository has no main checkout to place a worktree under"
                (Nothing, _) -> refused "it is in no git repository"
                (Just _, Nothing) -> refused "its origin is no GitHub repository"
  where
    refused = Left . startRefused asking ("--repo " <> pathText dir)

{- | Where git, run in the repository, finds the branch, and whether the
worktree it is in stands.
-}
branchFound ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    FilePath -> Branch -> Eff es ChiefStart.BranchFound
branchFound mainCheckout branch =
    Git.findBranch branch
        >>= orGitFailed ("branch " <> Artifact.branchText branch)
        >>= \case
            Git.Nowhere -> pure ChiefStart.NoBranch
            Git.NotCheckedOut -> pure ChiefStart.InNoWorktree
            Git.OnlyOnOrigin -> pure ChiefStart.InNoWorktree
            Git.InWorktree holder -> do
                mainAt <- FileSystem.resolved mainCheckout
                at <- FileSystem.resolved holder
                stands <- FileSystem.exists (absPathText at)
                pure $ case (at == mainAt, stands) of
                    (True, _) -> ChiefStart.InMainCheckout at
                    (False, True) -> ChiefStart.StandingAt at
                    (False, False) -> ChiefStart.GoneAt at

-- | What is at the path a new worktree would go to, git run in the repository.
atPath ::
    (Error Failure :> es, Git :> es, RoFileSystem :> es) =>
    AbsPath -> Eff es ChiefStart.AtPath
atPath path =
    FileSystem.exists (absPathText path) >>= \case
        True -> pure ChiefStart.Occupied
        False ->
            maybe ChiefStart.Free (const ChiefStart.Recorded)
                <$> onWorktree path Git.worktreeRecord

-- | What git gave for the worktree at this path, or the refusal that it failed there.
onWorktree ::
    (Error Failure :> es) =>
    AbsPath -> (FilePath -> Eff es (Either Text a)) -> Eff es a
onWorktree path run =
    orStop . Bifunctor.first (worktreeFailed path) =<< run (absPathText path)

-- | What git gave, or the refusal that it failed at this.
orGitFailed :: (Error Failure :> es) => Text -> Either Text a -> Eff es a
orGitFailed what = orStop . Bifunctor.first (gitFailed what)
