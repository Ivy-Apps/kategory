-- | Who holds a PR handed over, and the roadmap's guard on its merge.
module App.Shell.RoadmapMerge (
    handedOverByItem,
    notHeldByRoadmap,
    branchHoldsIn,
) where

import App.Shell.Program (Shell)
import App.Shell.Replay (itemSessions, startSessions)
import Control.Monad qualified as Monad
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, throwError)
import Facts.Roadmap.Api qualified as Roadmap
import Facts.Roadmap.Workflows.MergeGuard qualified as MergeGuard
import Processes.Chief.Api (
    HandedBy (..),
    HandedPr (..),
    Lineage (..),
    Member (..),
    PullRequest (..),
    maybeHeldText,
    mergeFailed,
    mergeHeld,
    mergeRefused,
    mergeRefusedWith,
    notHandedOver,
 )
import Processes.Chief.Api qualified as ChiefStart
import Processes.Chief.Api qualified as DeadRuns (leadSessions)
import Processes.Chief.Api qualified as Reads
import Processes.Chief.Effects.Sessions (
    SessionState (..),
    Sessions,
    sessionState,
 )
import Processes.Chief.Workflows.ChiefArchive (gitIn)
import Processes.Chief.Workflows.ChiefMerge (standingWorktree)
import Processes.Chief.Workflows.Failing (orStop)
import Processes.Chief.Workflows.GitHub (gitHubTells)
import Processes.Chief.Workflows.Runs (Runs (..), membersOf, unreadRootsOf)
import Processes.RoadmapCommands.Api qualified as Roadmap (
    endedStarts,
    retryText,
    stoppedText,
 )
import Run.Event (Envelope (..))
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Failure)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Git (Git)
import Shared.FixLine (commented)
import Shared.Stored.Id (RunId, SessionId, runIdText, sessionText)
import Shared.Stored.StepArtifact (PrAddress (..), Repo)
import Shared.Stored.StepArtifact qualified as Artifact

{- | The PR as its live item on chief's roadmap hands it over. Refused when any
run holds it, whoever started that one, has its branch open as an epic, or may
hold it unread, while a run of the item goes on that a session may lead which is
not proven dead, and while the item is parked, by chief or by what its log tells.
Merged already, no park of its deploy matters.
-}
handedOverByItem ::
    (Error Failure :> es, Shell es) => PrAddress -> Runs -> Eff es HandedPr
handedOverByItem pr runs = do
    item <-
        maybe (throwError (notHandedOver url)) pure $
            Monad.guard (null (Reads.holdersOf members url))
                *> Roadmap.itemOfPr pr runs.roadmap
    for_ (ChiefStart.mayHold pr roots) $ \(root, child) ->
        throwError . mergeRefused url $ maybeHeldText root child
    unread <- unreadHolders pr runs
    for_ unread $ \run ->
        throwError
            . mergeRefusedWith
                ( ("state dump " <> runIdText run)
                    `commented` "it has the event that does not read: upgrade state"
                )
                url
            $ "run " <> runIdText run <> ", which may have it, does not read"
    started <- startSessions runs.roadmap
    for_ (stoppedBeforeMerge (Roadmap.endedStarts started) item) $ \stopped ->
        throwError . mergeRefusedWith (Roadmap.retryText item stopped) url $
            "its roadmap item "
                <> Roadmap.itemIdText item
                <> " is parked ("
                <> Roadmap.stoppedText stopped
                <> ")"
    goingOn <- itemRunsGoingOn runs item
    for_ goingOn $ \ongoing ->
        throwError
            . mergeRefusedWith
                ( ("chief merge " <> Artifact.urlText url)
                    `commented` ( "once run "
                                    <> runIdText ongoing.run
                                    <> " is over or session "
                                    <> sessionText ongoing.leader
                                    <> " has ended"
                                )
                )
                url
            $ "run "
                <> runIdText ongoing.run
                <> " of its roadmap item "
                <> Roadmap.itemIdText item
                <> " goes on, and session "
                <> sessionText ongoing.leader
                <> " leads it and "
                <> ongoing.how
    shown <-
        orStop
            . Bifunctor.first (mergeFailed url . ("GitHub did not tell its branch: " <>))
            =<< gitHubTells (ChiefStart.prQuery pr) ChiefStart.parsePullRequest
    for_ shown $ \pull ->
        for_ (ChiefStart.epicOpenOn pr.repo pull.head roots) $ \run ->
            throwError . mergeRefused url $
                "run "
                    <> runIdText run
                    <> " is not over and has its branch "
                    <> Artifact.branchText pull.head
                    <> " open as an epic"
    pure (HandedPr ByItem url)
  where
    url = Artifact.prUrl pr
    members = membersOf runs
    roots = [root | Read root <- members]
    stoppedBeforeMerge ended item =
        [ stopped
        | Roadmap.Unmerged _ <- [Roadmap.progressOf runs.roadmap item]
        , Just (Roadmap.Parked stopped) <- [Roadmap.standing ended runs.roadmap item]
        ]

{- | Each root run that does not read and may have the PR: it names the PR, or a
session that led it is not proven dead.
-}
unreadHolders :: (Sessions :> es) => PrAddress -> Runs -> Eff es [RunId]
unreadHolders pr runs =
    map (.run) <$> Monad.filterM mayHave (unreadRootsOf runs)
  where
    mayHave root =
        (Reads.namesPr pr root ||) . any (/= Dead) <$> traverse sessionState root.leads

-- | A run that goes on, a session that may lead it, and how that one stands.
data GoingOn = GoingOn {run :: RunId, leader :: SessionId, how :: Text}

{- | The runs that the sessions of this item's starts opened, still going on, each
with every session that may lead it and is not proven dead. One may be about to
log the item's PR. Known gap: a run opened after a @/clear@, by a session that no
start names, is not found here.
-}
itemRunsGoingOn ::
    (Sessions :> es) => Runs -> Roadmap.ItemId -> Eff es [GoingOn]
itemRunsGoingOn runs item =
    catMaybes
        <$> traverse
            (\(run, leader) -> fmap (GoingOn run leader) . unlessDead <$> sessionState leader)
            goingOn
  where
    goingOn =
        [ (root.state.run, leader)
        | session <- itemSessions runs.roadmap item
        , Read root <- membersOf runs
        , (NonEmpty.head root.logged).session == Just session
        , not (State.over root.state)
        , leader <- maybe [session] toList (nonEmpty (DeadRuns.leadSessions root.logged))
        ]
    unlessDead = \case
        Dead -> Nothing
        Idle -> Just "is idle"
        AtWork _ -> Just "is at work"
        CannotTell why -> Just ("may be at work: " <> why)

{- | A PR of this item that the roadmap holds at this head ends the merge, and so
does one it cannot tell of.
-}
notHeldByRoadmap ::
    (Error Failure :> es, Shell es) =>
    PrAddress ->
    [Member] ->
    Artifact.Sha ->
    Roadmap.Roadmap ->
    Roadmap.ItemId ->
    Eff es ()
notHeldByRoadmap pr members head' roadmap item = do
    held <-
        orStop
            . Bifunctor.first
                (mergeFailed url . ("what its branch holds could not be read: " <>))
            =<< MergeGuard.mergeGuard (branchHoldsIn pr.repo members head') roadmap item
    for_ held $ throwError . mergeHeld url (Roadmap.finalHeads roadmap item)
  where
    url = Artifact.prUrl pr

-- | 'MergeGuard.branchHolds', the branch's head first, in a worktree of the repository that still stands.
branchHoldsIn ::
    (Git :> es, RoFileSystem :> es) =>
    Repo ->
    [Member] ->
    Artifact.Sha ->
    Artifact.Sha ->
    Eff es (Either Text Roadmap.Holds)
branchHoldsIn repo members head' lower = runExceptT $ do
    top <- ExceptT (standingWorktree repo members)
    ExceptT (gitIn top (MergeGuard.branchHolds head' lower))
