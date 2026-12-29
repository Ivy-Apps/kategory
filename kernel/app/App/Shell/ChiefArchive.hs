-- | Sessions chief archives: whether each may end, its run's end logged, its worktrees unlocked.
module App.Shell.ChiefArchive (
    chiefArchive,
    chiefArchiveDead,
) where

import App.Shell.ChiefLog (chiefHere, noteActed)
import App.Shell.Commit (
    Loaded (..),
    Stamp (..),
    Written (..),
    byChief,
    commit,
    explainIn,
 )
import App.Shell.HookAnswer (observedInSession)
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell, Told (..), orStop, outageAware, refusalAware)
import App.Shell.Replay (lineageOf, memberOf)
import App.Store.Log qualified as Log
import Control.Exception (IOException)
import Control.Monad qualified as Monad
import Data.Bifunctor (bimap)
import Data.Bifunctor qualified as Bifunctor
import Data.Either (fromRight, isRight, partitionEithers)
import Data.Foldable (for_)
import Data.Functor ((<&>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Effectful (Eff, (:>))
import Effectful.Error.Static (runErrorNoCallStack, throwError)
import Effectful.Exception (try)
import Engine.Run.Stored.Child qualified as Event (Stop (..), StopCause (..))
import Engine.Run.Stored.Event (AgentLaunch (..), EngineEvent (..), Start (..))
import Numeric.Natural (Natural)
import Processes.Chief.Api (Lineage (..), archiveRefused)
import Processes.Chief.Api qualified as ChiefArchive (passJson)
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as Lineage
import Processes.Chief.Api qualified as LiveSessions (
    Listing (..),
 )
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent
import Processes.Chief.Effects.Sessions (liveSessions)
import Processes.Chief.Logic.ChiefArchive qualified as ChiefArchive
import Processes.Chief.Logic.DeadRuns qualified as DeadRuns
import Processes.Chief.Workflows.ReadNow (prStateOf)
import Processes.Hooks.Api qualified as Hook
import Processes.Hooks.Data.Stored.Observation qualified as Observation
import Run.Commands (reviveForm)
import Run.Event (Event (..), Source (..))
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console qualified as Console
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Show (onOneLine)
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (PrAddress (..), Sha, prAddress)
import Shared.Stored.StepArtifact qualified as Event (Url (..))
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))

{- | @state chief archive@: whether chief may end the session that leads the
run, as the one JSON object the wrapper reads; or, the session ended, the
worktrees chief locked for it unlocked and its end logged. After the end a run
another session took over still refuses, but no open work does: a worktree that
is not safe keeps its lock, and the line says so.
-}
chiefArchive ::
    (Shell es) => RunId -> Maybe ChiefArchive.Ended -> Eff es (Either Failure Text)
chiefArchive run ended = runErrorNoCallStack $ do
    (session, launched) <- orStop =<< chiefHere
    root <- orStop =<< lineageOf run
    aim <- orStop (refusedOn targetOf session root)
    bound <- traverse memberOf =<< Log.ofSession (ChiefArchive.leadingSession aim)
    let scope = ChiefArchive.scopeOf aim bound launched
    (prs, work) <- toEnd scope
    case ended of
        Nothing ->
            orStop . bimap archiveRefused ((<> "\n") . ChiefArchive.passJson) $
                ChiefArchive.gate scope prs work
        Just gone -> do
            kept <- unlockedOf scope work
            endObserved scope
            for_ (ChiefArchive.closedRoots scope) $ \closed ->
                noteActed
                    (ChiefEvent.Archived closed.state.run gone.session)
                    (Inbox.runKeys closed)
            pure (ChiefArchive.outputLine scope gone.how kept <> "\n")
  where
    targetOf = maybe ChiefArchive.target (ChiefArchive.endedTarget . (.session)) ended
    refusedOn check session = Bifunctor.first (archiveRefused . pure) . check session

{- | @state chief archive --dead@: every run 'DeadRuns.closable' closed, one
line each. The line is out before the next run is closed: no later sweep says
it again, should this one be cut short. A failure in one leaves the others to
go on.
-}
chiefArchiveDead :: (Shell es) => Eff es (Either Failure Told)
chiefArchiveDead = runErrorNoCallStack $ do
    (_, launched) <- orStop =<< chiefHere
    live <-
        liveSessions >>= \case
            LiveSessions.Whole live -> pure live
            LiveSessions.Partial why _ -> throwError (cannotJudge why)
    members <- traverse memberOf =<< Log.roots
    at <- Clock.now
    let dead = DeadRuns.deadRuns at live members
    told dead . partitionEithers <$> traverse (closing launched) dead.closable
  where
    closing launched aim =
        outageAware (refusalAware (closeDead launched aim)) >>= \case
            Left failure -> pure (Left (notClosed aim.named.state.run failure))
            Right (done, line) ->
                Right (DeadRuns.canRevive aim.named.state.start.flow done)
                    <$ (Console.out (line <> "\n") *> consumed aim done)
    consumed aim = \case
        DeadRuns.StoppedNow -> archived aim
        DeadRuns.WasOver -> archived aim
        DeadRuns.WentOn -> pure ()
    archived :: (Shell es) => DeadRuns.DeadRun -> Eff es ()
    archived aim =
        noteActed
            (ChiefEvent.Archived aim.named.state.run aim.session)
            (Inbox.runKeys aim.named)
    cannotJudge why =
        Failure
            BadInput
            "no run was closed: whether each session runs is not known"
            why
            (pure "end the session it names, then run chief archive --dead again")
    notClosed run failure =
        onOneLine
            ("failed " <> runIdText run <> ": " <> failure.what <> " - " <> failure.why)
            <> "\n"
    told dead = \case
        ([], []) ->
            Said $
                "no run to close, "
                    <> tshow (length dead.young)
                    <> " dead for less than "
                    <> DeadRuns.graceText
                    <> "\n"
        ([], revivable) -> Said (reviveFix revivable)
        (failures, revivable) ->
            Partly
                Outage
                (reviveFix revivable)
                ( Text.concat failures
                    <> "fix: run chief archive --dead again: it closes those left\n"
                )
    reviveFix revivable
        | or revivable =
            "fix: to bring one back: " <> reviveForm "<run>" Nothing <> "\n"
        | otherwise = ""

{- | One dead run closed, as 'Outcome' says, and its line. Its worktrees, and
those of the runs below it, are unlocked first, then its session's end and its
stop are logged in one append, so the next sweep finishes one cut short: a run
over whose session's end is logged is dead no more. It is read again before the
unlock, and once more under the lock of the append, as its user may have resumed
it since it was judged. No run beside it is written to or loses its worktree's
lock, though the same session leads it.

Known gap: git's unlock is outside the store's lock, so a run resumed during it
is left alone with its worktree unlocked. A run below it that goes on during the
unlock while the closed one logs nothing is not seen: a session resumed logs its
start there first.
-}
closeDead ::
    (Shell es) =>
    [AgentLaunch] ->
    DeadRuns.DeadRun ->
    Eff es (Either Failure (DeadRuns.Outcome, Text))
closeDead launched aim = runErrorNoCallStack $ do
    let scope = ChiefArchive.treeOf aim.named aim.session launched
    (prs, work) <- toEnd scope
    found <- orStop =<< lineageOf run
    let said kept done = (done, DeadRuns.outcomeLine found prs kept done)
    if DeadRuns.asJudged aim found
        then do
            kept <- unlockedOf scope work
            said kept <$> (orStop =<< onLog (closed found) run)
        else pure (said [] DeadRuns.WentOn)
  where
    run = aim.named.state.run
    closed found stamp loaded
        | DeadRuns.asJudged aim (Lineage loaded.logged loaded.state found.children) =
            either
                (([],) . Left . explainIn loaded.g loaded.state)
                (bimap (map (.envelope)) Right)
                (closedBy stamp loaded)
        | otherwise = ([], Right DeadRuns.WentOn)
    closedBy stamp loaded = do
        (ended, after) <-
            commit (Stamp stamp.ts stamp.head (Just aim.session)) loaded (endOf loaded)
        if State.over after.state
            then Right (ended, DeadRuns.WasOver)
            else do
                -- By chief's session: a later line of the dead one would undo its end.
                (stop, _) <-
                    commit
                        stamp
                        after
                        [
                            ( Cli
                            , OfEngine (Stopped (Event.Stop Event.ClosedByChief (DeadRuns.closeWhy aim)))
                            )
                        ]
                Right (ended <> stop, DeadRuns.StoppedNow)
    endOf loaded =
        [ ( Cli
          , Observed (Observation.SessionEnded Observation.EndedByChiefsClose Nothing)
          )
        | not (Lineage.endClosedIn loaded.logged aim.session)
        ]

-- | The PRs and the worktrees of the scope as they are now.
toEnd ::
    (Shell es) =>
    ChiefArchive.Scope ->
    Eff
        es
        ( [(Event.Url, ChiefArchive.PrState)]
        , Map AbsPath ChiefArchive.LocalWork
        )
toEnd scope = do
    prs <- traverse (\url -> (url,) <$> prStateOf url) (ChiefArchive.prsToAsk scope)
    work <-
        Map.fromList
            <$> traverse
                (\place -> (place.path,) <$> localWorkAt (mergedHeads prs) place)
                (ChiefArchive.placesToCheck scope)
    pure (prs, work)
  where
    mergedHeads prs =
        [ (sha, pr.number)
        | (url, ChiefArchive.PrMerged sha) <- prs
        , Just pr <- [prAddress url]
        ]

-- | The session's end logged, unless it is.
endObserved :: (Shell es) => ChiefArchive.Scope -> Eff es ()
endObserved scope = Monad.unless (ChiefArchive.endLogged scope) $ do
    at <- Clock.now
    observedInSession
        (encodeUtf8 (Hook.archivedInput session at))
        (Just session)
        (pure (Observation.SessionEnded Observation.EndedOtherwise Nothing))
        >>= Console.err
  where
    session = ChiefArchive.sessionOf scope

{- | The session's worktrees unlocked, but for these, each with why it stays
locked or the work it holds.
-}
unlockedOf ::
    (Shell es) =>
    ChiefArchive.Scope ->
    Map AbsPath ChiefArchive.LocalWork ->
    Eff es [(AbsPath, ChiefArchive.Kept)]
unlockedOf scope work = do
    uses <- Map.fromList <$> traverse (\path -> (path,) <$> useOf path) standing
    theirs <- Map.fromList <$> traverse runsOf (ChiefArchive.sharers scope)
    let decided = ChiefArchive.unlocks scope work uses theirs
    failed <- catMaybes <$> traverse unlocked decided.unlock
    pure (decided.kept <> failed)
  where
    runsOf sharer =
        (sharer.session,) <$> (traverse memberOf =<< Log.ofSession sharer.session)
    standing = [path | (path, found) <- Map.toList work, found /= ChiefArchive.LeftOut]
    useOf path =
        ChiefArchive.Use
            <$> lockOn path
            <*> (traverse memberOf =<< Log.activeAt (absPathText path))
    lockOn path =
        gitIn path (Git.lockAt (absPathText path)) <&> \case
            Left why -> ChiefArchive.LockUnreadable why
            Right Git.NotLocked -> ChiefArchive.NotLocked
            Right Git.LockedNoReason -> ChiefArchive.LockedOtherwise Nothing
            Right (Git.LockedFor reason)
                | reason == byChief -> ChiefArchive.LockedByChief
                | otherwise -> ChiefArchive.LockedOtherwise (Just (reasonText reason))
    unlocked path =
        gitIn path (Git.worktreeUnlock byChief (absPathText path)) <&> \case
            Left why -> Just (path, ChiefArchive.UnlockFailed why)
            Right Git.Unlocked -> Nothing
            Right Git.WasNotLocked -> Nothing
            Right (Git.KeptLocked reason) ->
                Just (path, ChiefArchive.NotChiefs (reasonText <$> reason))
    reasonText (Git.LockReason reason) = reason

{- | What only this worktree holds, given the heads of merged PRs. A head this
repository cannot get is no head of its own PRs, so it is left out.
-}
localWorkAt ::
    (Git :> es, RoFileSystem :> es) =>
    [(Sha, Natural)] -> ChiefArchive.Place -> Eff es ChiefArchive.LocalWork
localWorkAt merged place =
    FileSystem.exists (absPathText place.path) >>= \case
        False -> pure ChiefArchive.LeftOut
        True -> either ChiefArchive.Unreadable id <$> gitIn place.path (Right <$> looked)
  where
    looked = case place.check of
        ChiefArchive.IfThere -> held
        ChiefArchive.IfLinked ->
            checkout >>= \case
                Just ChiefArchive.LinkedWorktree -> held
                Just ChiefArchive.MainCheckout -> pure ChiefArchive.LeftOut
                Nothing -> pure ChiefArchive.LeftOut
    -- A main checkout's own git dir is the repo's common one. None outside a repo.
    checkout = do
        top <- Git.toplevel
        fmap (checkoutOf (fromRight "" top </> ".git")) <$> Git.commonDir
    checkoutOf ownDir common
        | common == ownDir = ChiefArchive.MainCheckout
        | otherwise = ChiefArchive.LinkedWorktree
    held = do
        here <- Monad.filterM (fmap isRight . fetched) merged
        Git.localWork (map fst here) >>= \case
            Git.NoLocalWork -> pure ChiefArchive.NoLocalWork
            Git.Holds what -> pure (ChiefArchive.Holds what)
            Git.NoRemote ->
                ChiefArchive.NoRemote . fromMaybe ChiefArchive.LinkedWorktree <$> checkout
            Git.Unreadable why -> pure (ChiefArchive.Unreadable why)
    fetched (sha, number) = Git.fetchCommit sha (Git.PullHead number)

-- | What git answers in this worktree, or why it could not be entered or git not run.
gitIn ::
    (RoFileSystem :> es) =>
    AbsPath -> Eff es (Either Text a) -> Eff es (Either Text a)
gitIn path ask =
    try (FileSystem.inDirectory (absPathText path) ask)
        <&> either (\(e :: IOException) -> Left (tshow e)) id
