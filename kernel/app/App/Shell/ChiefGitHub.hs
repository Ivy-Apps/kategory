-- | What chief changes on GitHub: a PR merged, an issue closed.
module App.Shell.ChiefGitHub (
    chiefMerge,
    chiefCloseIssue,
) where

import App.Shell.ChiefLog (
    chiefRunHere,
    foldedRuns,
    noteActed,
    onChiefLog,
    readPulls,
    stillChief,
 )
import App.Shell.Commit (Loaded (..), keptEvents, loggedOnRun)
import App.Shell.Here (originRepoHere)
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell, orStop)
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.Functor (($>))
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Traversable (for)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Engine.Run.Stored.Event (Start (..))
import Facts.Notes.Api (Instruction (..), NoteEvent (..))
import Processes.Chief.Api (
    Change (..),
    PullNow (..),
    foundIn,
    mergeFailed,
    mergeRefused,
    mergeRefusedText,
    mergeUnexplained,
    mergedLine,
    repoNotNamed,
    wordsText,
 )
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as Reads
import Processes.Chief.Api qualified as Waiting
import Processes.Chief.Data.Stored.Event (ItemKey)
import Processes.Chief.Data.Stored.Event qualified as ChiefEvent
import Processes.Chief.Logic.ChiefMerge (
    Commits (..),
    Judged (..),
    Mergeable (..),
 )
import Processes.Chief.Logic.ChiefMerge qualified as ChiefMerge
import Processes.Chief.Logic.CloseIssue qualified as CloseIssue
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrClaim (..),
    prKey,
 )
import Processes.Chief.Workflows.CloseIssue (closeOnGitHub, issueAt, postReason)
import Processes.Chief.Workflows.Runs (Runs (..), membersOf)
import Run.Event (Event (..))
import Run.State (RunState (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Github qualified as Gh
import Shared.FixLine (commented)
import Shared.FixLine qualified as FixLine
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.StepArtifact (NonBlank, PrAddress (..), Repo)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))

{- | @state chief merge@: merge the PR at the head this call read, if it reads
as approved then ('ChiefMerge.verdict'). A change since the approval is
written to a file first, for chief to judge.
-}
chiefMerge ::
    (Shell es) => PrAddress -> Maybe Judged -> Eff es (Either Failure Text)
chiefMerge pr judged = runErrorNoCallStack $ do
    runs <- orStop =<< foldedRuns Nothing
    held <-
        maybe (throwError notHandedOver) pure
            . find ((== prKey url) . prKey . (.url) . snd)
            . Waiting.usersPrs
            . membersOf
            $ runs
    case (snd held).claim of
        PrMerged -> mergeBy ChiefMerge.verdictOnceLogged runs held
        PrReady -> mergeBy (ChiefMerge.verdict judged) runs held
        PrWorking -> throwError notHandedOver
        PrSetAside -> throwError notHandedOver
  where
    url = Artifact.prUrl pr
    notHandedOver = mergeRefused url "no run holds it handed over"
    mergeBy verdict runs held = do
        now' <- heldPullNow url runs held
        case verdict (foundIn now') of
            ChiefMerge.Refuse why -> throwError . mergeRefused url . mergeRefusedText $ why
            ChiefMerge.AlreadyMerged head' -> pure (mergedLine url head')
            ChiefMerge.MayMerge mergeable -> do
                change <-
                    orStop
                        . Bifunctor.first (mergeFailed url . ("its change could not be read: " <>))
                        =<< changeSince pr.repo (membersOf runs) now'.mainHeads mergeable.commits
                changeJudged pr judged mergeable change
                -- The keys as the watch showed them: once merged, GitHub tells another state.
                mergeNow url runs held mergeable (foldMap (Inbox.pullKeys . (.read)) now'.pulls)

{- | Chief's judgement of the change since the approval, noted if there is one: a
change it did not judge ends the merge.
-}
changeJudged ::
    (Error Failure :> es, Shell es) =>
    PrAddress -> Maybe Judged -> Mergeable -> Maybe Change -> Eff es ()
changeJudged pr judged mergeable change = case ChiefMerge.going judged change of
    ChiefMerge.MergeNow -> pure ()
    ChiefMerge.NoteThenMerge why -> orStop =<< noteJudged pr mergeable.commits why
    ChiefMerge.AskJudged unjudged -> throwError =<< askJudged pr mergeable unjudged

{- | The merge at the head that was read, then what a new read of the PR tells of
it. One that landed is logged in chief's run, with the items its approval showed.
-}
mergeNow ::
    (Error Failure :> es, Shell es) =>
    Artifact.Url ->
    Runs ->
    (Lineage, HeldPr) ->
    Mergeable ->
    [ItemKey] ->
    Eff es Text
mergeNow url runs held mergeable approved = do
    gh <- Gh.prMerge (snd held).url head'
    after' <- heldPullNow url runs held
    case ChiefMerge.landed head' (foundIn after') of
        ChiefMerge.Landed ->
            (wordsText mergeable.words <> mergedLine url head')
                <$ noteActed (ChiefEvent.Merged url head') approved
        ChiefMerge.LandedOther other ->
            throwError . mergeFailed url $
                "it merged at another head, " <> Artifact.shaText other
        ChiefMerge.NotLanded state ->
            throwError . mergeRefused url $
                mergeRefusedText (ChiefMerge.NotApproved state)
                    <> " now (gh said: "
                    <> gh
                    <> ")"
        ChiefMerge.Unexplained -> throwError (mergeUnexplained url gh)
  where
    head' = mergeable.commits.head

-- | Where the held PR stands on GitHub now, or the failure that it did not tell.
heldPullNow ::
    (Error Failure :> es, Shell es) =>
    Artifact.Url -> Runs -> (Lineage, HeldPr) -> Eff es (Reads.Replied PullNow)
heldPullNow url runs held =
    orStop
        . Bifunctor.first (mergeFailed url . ("GitHub did not tell where it stands: " <>))
        =<< readPulls runs [held]

{- | Nothing: no change. Or why it cannot be told. It is read in a worktree of
the repository that still stands, wherever this is called.
-}
changeSince ::
    (Git :> es, RoFileSystem :> es) =>
    Repo ->
    [Member] ->
    [(Repo, Artifact.Sha)] ->
    Commits ->
    Eff es (Either Text (Maybe Change))
changeSince repo members mains commits
    | commits.approved == commits.head = pure (Right Nothing)
    | otherwise = case mains of
        [(_, main')] ->
            standing (ChiefMerge.worktreesOf repo members) >>= \case
                Nothing ->
                    pure (Left ("no worktree of " <> Artifact.repoText repo <> " stands here"))
                Just top -> FileSystem.inDirectory top (runErrorNoCallStack (readIn main'))
        _ -> pure (Left "its default branch's head is unknown")
  where
    standing [] = pure Nothing
    standing (path : more) = do
        let top = absPathText path
        there <- FileSystem.exists top
        origin <-
            if there then FileSystem.inDirectory top originRepoHere else pure Nothing
        if fmap Artifact.repoKey origin == Just (Artifact.repoKey repo)
            then pure (Just top)
            else standing more
    readIn main' = do
        for_ [commits.approved, commits.head, main'] $ \sha ->
            git (Git.fetchCommit sha Git.ShaOnOrigin)
        merged <-
            git (Git.mergeTree (Git.Reapply commits.approved commits.head main'))
        headTree <- git (Git.treeOf commits.head)
        for (ChiefMerge.changedFrom merged headTree) $ \tree ->
            let diff shape =
                    ChiefMerge.underConflicts merged
                        <$> git (Git.treeDiff shape tree commits.head)
             in Change <$> diff Git.Patch <*> diff Git.Stat
    git call = call >>= orStop

{- | The change in a file of chief's notes dir, and the call that merges once it
is judged: @chief@'s, as @state@ alone cannot ask whether a session is idle.
-}
askJudged ::
    (Shell es) => PrAddress -> Mergeable -> Change -> Eff es Failure
askJudged pr mergeable change =
    onChiefLog (\_ run _ -> ([], Right run.state.start.notes))
        >>= either pure written
  where
    url = Artifact.urlText (Artifact.prUrl pr)
    written notes = do
        let file = notes </> ChiefMerge.changeFile pr mergeable.commits
        FileSystem.createDirectory notes
        -- Atomic: its temp file, which only the owner can read, becomes this one.
        FileSystem.writeTextAtomic file change.patch
        pure (unjudged file)
    unjudged file =
        Showing
            { exit = BadInput
            , what = url
            , why = "its head changed since the approval, so nothing was merged"
            , shown =
                Text.unlines
                    [ "change: " <> Text.pack file
                    , "size: " <> tshow (BS.length (encodeUtf8 change.patch)) <> " bytes"
                    ]
                    <> change.stat
                    <> wordsText mergeable.words
            , fixes =
                pure
                    ( Text.unwords
                        [ "chief merge"
                        , url
                        , "--judged"
                        , Artifact.shaText mergeable.commits.head
                        , FixLine.slot FixLine.WhySlot
                        ]
                        `commented` "once you read the whole change"
                    )
            }

-- | That chief judged the change, on its run's log: once, however often it is said.
noteJudged ::
    (Shell es) => PrAddress -> Commits -> NonBlank -> Eff es (Either Failure ())
noteJudged pr commits why = onChiefLog $ \stamp run _ ->
    if note `elem` [(topic, text) | OfNote (Noted topic text _ _) <- keptEvents run]
        then ([], Right ())
        else
            loggedOnRun
                stamp
                run
                (OfNote (uncurry Noted note mempty Useful))
  where
    note = ("chief-merge", ChiefMerge.judgedNote pr commits why)

{- | @state chief close-issue@: the issue closed on GitHub, then its one public
line posted, in a repository an instruction in force names in chief's run. The
run is read under its lock, as another session may have taken it over since it
was found. An issue already closed succeeds and gets no line.
-}
chiefCloseIssue ::
    (Shell es) =>
    CloseIssue.Closing -> Eff es (Either Failure Text)
chiefCloseIssue closing = runErrorNoCallStack $ do
    run <- orStop =<< chiefRunHere
    orStop
        =<< onLog (\stamp loaded -> ([], stillChief stamp loaded *> mayClose loaded)) run
    issue <- issueAt closing.issue
    case issue.standing of
        CloseIssue.IsClosed -> pure (shown <> " is already closed: nothing posted\n")
        CloseIssue.InArchivedRepo ->
            refused
                "its repository is archived, so GitHub takes no change"
                "tell the user"
        CloseIssue.NoRightToClose ->
            refused
                "this GitHub account may not close it"
                "ask the user to close it, or to give this account the triage role"
        CloseIssue.CanClose -> do
            closeOnGitHub closing issue.id
            -- Before the comment: one that fails leaves the issue closed.
            noteActed (ChiefEvent.IssueClosed (CloseIssue.issueUrl closing.issue)) []
            postReason closing $> (shown <> " is closed, its reason posted\n")
  where
    repo = closing.issue.repo
    shown = CloseIssue.issueRefText closing.issue
    refused why = throwError . Failure BadInput shown why . pure
    mayClose loaded
        | any
            ((`CloseIssue.namedIn` repo) . verbatimText . (.text))
            loaded.state.instructions =
            Right ()
        | otherwise = Left (repoNotNamed loaded.state.run repo)
