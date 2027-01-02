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
    stillChief,
 )
import App.Shell.Commit (Loaded (..), keptEvents, loggedOnRun)
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell)
import App.Shell.Replay (replayed)
import App.Shell.RoadmapMerge (handedOverByItem, notHeldByRoadmap)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (for_)
import Data.Functor (($>))
import Data.List (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Engine.Run.Stored.Event (Start (..))
import Facts.Notes.Api (Instruction (..), NoteEvent (..))
import Facts.Roadmap.Api qualified as Roadmap
import Numeric.Natural (Natural)
import Processes.Chief.Api (
    Change (..),
    Found,
    HandedBy (..),
    HandedPr (..),
    HeldPr (..),
    ItemKey,
    Judged (..),
    Mergeable (..),
    PrClaim (..),
    PullRead (..),
    foundIn,
    mergeFailed,
    mergeRefused,
    mergeRefusedText,
    mergeUnexplained,
    mergedLine,
    notHandedOver,
    prKey,
    repoNotNamed,
    wordsText,
 )
import Processes.Chief.Api qualified as ChiefEvent
import Processes.Chief.Api qualified as ChiefMerge
import Processes.Chief.Api qualified as CloseIssue
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as Reads
import Processes.Chief.Api qualified as Waiting
import Processes.Chief.Workflows.ChiefMerge (changeSince)
import Processes.Chief.Workflows.CloseIssue (closeOnGitHub, issueAt, postReason)
import Processes.Chief.Workflows.Failing (orStop)
import Processes.Chief.Workflows.ReadNow (readPull)
import Processes.Chief.Workflows.Runs (Runs (..), membersOf)
import Run.Event (Envelope (..), Event (..))
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Github qualified as Gh
import Shared.FixLine (commented)
import Shared.FixLine qualified as FixLine
import Shared.Show (utf8Bytes)
import Shared.Stored.StepArtifact (NonBlank, PrAddress (..))
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Tier (Tier (..))
import Shared.Stored.Words (tshow)
import System.FilePath ((</>))

{- | @state chief merge@: merge the PR at the head this call read, if it reads
as approved then, or as ready where GitHub decides ('ChiefMerge.verdict'), and
the roadmap does not hold it. A run of the user's handed it over, or an item of
chief's roadmap where no run holds it. A change since the approval is written to
a file first, for chief to judge.
-}
chiefMerge ::
    (Shell es) => PrAddress -> Maybe Judged -> Eff es (Either Failure Text)
chiefMerge pr judged = runErrorNoCallStack $ do
    runs <- orStop =<< foldedRuns Nothing
    let held =
            find ((== prKey url) . prKey . (.url) . snd)
                . Waiting.usersPrs
                . membersOf
                $ runs
    case held of
        Just (root, byRun) ->
            let handed = HandedPr (ByRun root) byRun.url
             in case byRun.claim of
                    PrMerged -> mergeBy ChiefMerge.verdictOnceLogged runs handed
                    PrReady -> mergeBy (ChiefMerge.verdict judged) runs handed
                    PrWorking -> throwError (notHandedOver url)
                    PrSetAside -> throwError (notHandedOver url)
        Nothing -> mergeBy (ChiefMerge.verdict judged) runs =<< handedOverByItem pr runs
  where
    url = Artifact.prUrl pr
    mergeBy verdict runs handed = do
        now' <- handedPullNow url runs handed
        case verdict now'.approver (foundIn now') of
            ChiefMerge.Refuse why -> throwError . mergeRefused url . mergeRefusedText $ why
            ChiefMerge.AlreadyMerged head' -> pure (mergedLine url head')
            ChiefMerge.MayMerge mergeable -> do
                -- Without the lock: a log that cannot be written stops no merge.
                (_, chief) <-
                    orStop (replayed (NonEmpty.head runs.chiefLog).run runs.chiefLog)
                let item = Roadmap.itemOfPr pr chief.roadmap
                for_ item $
                    notHeldByRoadmap pr (membersOf runs) mergeable.head chief.roadmap
                change <-
                    orStop
                        . Bifunctor.first (mergeFailed url . ("its change could not be read: " <>))
                        =<< changeSince
                            pr.repo
                            (membersOf runs)
                            now'.mainHeads
                            (ChiefMerge.commitsOf mergeable)
                changeJudged pr judged mergeable change
                -- The keys as the watch showed them: once merged, GitHub tells another state.
                mergeNow
                    url
                    runs
                    handed
                    mergeable
                    (mergeRecord mergeable.authority item (State.autonomousNow chief))
                    (itemsShowing handed (foundIn now'))

-- | The watch's items of the PR. The roadmap's own events settle those of an item.
itemsShowing :: HandedPr -> Found -> [ItemKey]
itemsShowing handed found = case handed.by of
    ByRun root -> Inbox.pullKeys (PullRead root handed.url found)
    ByItem -> []

{- | Why the merge is right: what allowed it, the PR's item if it has one, and
the mode's line if it is on.
-}
mergeRecord ::
    ChiefEvent.MergeAuthority ->
    Maybe Roadmap.ItemId ->
    Maybe Natural ->
    ChiefEvent.MergeRecord
mergeRecord authority item mode =
    ChiefEvent.MergeRecord
        { authority
        , mergedAs = maybe ChiefEvent.OutsideRoadmap ChiefEvent.AsItem item
        , mode = maybe ChiefEvent.WithUser ChiefEvent.Autonomous mode
        }

{- | What chief said with @--judged@ of the change since the approval, or of a
head nobody approved, noted: a change it did not judge ends the merge.
-}
changeJudged ::
    (Error Failure :> es, Shell es) =>
    PrAddress -> Maybe Judged -> Mergeable -> Maybe Change -> Eff es ()
changeJudged pr judged mergeable change = case ChiefMerge.going mergeable.authority judged change of
    ChiefMerge.MergeNow -> pure ()
    ChiefMerge.NoteThenMerge why -> orStop =<< noteJudged pr mergeable why
    ChiefMerge.AskJudged unjudged -> throwError =<< askJudged pr mergeable unjudged

{- | The merge at the head that was read, then what a new read of the PR tells of
it. One that landed is logged in chief's run, with the items its approval showed.
-}
mergeNow ::
    (Error Failure :> es, Shell es) =>
    Artifact.Url ->
    Runs ->
    HandedPr ->
    Mergeable ->
    ChiefEvent.MergeRecord ->
    [ItemKey] ->
    Eff es Text
mergeNow url runs handed mergeable why approved = do
    gh <- Gh.prMerge handed.url head'
    after' <- handedPullNow url runs handed
    case ChiefMerge.landed after'.approver head' (foundIn after') of
        ChiefMerge.Landed ->
            (wordsText mergeable.words <> mergedLine url head')
                <$ noteActed (ChiefEvent.Merged url head' (ChiefEvent.Recorded why)) approved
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
    head' = mergeable.head

-- | Where the PR handed over stands on GitHub now, or the failure that it did not tell.
handedPullNow ::
    (Error Failure :> es, Shell es) =>
    Artifact.Url -> Runs -> HandedPr -> Eff es (Reads.Replied Found)
handedPullNow url runs handed =
    orStop
        . Bifunctor.first (mergeFailed url . ("GitHub did not tell where it stands: " <>))
        =<< readPull runs handed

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
        let file = notes </> ChiefMerge.changeFile pr (ChiefMerge.commitsOf mergeable)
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
                    , "size: " <> tshow (utf8Bytes change.patch) <> " bytes"
                    ]
                    <> change.stat
                    <> wordsText mergeable.words
            , fixes =
                pure
                    ( Text.unwords
                        [ "chief merge"
                        , url
                        , "--judged"
                        , Artifact.shaText mergeable.head
                        , FixLine.slot FixLine.WhySlot
                        ]
                        `commented` "once you read the whole change"
                    )
            }

-- | What chief said of the head, on its run's log: once, however often it is said.
noteJudged ::
    (Shell es) => PrAddress -> Mergeable -> NonBlank -> Eff es (Either Failure ())
noteJudged pr mergeable why = onChiefLog $ \stamp run _ ->
    if note `elem` [(topic, text) | OfNote (Noted topic text _ _) <- keptEvents run]
        then ([], Right ())
        else
            loggedOnRun
                stamp
                run
                (OfNote (uncurry Noted note mempty Useful))
  where
    note =
        ( "chief-merge"
        , ChiefMerge.judgedNote pr mergeable.authority mergeable.head why
        )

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
            (State.besidesMode loaded.state) =
            Right ()
        | otherwise = Left (repoNotNamed loaded.state.run repo)
