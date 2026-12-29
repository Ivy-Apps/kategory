-- | @state roadmap@, and chief's acts and drafts on the roadmap's items.
module App.Shell.Roadmap (
    roadmapShown,
    roadmapEdited,
    roadmapTaken,
    chiefActedOnItem,
    chiefDraftedItem,
    onChiefsItem,
    itemRefused,
    stopsNotDone,
) where

import App.Command (CommandRefusal (..))
import App.Shell.ChiefLog (onChiefLog)
import App.Shell.Commit (
    Loaded (..),
    Stamp,
    explainIn,
    explainedIn,
    loggedAll,
    loggedOr,
    recordedLines,
 )
import App.Shell.OnRun (onRun, orNoRun)
import App.Shell.PlanOf (untaken)
import App.Shell.Program (Shell)
import App.Shell.Reading (NoneStored (..), StoredArtifact (..), artifactOf)
import App.Shell.Replay (replayedRun, runHere, startSessions, unreadRefusal)
import App.Store.Log (Log)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api qualified as Roadmap
import Processes.Chief.Workflows.Failing (orStop)
import Processes.Chief.Workflows.GitHub (gitHubTells)
import Processes.Hooks.Data.Stored.Observation qualified as Observation
import Processes.RoadmapCommands.Api qualified as Roadmap (
    BriefFault (..),
    ChiefAct,
    EditStop (..),
    InputRefusal,
    TakeStop (..),
    TypedEdit,
    actEvent,
    briefNotStored,
    editEvents,
    endedStarts,
    listLines,
    readItem,
    takeEvents,
    takenLines,
    typedBrief,
 )
import Processes.RoadmapStart.Api qualified as RoadmapStart
import Processes.Steps.Api qualified as Steps
import Run.Event (Envelope, Source (..))
import Run.Event qualified as Event
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Github qualified as Gh
import Shared.FixLine (commented)
import Shared.Github.Answer (NotDone, classify)
import Shared.Repaired (Repair (..), Repaired (..), repairLine)
import Shared.Stored.Id (EventRef (..), RunId)
import Shared.Stored.StepArtifact (PrAddress, Repo, shellWord, urlText)
import Shared.Stored.StepArtifact qualified as Artifact

-- | @state roadmap@: the items in order, each with where it stands.
roadmapShown :: (Shell es) => Eff es (Either Failure Text)
roadmapShown = runExceptT $ do
    roadmap <- ExceptT (orNoRun <$> onRun (\_ run -> ([], Right run.state.roadmap)))
    Text.unlines . Roadmap.listLines roadmap <$> lift (startSessions roadmap)

{- | An add, change or drop, saved whole or not at all, each repair of its flags
logged beside it. Refused, it logs nothing and shows the repairs.
-}
roadmapEdited :: (Shell es) => Roadmap.TypedEdit -> Eff es (Either Failure Text)
roadmapEdited edit = do
    -- Read before the lock, and judged after the flags.
    brief <- maybe (pure (Right ())) briefStored (Roadmap.typedBrief edit)
    onLedRun $ \stamp run ->
        let (repairs, made) = Roadmap.editEvents run.state.roadmap edit
         in roadmapSaved stamp run repairs $
                (toList <$> Bifunctor.first (roadmapStopped run) made)
                    <* Bifunctor.first ($ run) brief
  where
    briefStored ref =
        artifactOf ref <&> \case
            Right (StoredFile _) -> Right ()
            Right (StoredUrl _) -> Left (unusable ref Roadmap.AtUrl)
            Left (BytesUnstored _) -> Left (unusable ref Roadmap.BytesNotKept)
            Left (NoArtifact why) -> Left (unusable ref (Roadmap.NotAnArtifact why))
            Left (LogUnread unread) -> Left (const (unreadRefusal ref.run unread))
    unusable ref fault run =
        explainedIn run . RoadmapInputRefused $
            Roadmap.briefNotStored run.state.roadmap edit ref fault

-- | @state roadmap take@: the new items of the other run and their parks, in one append.
roadmapTaken :: (Shell es) => RunId -> Eff es (Either Failure Text)
roadmapTaken from =
    runHere >>= \case
        Just own | own == from -> onLedRun $ \_ run -> refusing run Roadmap.OwnRoadmap
        _ -> runExceptT $ do
            theirs <- (.roadmap) <$> ExceptT (replayedRun from)
            ExceptT . onLedRun $ \stamp run ->
                let mine = run.state.roadmap
                 in case Roadmap.take theirs mine of
                        Left refusal -> refusing run (Roadmap.NotTaken refusal)
                        Right taken ->
                            (Text.unlines (Roadmap.takenLines from theirs mine taken) <$)
                                <$> loggedOr
                                    (notLogged run)
                                    stamp
                                    run
                                    (map ((Cli,) . Event.Roadmap) (Roadmap.takeEvents taken))
  where
    refusing run = ([],) . Left . explainedIn run . RoadmapTakeRefused from
    notLogged run =
        explainedIn run . \case
            -- Any run logs the adds, so it is a park that this run may not log.
            State.NotChiefsRun -> RoadmapTakeRefused from Roadmap.BringsPark
            refusal -> StepRefused (Steps.ByFold refusal)

-- | @state chief roadmap@: chief's act on the item of this name, in chief's run.
chiefActedOnItem ::
    (Shell es) => Text -> Roadmap.ChiefAct -> Eff es (Either Failure Text)
chiefActedOnItem item act = runExceptT $ do
    before' <- ExceptT (onChiefLog (\_ run _ -> ([], Right run.state.roadmap)))
    ended <- lift (Roadmap.endedStarts <$> startSessions before')
    ExceptT . onChiefLog $ \stamp run _ ->
        let (repairs, made) = Roadmap.actEvent ended run.state.roadmap item act
            leftAt =
                Text.unlines
                    [ "left open at head " <> Artifact.shaText sha
                    | Right (Roadmap.PrLeftOpen _ sha _) <- [made]
                    ]
         in fmap (<> leftAt)
                <$> roadmapSaved
                    stamp
                    run
                    repairs
                    (pure <$> Bifunctor.first (roadmapStopped run) made)

{- | @state chief roadmap draft@: the item's empty draft pull request, opened on
GitHub and set on the item. A run again makes only what is missing. An item
that has a pull request is left as it is.
-}
chiefDraftedItem :: (Shell es) => Text -> Repo -> Eff es (Either Failure Text)
chiefDraftedItem name repo = fmap told <$> onChiefsItem name (const (draftOf repo))
  where
    told (pr, saved) =
        saved <> "its pull request: " <> urlText (Artifact.prUrl pr) <> "\n"

{- | What this makes of the item of chief's roadmap that has this name, and what
its save tells. The events it hands back are logged once it is done, each repair
of the name with them. Where it stops, nothing is logged and the repairs are shown.
-}
onChiefsItem ::
    (Shell es) =>
    Text ->
    (Loaded -> Roadmap.Item -> Eff (Error Failure : es) (a, [Roadmap.RoadmapEvent])) ->
    Eff es (Either Failure (a, Text))
onChiefsItem name act = runExceptT $ do
    before' <- ExceptT (onChiefLog (\_ run _ -> ([], Right run)))
    let named = Roadmap.readItem before'.state.roadmap name
    done <-
        lift . runErrorNoCallStack $ act before' =<< orStop (itemFound before' named)
    saved <- ExceptT . onChiefLog $ \stamp run _ ->
        roadmapSaved stamp run (foldMap (toList . (.repair)) named) (snd <$> done)
    (,saved) . fst <$> except done

{- | The roadmap's item of this name, as read. A dropped item reads too: it is
refused here, before GitHub makes anything.
-}
itemFound ::
    Loaded ->
    Either Roadmap.InputRefusal (Repaired Roadmap.ItemId) ->
    Either Failure Roadmap.Item
itemFound run named = do
    item <- Bifunctor.first (roadmapStopped run . Roadmap.NotRead) named
    Bifunctor.first
        (itemRefused run)
        (Work.known Roadmap.kind item.value run.state.roadmap)

-- | Why the roadmap's order of items refuses this.
itemRefused :: Loaded -> Work.Refusal Roadmap.ItemId -> Failure
itemRefused run =
    explainIn run.g run.state . State.RoadmapRefused . Roadmap.ItemGraph

-- | The item's pull request, and what to log of it: nothing when the item has it already.
draftOf ::
    (Error Failure :> es, Shell es) =>
    Repo -> Roadmap.Item -> Eff es (PrAddress, [Roadmap.RoadmapEvent])
draftOf repo item = case item.pr of
    Just pr -> pure (pr, [])
    Nothing -> do
        branch <- allowed =<< RoadmapStart.draftBranch Git.branchNamed item.role item.id
        shown <-
            orStop . Bifunctor.first unread
                =<< gitHubTells (RoadmapStart.shownQuery repo branch) RoadmapStart.parseShown
        pr <-
            goOn branch shown =<< allowed (RoadmapStart.firstStep item.id branch shown)
        pure (pr, [Roadmap.ItemPrSet item.id pr])
  where
    allowed ::
        (Error Failure :> es') => Either RoadmapStart.DraftRefusal a -> Eff es' a
    allowed = orStop . Bifunctor.first (draftRefused repo again)
    goOn branch shown = \case
        RoadmapStart.LogPull pr -> pure pr
        RoadmapStart.Send post -> do
            result <- uncurry Gh.restPost (RoadmapStart.postOf item branch shown post)
            case classify result of
                Left notDone -> stopsNotDone stopped notDone
                Right response ->
                    goOn branch shown
                        =<< orStop
                            (Bifunctor.first stopped (RoadmapStart.stepAfter shown.repo post response))
    unread why = stopped ("not read, nothing made: " <> why)
    stopped why =
        Failure
            Outage
            ("the draft of " <> Roadmap.itemIdText item.id)
            why
            (pure (again `commented` "it makes only what is missing"))
    again =
        Text.unwords
            [ "chief roadmap draft"
            , shellWord (Roadmap.itemIdText item.id)
            , "--repo " <> Artifact.repoText repo
            ]

-- | Ends in this failure, told why GitHub did not do the write.
stopsNotDone ::
    (Clock :> es, Error Failure :> es) => (Text -> Failure) -> NotDone -> Eff es a
stopsNotDone stopped notDone = do
    at <- Clock.now
    throwError (stopped (RoadmapStart.notDoneText at notDone))

-- | Why no draft is opened, with the command to run again. Nothing was made in either case.
draftRefused :: Repo -> Text -> RoadmapStart.DraftRefusal -> Failure
draftRefused repo again = \case
    RoadmapStart.NoBranchName name ->
        Failure
            BadInput
            ("branch " <> name)
            "git takes no branch of this name, or a 10x item's name makes no epic of it"
            ( ("state roadmap add --help" `commented` "add the item again under a plainer id")
                :| ["state roadmap drop --help" `commented` "then drop this one"]
            )
    RoadmapStart.BranchTaken branch closed ->
        Failure
            BadInput
            ("branch " <> Artifact.branchText branch)
            "it holds other work than the item's empty commit, and has no open pull request"
            (openedFrom branch closed :| [again `commented` "once the pull request is open"])
  where
    openedFrom branch = \case
        Just pr ->
            ("gh pr reopen " <> urlText (Artifact.prUrl pr))
                `commented` "only if that work is the item's"
        Nothing ->
            Text.unwords
                [ "gh pr create --draft"
                , "--head " <> shellWord (Artifact.branchText branch)
                , "--repo " <> Artifact.repoText repo
                ]
                `commented` "only if that work is the item's"

-- | The worktree's run, locked for a command of the session that leads it.
onLedRun ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es, RoFileSystem :> es) =>
    (Stamp -> Loaded -> ([Envelope], Either Failure a)) -> Eff es (Either Failure a)
onLedRun act =
    orNoRun
        <$> onRun (\stamp run -> maybe (act stamp run) (([],) . Left) (untaken stamp run))

{- | These events of the roadmap and each repair of what was typed, saved whole
or not at all. Refused, it logs nothing and shows the repairs.
-}
roadmapSaved ::
    Stamp ->
    Loaded ->
    [Repair] ->
    Either Failure [Roadmap.RoadmapEvent] ->
    ([Envelope], Either Failure Text)
roadmapSaved stamp run repairs made =
    Bifunctor.second (Bifunctor.bimap refused ((told <>) . recordedLines . fst)) $
        either (([],) . Left) (loggedAll stamp run . map (Cli,) . events) made
  where
    told = Text.unlines (map repairLine repairs)
    refused failure = failure {shown = told <> failure.shown}
    events changes = map repaired repairs <> map Event.Roadmap changes
    repaired repair =
        Event.Observed . Observation.InputRepaired $
            Observation.InputRepair
                (Observation.FlagName repair.flag)
                repair.given
                repair.form

roadmapStopped :: Loaded -> Roadmap.EditStop -> Failure
roadmapStopped run =
    explainedIn run . \case
        Roadmap.NotRead refusal -> RoadmapInputRefused refusal
        Roadmap.NotMade refusal -> RoadmapEditRefused refusal
