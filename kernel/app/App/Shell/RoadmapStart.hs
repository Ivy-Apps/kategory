-- | @chief start item@: the start of a roadmap item's agent.
module App.Shell.RoadmapStart (chiefStartsItem) where

import App.Shell.ChiefLog (launchedOn)
import App.Shell.ChiefStart (roundBranches, roundPlacing)
import App.Shell.Commit (Loaded (..), explainIn, nextSeq)
import App.Shell.Here (newSession)
import App.Shell.Program (Shell, Told (..))
import App.Shell.Reading (storedArtifact)
import App.Shell.Replay (ownRunOf, startSessions)
import App.Shell.Roadmap (itemRefused, onChiefsItem, stopsNotDone)
import App.Store.Log (Log)
import Data.Bifunctor qualified as Bifunctor
import Data.Foldable (traverse_)
import Data.Functor ((<&>))
import Data.List (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, throwError)
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api qualified as Roadmap
import Processes.Chief.Api (
    OwnerAtWork (NobodyAtWork),
    PullsQuery (..),
    PullsReply (PullsRead),
    StartOn (..),
    gatesBehindConflict,
    launchText,
    overLimit,
    parsePulls,
    prUnread,
    pullsQueries,
    reviveOnceDead,
    roundRefused,
    seenAs,
    startRefused,
    stateUnder,
 )
import Processes.Chief.Api qualified as ChiefStart (
    Building (..),
    ItemStart (..),
    Lead,
    Role (..),
    RoundRefusal (..),
    itemPrompt,
    leadOf,
    maybeLive,
 )
import Processes.Chief.Api qualified as PullAnswer (PullAnswer (Told))
import Processes.Chief.Effects.Sessions (
    SessionState (..),
    Sessions,
    sessionState,
 )
import Processes.Chief.Workflows.ChiefStart (repositoryAt, roundPlaced)
import Processes.Chief.Workflows.Failing (orStop)
import Processes.Chief.Workflows.GitHub (gitHubTells)
import Processes.Chief.Workflows.ReadNow (approverNamed)
import Processes.Handover.Api qualified as Relay
import Processes.RoadmapCommands.Api qualified as Roadmap (endedStarts)
import Processes.RoadmapStart.Api qualified as RoadmapStart
import Processes.RoadmapStart.Workflows.Merging qualified as Merging
import Run.Caller qualified as Caller
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.FixLine (commented)
import Shared.Github.PullRequest (PrBranches (..))
import Shared.Show (onOneLine)
import Shared.Stored.Artifact (absPathText, pathText)
import Shared.Stored.Fuel (Fuel, fuelName)
import Shared.Stored.Id (EventRef (..), RunId, SessionId, sessionText)
import Shared.Stored.StepArtifact (
    PrAddress (..),
    nonBlankText,
    shellWord,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact

{- | @state chief start item@: an agent on the draft PR of a roadmap item, as
'chiefStartsNew' prints one. What the item builds on goes into the PR's branch
on GitHub before git places the worktree, so a start that ends in between is
finished by a rerun: GitHub answers that it holds those heads already.

It logs no launch and no building, as the session does not run yet: @state
chief launched@ logs both from the JSON.
-}
chiefStartsItem ::
    (Shell es) => ChiefStart.ItemStart -> Eff es (Either Failure Told)
chiefStartsItem asked =
    fmap (uncurry SaidWith)
        <$> onChiefsItem
            asked.item
            (\run item -> (,[]) <$> itemStarted asked run item)

{- | The start of this item's agent, as its launcher reads it. Every fact is
read, and every refusal made that can be, before the first merge on GitHub.
Only a conflict lets it go on with a head missing.
-}
itemStarted ::
    (Error Failure :> es, Shell es) =>
    ChiefStart.ItemStart -> Loaded -> Roadmap.Item -> Eff es Text
itemStarted asked run item = do
    ended <- Roadmap.endedStarts <$> startSessions roadmap
    atWork <- runAtWork ended (Roadmap.progressOf roadmap item.id)
    let allowed ::
            (Error Failure :> es') => Either RoadmapStart.StartRefusal a -> Eff es' a
        allowed = orStop . Bifunctor.first (startRefusal item atWork)
    startable <-
        maybe
            (throwError (itemRefused run (Work.Unknown item.id)))
            (allowed . RoadmapStart.mayStart item.pr)
            (Roadmap.standing ended roadmap item.id)
    lead <- orStop (Bifunctor.first otherFuel (itemLead item.role asked.fuel))
    title <-
        maybe (throwError (startRefused itemHelp subject Relay.titleRule)) pure $
            Relay.parseTitle ("Item " <> Roadmap.itemIdText item.id)
    _ <- orStop =<< storedArtifact item.brief
    (mainCheckout, repo) <- orStop =<< repositoryAt itemHelp asked.dir
    let onItem =
            StartOn
                { asking = itemHelp
                , subject = subject <> ", its PR " <> urlText (Artifact.prUrl startable.pr)
                }
    branches <- roundBranches onItem startable.pr repo
    shown <-
        orStop . Bifunctor.first (prUnread onItem.subject)
            =<< gitHubTells (RoadmapStart.shownQuery repo branches.head) RoadmapStart.parseShown
    leads <-
        allowed $
            RoadmapStart.leadOn
                shown.main.name
                branches
                item.role
    (path, placing) <- roundPlacing onItem asked.dir mainCheckout branches.head
    earlier <- launchedOn repo branches.head
    provenDead onItem.subject (ChiefStart.maybeLive earlier)
    planned <- withHidden onItem startable
    session <- newSession
    let building =
            ChiefStart.Building
                { item = item.id
                , bases = Map.keysSet (RoadmapStart.openHeads roadmap item)
                }
    _ <- orStop (takesBuilding session building)
    let promptWith conflicts =
            orStop . Bifunctor.first tooLong
                $ ChiefStart.itemPrompt
                    session
                    repo
                    branches
                    lead
                    item.brief
                    item.id
                    item.issues
                $ RoadmapStart.startLines
                    RoadmapStart.StartBrief
                        { conflicts
                        , pr = planned.pr
                        , branch = branches.head
                        , cause = planned.cause
                        , lead = leads
                        }
    -- One too long even with no conflict to name is refused before GitHub changes.
    _ <- promptWith []
    merged <-
        Merging.mergeAll
            (uncurry Gh.restPost . RoadmapStart.mergeOf shown.repo branches.head)
            (RoadmapStart.baseHeads shown.main.sha roadmap item)
    conflicts <- case merged of
        Merging.AllIn Merging.NewCommits -> pure []
        Merging.AllIn Merging.NothingNew ->
            [] <$ allowed (RoadmapStart.mayBringNothing roadmap item planned)
        Merging.ConflictAt first left -> pure (first : left)
        Merging.Stopped notDone -> stopsNotDone stopped notDone
    prompt <- promptWith conflicts
    worktree <-
        FileSystem.inDirectory
            (absPathText asked.dir)
            (roundPlaced path branches.head placing)
    pure
        . launchText session title repo worktree prompt earlier branches.head Nothing
        $ Just building
  where
    roadmap = run.state.roadmap
    -- The log judges the bases only once the session runs, after the merges.
    takesBuilding session building =
        Bifunctor.first (explainIn run.g run.state . State.RoadmapRefused) $
            Roadmap.decide
                (EventRef run.state.run (nextSeq run))
                (Roadmap.ItemBuilding building.item session building.bases)
                roadmap
    subject = "item " <> Roadmap.itemIdText item.id
    otherFuel fixed =
        startRefused
            itemHelp
            ("--fuel " <> fuelName asked.fuel)
            ( "the Fuel of a "
                <> Roadmap.roleText item.role
                <> " is always "
                <> fuelName fixed
            )
    tooLong size =
        startRefused
            "state roadmap change --help"
            subject
            (overLimit size <> ": name fewer issues on the item")
    stopped why =
        Failure Outage ("the start of " <> subject) why . pure $
            Text.unwords
                [ "chief start item"
                , shellWord (Roadmap.itemIdText item.id)
                , "--repo " <> shellWord (pathText asked.dir)
                , "--fuel " <> fuelName asked.fuel
                ]
                `commented` "it does only what is missing"

itemHelp :: Text
itemHelp = "chief start item --help"

{- | Refused unless each of these sessions is proven dead, as its launcher asks
again before the start: a merge would change the branch under a live agent.
-}
provenDead ::
    (Error Failure :> es, Sessions :> es) => Text -> [SessionId] -> Eff es ()
provenDead subject = traverse_ $ \session ->
    let named = "session " <> sessionText session
        refused why = throwError . Failure BadInput subject why . pure
        stillWorks =
            refused
                (named <> " still works on this")
                "message that session, or end it first"
     in sessionState session >>= \case
            Dead -> pure ()
            Idle -> stillWorks
            AtWork _ -> stillWorks
            CannotTell why ->
                refused
                    ("cannot tell whether " <> named <> " still works on this: " <> why)
                    "run the same command again"

-- | The start, for what the conflict the watch saw hides, if that is work for an agent.
withHidden ::
    (Environment :> es, Error Failure :> es, Gh :> es, RoFileSystem :> es) =>
    StartOn -> RoadmapStart.Planned -> Eff es RoadmapStart.Planned
withHidden on start
    | not (RoadmapStart.onlyConflicts start.cause) = pure start
    | otherwise = do
        named <- approverNamed
        reply <-
            orStop . Bifunctor.first (prUnread on.subject)
                =<< gitHubTells query.request (parsePulls query.numbers)
        case [ gatesBehindConflict named facts pull
             | PullsRead facts answers <- [reply]
             , (_, PullAnswer.Told pull) <- answers
             ] of
            [] -> throwError (roundRefused on ChiefStart.NoSuchPr)
            gated : _ ->
                -- Each earlier session is proven dead by now, and no live run holds the PR.
                pure $
                    RoadmapStart.behindConflict (seenAs (stateUnder NobodyAtWork gated)) start
  where
    query =
        NonEmpty.head (pullsQueries start.pr.repo (NonEmpty.singleton start.pr.number))

-- | The item's lead at this Fuel, or the one Fuel its role takes.
itemLead :: Roadmap.Role -> Fuel -> Either Fuel ChiefStart.Lead
itemLead role fuel = case ChiefStart.leadOf starts (Just fuel) of
    Left fixed
        | fixed == fuel -> ChiefStart.leadOf starts Nothing
        | otherwise -> Left fixed
    Right lead -> Right lead
  where
    starts = case role of
        Roadmap.Engineer -> ChiefStart.EngineerRole
        Roadmap.TenXEngineer -> ChiefStart.TenXRole

-- | The own run of the newest start that did not end, if it opened one that reads.
runAtWork ::
    (Log :> es) =>
    Map SessionId Roadmap.Ended -> Roadmap.Progress -> Eff es (Maybe RunId)
runAtWork ended = \case
    Roadmap.Landed _ -> pure Nothing
    Roadmap.Unmerged underway ->
        case find
            (`Map.notMember` ended)
            (map (.session) (Roadmap.allStarts underway.starts)) of
            Nothing -> pure Nothing
            Just session ->
                ownRunOf session <&> \case
                    Caller.OwnRun run -> Just run
                    Caller.OwnRunUnread -> Nothing
                    Caller.NoOwnRun -> Nothing

-- | Why the item gets no agent now, given the run still at work on it, if one is known.
startRefusal ::
    Roadmap.Item -> Maybe RunId -> RoadmapStart.StartRefusal -> Failure
startRefusal item atWork = \case
    RoadmapStart.StillAtWork ->
        refused
            "its agent is still at work"
            ( maybe
                ("chief sessions live" `commented` "find its session")
                reviveOnceDead
                atWork
            )
    RoadmapStart.ChecksStillRun ->
        refused
            "its PR's checks still run: start it once they ended"
            (onPr ("gh pr checks " <>))
    RoadmapStart.NeedsFirst needed ->
        refused ("it waits for " <> RoadmapStart.itemNames needed) seeRoadmap
    RoadmapStart.HasNoPr ->
        refused
            "it has no draft PR"
            ("chief roadmap draft " <> itemWord <> " --repo '<owner/name>'")
    RoadmapStart.ReadyToMerge ->
        refused
            "its PR can merge: nothing is left to build"
            (onPr ("chief merge " <>))
    RoadmapStart.IsParked parked ->
        refused
            ("it is parked: " <> parkedWhy parked)
            ("chief roadmap retry --help" `commented` "once what stopped it is gone")
    RoadmapStart.IsMerged -> refused "its PR is merged" seeRoadmap
    RoadmapStart.NothingToBring needed ->
        refused
            ( "its PR only conflicts with main, which goes in once "
                <> RoadmapStart.itemNames needed
                <> " merged: a start changes nothing until then"
            )
            seeRoadmap
    RoadmapStart.TargetsOther base defaultBranch ->
        refused
            ("its PR is to " <> Artifact.branchText base <> ", not to the default branch")
            ( onPr $ \url ->
                "gh pr edit "
                    <> url
                    <> " --base "
                    <> shellWord (Artifact.branchText defaultBranch)
            )
    RoadmapStart.NoEpicBranch branch ->
        refused
            ( "a 10x-engineer builds an epic, and its PR's branch "
                <> Artifact.branchText branch
                <> " names none, as epic-<name> does"
            )
            ("state roadmap change --help" `commented` "set a PR whose branch does")
  where
    refused why fix =
        Failure BadInput ("item " <> Roadmap.itemIdText item.id) why (pure fix)
    itemWord = shellWord (Roadmap.itemIdText item.id)
    seeRoadmap = "state roadmap" `commented` "where each item stands"
    onPr command = maybe seeRoadmap (command . urlText . Artifact.prUrl) item.pr
    parkedWhy = \case
        Roadmap.ByUserStep step -> "the user has to do this: " <> onOneLine (nonBlankText step)
        Roadmap.ByFailure (Roadmap.SaidFailed why) -> "it failed: " <> onOneLine (nonBlankText why)
        Roadmap.ByFailure Roadmap.ClosedUnmerged -> "its PR was closed without a merge"
        Roadmap.ByFailure Roadmap.OutOfStarts -> "too many starts ended with no finished PR"
