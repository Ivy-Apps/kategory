-- | What the watch reads and logs of the PRs of roadmap items.
module App.Shell.RoadmapWatch (
    GitHubKnown,
    roadmapNow,
    gitHubAsked,
    itemsJudged,
) where

import App.Effects.Log (Log)
import App.Shell.ChiefLog (onChiefLog)
import App.Shell.Commit (Loaded (..), loggedAll)
import App.Shell.Replay (startSessions)
import App.Shell.RoadmapMerge (branchHoldsIn)
import Control.Monad qualified as Monad
import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Facts.Roadmap.Api qualified as Roadmap
import Processes.Chief.Api (
    Approver,
    HeldPr,
    ItemAnswer (Known),
    Lineage,
    Paces,
    PullsQuery (..),
    mergeGoOf,
    parseItemPulls,
    parsePulls,
    seenAs,
    stateBy,
 )
import Processes.Chief.Api qualified as Inbox
import Processes.Chief.Api qualified as Reads
import Processes.Chief.Effects.Sessions (Sessions)
import Processes.Chief.Workflows.AtWork (ownersAtWork)
import Processes.Chief.Workflows.GitHub (gitHubTells)
import Processes.Chief.Workflows.ReadNow (approverNamed)
import Processes.Chief.Workflows.Runs (Runs (..), membersOf)
import Processes.RoadmapCommands.Api qualified as Roadmap (
    endedStarts,
    nextStepOf,
    runEnds,
 )
import Processes.RoadmapWatch.Api qualified as RoadmapWatch
import Run.Event (Envelope (..), Source (..))
import Run.Event qualified as Event
import Run.State (RunState (..))
import Shared.Console (Failure)
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Git (Git)
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.StepArtifact (PrAddress (..))
import Shared.Stored.StepArtifact qualified as Artifact

-- | What a watch knows between two calls of the PRs, and of what the items' branches hold.
type GitHubKnown = Paces RoadmapWatch.HeadPair Roadmap.Holds

{- | What the roadmap of chief's run needs now, by its log, the items whose
PR it is up to date on ('settled') and GitHub's last good replies.
-}
roadmapNow ::
    (Log :> es, Sessions :> es) =>
    UTCTime ->
    Approver ->
    Runs ->
    Set Roadmap.ItemId ->
    GitHubKnown ->
    Eff es Inbox.RoadmapNow
roadmapNow at named runs settled known = do
    started <- startSessions runs.roadmap
    let ended = Roadmap.endedStarts started
        next = Roadmap.nextStepOf (mergeGoOf named) runs.roadmap started
        lastChanged item = (.ts) <$> Inbox.lastRoadmapEvent item (toList runs.chiefLog)
        (latest, before) = itemsTold named runs.roadmap known
        asked =
            Reads.askedSince (RoadmapWatch.openPrs runs.roadmap) (Reads.ofItems known)
    pure
        Inbox.RoadmapNow
            { wakes =
                map
                    (\woken -> (woken, next woken.item))
                    ( RoadmapWatch.wakesOf
                        at
                        lastChanged
                        (Reads.ancestryTold known)
                        (Map.restrictKeys asked settled)
                        (Roadmap.runEnds started)
                        ended
                        runs.roadmap
                    )
            , prs =
                Map.fromList
                    [(item.id, pr) | item <- Roadmap.items runs.roadmap, Just pr <- [item.pr]]
            , unshown = filter (`elem` notShown before) (notShown latest)
            }
  where
    notShown told = [pr.url | ((_, pr), Nothing) <- told.pulls]

-- | What GitHub's last replies, and those before them, tell of the PRs of the items not merged yet.
itemsTold ::
    Approver ->
    Roadmap.Roadmap ->
    Paces pair answer ->
    ( Reads.Replied ((Roadmap.ItemId, RoadmapWatch.ItemPr), Maybe Reads.Stands)
    , Reads.Replied ((Roadmap.ItemId, RoadmapWatch.ItemPr), Maybe Reads.Stands)
    )
itemsTold named roadmap paces =
    Reads.nowAndBefore named (RoadmapWatch.openPrs roadmap) (Reads.ofItems paces)

{- | The one call that is due, if any, and what it told. What it told of the
items' PRs is logged, unless this session is not chief any more.
-}
gitHubAsked ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Gh :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    UTCTime ->
    Runs ->
    [(Lineage, HeldPr)] ->
    [(RoadmapWatch.HeadPair, PrAddress)] ->
    GitHubKnown ->
    Eff es (Either Failure GitHubKnown)
gitHubAsked at runs prs unread known =
    case Reads.tickCall at prs items unread known of
        Nothing -> pure (Right known)
        Just Reads.CheckLimit -> do
            limit <- Gh.rateLimit
            done <- Clock.now
            let spent = [told.resetsAt | Right told <- [limit], told.remaining == 0]
            pure (Right (Reads.limitToldBoth done (listToMaybe spent) known))
        Just (Reads.ReadPulls list key _ query) -> do
            told <- gitHubTells query.request (parserOf query.numbers list)
            done <- Clock.now
            let after' = Reads.listAnswered done list key (Reads.Heard at <$> told) known
            case list of
                Reads.OfRuns -> pure (Right after')
                Reads.OfItems -> sightingsLogged runs after'
        Just (Reads.ReadAncestry pair pr) -> ancestryRead runs known pair pr
  where
    items = RoadmapWatch.openPrs runs.roadmap
    parserOf numbers = \case
        Reads.OfRuns -> fmap (fmap Known) . parsePulls numbers
        Reads.OfItems -> parseItemPulls numbers

-- | Git's answer to this open question, or that it gave none, which is said on stderr too.
ancestryRead ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    Runs ->
    GitHubKnown ->
    RoadmapWatch.HeadPair ->
    PrAddress ->
    Eff es (Either Failure GitHubKnown)
ancestryRead runs known pair pr =
    branchHoldsIn pr.repo (membersOf runs) pair.branch pair.lower >>= \case
        Right answer ->
            sightingsLogged runs (Reads.ancestryAnswered pair answer known)
        Left why -> do
            let said =
                    Artifact.urlText (Artifact.prUrl pr)
                        <> ": what its branch holds could not be read: "
                        <> why
            Console.err ("watch: " <> said <> "\n")
            done <- Clock.now
            pure (Right (Reads.ancestryFailed done pair said known))

{- | What two replies agree on of the items' PRs, logged where it changes the
roadmap: judged here first, so a tick with no news takes no lock, then once
more under it, on the roadmap as it is there.
-}
sightingsLogged ::
    ( Clock :> es
    , Environment :> es
    , Git :> es
    , Log :> es
    , RoFileSystem :> es
    , Sessions :> es
    ) =>
    Runs -> GitHubKnown -> Eff es (Either Failure GitHubKnown)
sightingsLogged runs known = do
    judged <- itemsJudged runs known
    let logged stamp run _ =
            Monad.void <$> loggedAll stamp run (map (Cli,) (changes run))
        changes run = map Event.Roadmap (judged run.state.roadmap).toLog
    (known <$)
        <$> if null (judged runs.roadmap).toLog then pure (Right ()) else onChiefLog logged

{- | What the last two replies on the items' PRs and git's answers come to on a
roadmap: the sightings to log, and the ancestry reads still to make.
-}
itemsJudged ::
    (Environment :> es, RoFileSystem :> es, Sessions :> es) =>
    Runs ->
    GitHubKnown ->
    Eff es (Roadmap.Roadmap -> RoadmapWatch.Sightings)
itemsJudged runs known = do
    named <- approverNamed
    let (latest, before) = itemsTold named runs.roadmap known
    atWork <- ownersAtWork runs latest.pulls
    let looks told =
            Map.fromList
                [ (item, RoadmapWatch.Look pr.address stands.head (seenAs state))
                | ((item, pr), Just stands) <- told.pulls
                , let state = stateBy atWork pr.url stands.gated
                ]
    pure $
        RoadmapWatch.sightings
            (EventRef (NonEmpty.head runs.chiefLog).run 0)
            (Reads.ancestryTold known)
            (RoadmapWatch.agreed (looks before) (looks latest))
