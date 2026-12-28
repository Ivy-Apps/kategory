{- | How each event moves the roadmap. It refuses only what the graph refuses:
an unknown, dropped or doubled item, a cycle, the drop of a needed one. The
rules on what may be logged are for whoever logs. An event those rules keep
out, such as a start of a merged item, moves nothing of its progress here.
-}
module Facts.Roadmap.Logic.Evolve (evolve) where

import Control.Monad (mfilter)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Engine.Plan.Work (Work (notes))
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Source (..))
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.StepArtifact (Sha, Url)

-- | The roadmap after the event logged at this line.
evolve ::
    EventRef -> RoadmapEvent -> Roadmap -> Either (Work.Refusal ItemId) Roadmap
evolve line = \case
    ItemAdded item -> added line item
    ItemChanged item change -> onItem item $ \found progress -> (changedBy change found, progress)
    ItemDropped item -> Work.dropNode kind item
    ItemMovedFirst item -> Work.edit kind (Work.First item)
    ItemPrSet item url -> onItem item (prSet url)
    CodeTakenOut item lower _ ->
        onUnderway item $ \underway ->
            underway {takenOut = Set.insert lower underway.takenOut}
    ItemBuilding item session onto ->
        onUnderway item $ \underway ->
            let reached = maybe NoFinishedPr (reachedBy . (.seen)) underway.sighting
             in underway {starts = started Start {session, onto, reached} underway.starts}
    PrSeen item url head' seen -> onItem item (prSeen url head' seen)
    PrLeftOpen item head' why ->
        onUnderway item $ \underway -> underway {leftOpen = Just (LeftOpen head' why)}
    ItemParked item park -> onProgress item (parked park)
    ItemReleased item release -> onItem item (released release)
    DeployRequested item -> onProgress item (deployed Requested)
    DeployLive item -> onProgress item (deployed Live)

added :: EventRef -> Item -> Roadmap -> Either (Work.Refusal ItemId) Roadmap
added line item roadmap = noted <$> Work.edit kind (Work.Add line.seq item) roadmap
  where
    noted grown =
        grown
            { notes =
                Notes
                    { progress = Map.insert item.id untouched grown.notes.progress
                    , origins = Map.insert item.id origin grown.notes.origins
                    }
            }
    origin = case item.source of
        AddedHere -> line
        TakenFrom first -> first

-- | A live item and its progress moved together, or why the graph has no such item.
onItem ::
    ItemId ->
    (Item -> Progress -> (Item, Progress)) ->
    Roadmap ->
    Either (Work.Refusal ItemId) Roadmap
onItem item move roadmap = do
    found <- Work.known kind item roadmap
    let (moved, progress) = move found (progressOf roadmap item)
    edited <- Work.edit kind (Work.Change moved) roadmap
    Right
        edited
            { notes =
                edited.notes {progress = Map.insert item progress edited.notes.progress}
            }

onProgress ::
    ItemId ->
    (Progress -> Progress) ->
    Roadmap ->
    Either (Work.Refusal ItemId) Roadmap
onProgress item move = onItem item $ \found progress -> (found, move progress)

-- | A move that only an unmerged item makes.
onUnderway ::
    ItemId ->
    (Underway -> Underway) ->
    Roadmap ->
    Either (Work.Refusal ItemId) Roadmap
onUnderway item move = onProgress item $ \case
    Unmerged underway -> Unmerged (move underway)
    Landed landing -> Landed landing

changedBy :: Change -> Item -> Item
changedBy change item =
    Item
        { id = item.id
        , issues = fromMaybe item.issues change.issues
        , brief = fromMaybe item.brief change.brief
        , role = fromMaybe item.role change.role
        , after = fromMaybe item.after change.after
        , until = fromMaybe item.until change.until
        , pr = item.pr
        , source = item.source
        }

prSet :: Url -> Item -> Progress -> (Item, Progress)
prSet url item = \case
    Unmerged underway | item.pr /= Just url -> withPr (Just url) item underway
    progress -> (item, progress)

-- | The item on another pull request, or on none: what was seen of the old one goes.
withPr :: Maybe Url -> Item -> Underway -> (Item, Progress)
withPr pr item underway =
    (item {pr}, Unmerged underway {sighting = Nothing, leftOpen = Nothing})

-- | A sighting of a pull request the item does not have now, or of a merged item, changes nothing.
prSeen :: Url -> Sha -> Seen -> Item -> Progress -> (Item, Progress)
prSeen url head' seen item = \case
    Unmerged underway | item.pr == Just url -> (item, sighted head' seen underway)
    progress -> (item, progress)

sighted :: Sha -> Seen -> Underway -> Progress
sighted head' seen underway = case seen of
    Merged -> Landed Landing {head = head', park = Nothing, deploy = NotRequested}
    Unfinished _ -> open
    CanMerge -> open
    Cannot _ -> open
    Closed -> open
  where
    open =
        Unmerged
            underway
                { sighting = Just (Sighting head' seen)
                , starts = onLatest (reaching (reachedBy seen)) underway.starts
                }

-- | What a pull request seen so is to the start working on it.
reachedBy :: Seen -> Reached
reachedBy = \case
    Unfinished _ -> NoFinishedPr
    CanMerge -> FinishedPr
    Cannot _ -> FinishedPr
    Merged -> FinishedPr
    Closed -> NoFinishedPr

-- | A finished pull request once reached stays so.
reaching :: Reached -> Start -> Start
reaching now start = start {reached = max now start.reached}

started :: Start -> Starts -> Starts
started start = \case
    NeverChanged starts -> NeverChanged (start : starts)
    SinceChange since before -> SinceChange (start : since) before

onLatest :: (Start -> Start) -> Starts -> Starts
onLatest move = \case
    NeverChanged starts -> NeverChanged (newest starts)
    SinceChange [] before -> SinceChange [] (newest before)
    SinceChange since before -> SinceChange (newest since) before
  where
    newest = \case
        [] -> []
        latest : older -> move latest : older

-- | A park voids a deploy request: the deploy is asked for again after it. A live item stays live.
parked :: Park -> Progress -> Progress
parked park = \case
    Unmerged underway -> Unmerged (withPark (Just park) underway)
    Landed landing -> Landed landing {park = Just park, deploy = voided landing.deploy}
  where
    voided = \case
        NotRequested -> NotRequested
        Requested -> NotRequested
        Live -> Live

{- | The park ended by its own release. A change also resets the count of an
unmerged item's starts, and takes it off a closed pull request.
-}
released :: Release -> Item -> Progress -> (Item, Progress)
released release item = \case
    Landed landing ->
        (item, Landed landing {park = still landing.park, deploy = landing.deploy})
    Unmerged underway ->
        let freed = withPark (still underway.park) underway
         in case release of
                UserDid _ -> (item, Unmerged freed)
                Changed _ -> retried item freed
  where
    still = mfilter (not . endedBy release)

endedBy :: Release -> Park -> Bool
endedBy release park = case (release, park) of
    (UserDid _, NeedsUser _) -> True
    (UserDid _, Failed _) -> False
    (Changed _, NeedsUser _) -> False
    (Changed _, Failed _) -> True

retried :: Item -> Underway -> (Item, Progress)
retried item underway = case (.seen) <$> underway.sighting of
    Just Closed -> withPr Nothing item counted
    _ -> (item, Unmerged counted)
  where
    counted = underway {starts = SinceChange [] (allStarts underway.starts)}

-- | Built whole: 'Landing' has a park too, so an update of that field alone is ambiguous.
withPark :: Maybe Park -> Underway -> Underway
withPark park underway =
    Underway
        { starts = underway.starts
        , takenOut = underway.takenOut
        , sighting = underway.sighting
        , leftOpen = underway.leftOpen
        , park
        }

-- | A deploy only moves on: a request on a live item leaves it live.
deployed :: Deploy -> Progress -> Progress
deployed now = \case
    Unmerged underway -> Unmerged underway
    Landed landing -> Landed landing {deploy = max now landing.deploy}
