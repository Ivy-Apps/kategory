{- | How each event moves the roadmap. It refuses only what the graph refuses:
an unknown, dropped or doubled item, a cycle, the drop of a needed one. The
rules on what may be logged are for whoever logs. Once an item merged, only a
park, a release and a deploy still move its progress.
-}
module Facts.Roadmap.Logic.Evolve (evolve) where

import Control.Monad (mfilter)
import Data.Function (applyWhen)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work (Work (notes))
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Source (..))
import Shared.Stored.Id (EventRef (..), SessionId)
import Shared.Stored.StepArtifact (PrAddress, Sha)

-- | The roadmap after the event logged at this line.
evolve ::
    EventRef -> RoadmapEvent -> Roadmap -> Either (Work.Refusal ItemId) Roadmap
evolve line = \case
    ItemAdded item -> added line item
    ItemChanged item change -> onItem item $ \found progress -> (changedBy change found, progress)
    ItemDropped item -> Work.dropNode kind item
    ItemMovedFirst item -> Work.edit kind (Work.First item)
    ItemPrSet item pr -> onItem item (prSet pr)
    CodeTakenOut item lower _ ->
        onUnderway item $ \underway ->
            underway {takenOut = Set.insert lower underway.takenOut}
    ItemBuilding item session onto ->
        \roadmap ->
            -- A branch it was once under can hold the item's own code: that is no base of its own.
            let inherited = Set.delete item (inheritedFrom roadmap onto)
             in onUnderway item (startedOn session onto inherited) roadmap
    PrSeen item pr head' seen -> onItem item (prSeen pr head' seen)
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

prSet :: PrAddress -> Item -> Progress -> (Item, Progress)
prSet pr item = \case
    Unmerged underway
        | item.pr /= Just pr -> withPr (Just pr) item underway
        | otherwise -> (item, Unmerged underway)
    Landed landing -> (item, Landed landing)

-- | The item on another pull request, or on none: what was seen of the old one goes.
withPr :: Maybe PrAddress -> Item -> Underway -> (Item, Progress)
withPr pr item underway =
    (item {pr}, Unmerged underway {sighting = Nothing, leftOpen = Nothing})

-- | A sighting of a pull request the item does not have now, or of a merged item, changes nothing.
prSeen :: PrAddress -> Sha -> Seen -> Item -> Progress -> (Item, Progress)
prSeen pr head' seen item = \case
    Unmerged underway
        | item.pr == Just pr -> (item, withSeen head' seen underway)
        | otherwise -> (item, Unmerged underway)
    Landed landing -> (item, Landed landing)

withSeen :: Sha -> Seen -> Underway -> Progress
withSeen head' seen underway = case seen of
    Merged -> Landed Landing {head = head', park = Nothing, deploy = NotRequested}
    SeenUnmerged pr ->
        Unmerged
            underway
                { sighting = Just (Sighting head' pr)
                , starts = onLatest (reaching (reachedBy pr)) underway.starts
                }

-- | What a pull request seen so is to the start working on it.
reachedBy :: UnmergedPr -> Reached
reachedBy = \case
    Unfinished _ -> NoFinishedPr
    CanMerge -> FinishedPr
    Cannot _ -> FinishedPr
    Closed -> NoFinishedPr

-- | A finished pull request once reached stays so.
reaching :: Reached -> Start -> Start
reaching now start = start {reached = max now start.reached}

startedOn :: SessionId -> Set ItemId -> Set ItemId -> Underway -> Underway
startedOn session onto inherited underway =
    grown {sighting = lacking new <$> underway.sighting}
  where
    grown = underway {starts = started start underway.starts}
    new = bases grown `Set.difference` bases underway
    start = Start {session, onto, inherited, reached}
    reached = maybe NoFinishedPr (reachedBy . (.seen)) underway.sighting

{- | The pull request was seen before its branch held the code of these items,
so it can no longer merge on that word: their final heads are asked for.
-}
lacking :: Set ItemId -> Sighting -> Sighting
lacking new sighting = maybe sighting without (nonEmpty (Set.toList new))
  where
    without lowers = case sighting.seen of
        CanMerge -> sighting {seen = Cannot (LacksHeadOf lowers)}
        Cannot _ -> sighting
        Unfinished _ -> sighting
        Closed -> sighting

-- | A session starts an item once: logged again, before a change or after it, it adds its bases to that start.
started :: Start -> Starts -> Starts
started start = \case
    NeverChanged starts
        | any same starts -> NeverChanged (map adding starts)
        | otherwise -> NeverChanged (start : starts)
    SinceChange since before
        | any same (since <> before) ->
            SinceChange (map adding since) (map adding before)
        | otherwise -> SinceChange (start : since) before
  where
    same logged = logged.session == start.session
    adding logged = applyWhen (same logged) (onMore start) logged

onMore :: Start -> Start -> Start
onMore again start =
    start
        { onto = start.onto <> again.onto
        , inherited = start.inherited <> again.inherited
        }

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
retried item underway
    | seenClosed underway = withPr Nothing item counted
    | otherwise = (item, Unmerged counted)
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
