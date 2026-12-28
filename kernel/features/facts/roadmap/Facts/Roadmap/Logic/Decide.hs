{- | What the kernel lets into the roadmap's log. A run reads its stored events
through here too: never tighten a rule for events already stored, or an old
run no longer reads. To loosen one is safe.
-}
module Facts.Roadmap.Logic.Decide (decide, Refusal (..)) where

import Control.Monad (void, when)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Until (..))
import Facts.Roadmap.Logic.Evolve (evolve)
import Shared.Stored.Id (EventRef)
import Shared.Stored.StepArtifact (NonBlank, Url)

-- | Why an event is not logged. The first id is the item the event is of.
data Refusal
    = -- | The graph's own: an unknown, dropped, doubled or needed item, or a cycle.
      ItemGraph (Work.Refusal ItemId)
    | -- | No edit, drop or start after the merge.
      AlreadyMerged ItemId
    | -- | A start on the branches of these items, which it does not need.
      BaseNotNeeded ItemId (NonEmpty ItemId)
    | -- | A start on the branches of these items, whose code was taken out of its own: it waits for their merge.
      BaseTakenOut ItemId (NonEmpty ItemId)
    | -- | The need of these items stays while their code is in its branch: take the code out first.
      CodeInBranch ItemId (NonEmpty ItemId)
    | -- | These items merged with their code in its branch: the code stays there, and so does the need.
      BaseMerged ItemId (NonEmpty ItemId)
    | -- | The code of the second item is not in the branch of the first.
      NotABase ItemId ItemId
    | -- | The pull request is the second item's already.
      PrOfAnother ItemId Url ItemId
    | -- | Its pull request, this one, was closed: something must change before it gets another.
      PrClosed ItemId Url
    | -- | It was started, and its pull request, this one, is open: not dropped until that is closed.
      AlreadyStarted ItemId Url
    | -- | A done item is not parked.
      AlreadyDone ItemId
    | -- | Only the user's words that this step is done move it on.
      UserStepOpen ItemId NonBlank
    | -- | The user's words end no step: none is open. This failure is, if there is one.
      NoUserStep ItemId (Maybe NonBlank)
    | -- | No deploy before the merge.
      NotMerged ItemId
    | -- | No deploy at all: it is done once merged.
      EndsAtMerge ItemId
    deriving stock (Eq, Show)

-- | The roadmap after the event logged at this line, or why the event may not be logged.
decide :: EventRef -> RoadmapEvent -> Roadmap -> Either Refusal Roadmap
decide line event roadmap = do
    allowed event roadmap
    first ItemGraph (evolve line event roadmap)

allowed :: RoadmapEvent -> Roadmap -> Either Refusal ()
allowed event roadmap = case event of
    ItemAdded item -> traverse_ (ofNoOther roadmap item.id) item.pr
    ItemChanged item change -> do
        (_, underway) <- unmerged item
        traverse_ (keepsBases roadmap item underway) change.after
    ItemDropped item -> unmerged item >>= uncurry mayDrop
    ItemMovedFirst item -> void (unmerged item)
    ItemPrSet item url -> unmerged item >>= uncurry (maySetPr roadmap url)
    CodeTakenOut item lower _ -> do
        (_, underway) <- unmerged item
        _ <- known lower
        mayTakeOut roadmap item lower underway
    ItemBuilding item _ onto -> do
        (found, underway) <- unmerged item
        traverse_ known onto
        mayBuildOn onto found underway
    PrSeen item _ _ _ -> void (known item)
    PrLeftOpen item _ _ -> void (unmerged item)
    ItemParked item park -> known item >>= uncurry (mayPark park)
    ItemReleased item release -> known item >>= uncurry (mayRelease release)
    DeployRequested item -> known item >>= uncurry mayDeploy
    DeployLive item -> known item >>= uncurry mayDeploy
  where
    known item = do
        found <- first ItemGraph (Work.known kind item roadmap)
        Right (found, progressOf roadmap item)
    unmerged item =
        known item >>= \case
            (found, Unmerged underway) -> Right (found, underway)
            (_, Landed _) -> Left (AlreadyMerged item)

-- | The new needs leave out no item whose code is in the branch.
keepsBases :: Roadmap -> ItemId -> Underway -> Set ItemId -> Either Refusal ()
keepsBases roadmap item underway needs = do
    refuseAny (BaseMerged item) merged
    refuseAny (CodeInBranch item) open
  where
    (merged, open) = Set.partition (hasMerged roadmap) (bases underway `Set.difference` needs)

mayDrop :: Item -> Underway -> Either Refusal ()
mayDrop item underway =
    when (wasStarted && not (seenClosed underway)) $
        traverse_ (Left . AlreadyStarted item.id) item.pr
  where
    wasStarted = not (null (allStarts underway.starts))

maySetPr :: Roadmap -> Url -> Item -> Underway -> Either Refusal ()
maySetPr roadmap url item underway = do
    when (seenClosed underway) $ traverse_ (Left . PrClosed item.id) item.pr
    ofNoOther roadmap item.id url

-- | No other live item has this pull request.
ofNoOther :: Roadmap -> ItemId -> Url -> Either Refusal ()
ofNoOther roadmap item url =
    traverse_
        (Left . PrOfAnother item url)
        [other.id | other <- items roadmap, other.id /= item, other.pr == Just url]

mayTakeOut :: Roadmap -> ItemId -> ItemId -> Underway -> Either Refusal ()
mayTakeOut roadmap item lower underway = do
    when (Set.notMember lower (bases underway)) $ Left (NotABase item lower)
    when (hasMerged roadmap lower) $ Left (BaseMerged item (pure lower))

mayBuildOn :: Set ItemId -> Item -> Underway -> Either Refusal ()
mayBuildOn onto item underway = do
    refuseAny (BaseNotNeeded item.id) (onto `Set.difference` item.after)
    refuseAny (BaseTakenOut item.id) (onto `Set.intersection` underway.takenOut)

mayPark :: Park -> Item -> Progress -> Either Refusal ()
mayPark park item progress = do
    when (isDone item.until progress) $ Left (AlreadyDone item.id)
    case park of
        NeedsUser _ -> Right ()
        Failed _ -> noUserStep item.id progress

mayRelease :: Release -> Item -> Progress -> Either Refusal ()
mayRelease release item progress = case release of
    Changed _ -> noUserStep item.id progress
    UserDid _ -> case openPark progress of
        Just (NeedsUser _) -> Right ()
        Just (Failed why) -> Left (NoUserStep item.id (Just why))
        Nothing -> Left (NoUserStep item.id Nothing)

-- | A live item needs no request before it: a deploy by hand is live too.
mayDeploy :: Item -> Progress -> Either Refusal ()
mayDeploy item progress = case (item.until, progress) of
    (UntilMerged, _) -> Left (EndsAtMerge item.id)
    (UntilLive, Unmerged _) -> Left (NotMerged item.id)
    (UntilLive, Landed _) -> Right ()

noUserStep :: ItemId -> Progress -> Either Refusal ()
noUserStep item progress = case openPark progress of
    Just (NeedsUser step) -> Left (UserStepOpen item step)
    Just (Failed _) -> Right ()
    Nothing -> Right ()

openPark :: Progress -> Maybe Park
openPark = \case
    Unmerged underway -> underway.park
    Landed landing -> landing.park

isDone :: Until -> Progress -> Bool
isDone until' = \case
    Unmerged _ -> False
    Landed landing -> case until' of
        UntilMerged -> True
        UntilLive -> landing.deploy == Live

hasMerged :: Roadmap -> ItemId -> Bool
hasMerged roadmap item = case progressOf roadmap item of
    Unmerged _ -> False
    Landed _ -> True

seenClosed :: Underway -> Bool
seenClosed underway = ((.seen) <$> underway.sighting) == Just Closed

refuseAny :: (NonEmpty ItemId -> Refusal) -> Set ItemId -> Either Refusal ()
refuseAny why = traverse_ (Left . why) . nonEmpty . Set.toList
