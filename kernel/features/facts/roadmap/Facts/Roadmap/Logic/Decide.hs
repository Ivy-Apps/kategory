{- | What the kernel lets into the roadmap's log. A run reads its stored events
through here too: never tighten a rule for events already stored, or an old
run no longer reads. To loosen one is safe.
-}
module Facts.Roadmap.Logic.Decide (decide, Refusal (..)) where

import Control.Monad (unless, void, when)
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Data.Derived.Roadmap
import Facts.Roadmap.Data.Stored.Event
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, Until (..), samePr)
import Facts.Roadmap.Logic.Evolve (evolve)
import Facts.Roadmap.Logic.Merge (someOf)
import Shared.Stored.Id (EventRef)
import Shared.Stored.StepArtifact (NonBlank, PrAddress)

-- | Why an event is not logged. The first id is the item it is of.
data Refusal
    = -- | The graph's own: an unknown, dropped, doubled or needed item, or a cycle.
      ItemGraph (Work.Refusal ItemId)
    | -- | No edit, drop or start after the merge.
      AlreadyMerged ItemId
    | -- | A start on the branches of these items, which it does not need.
      BaseNotNeeded ItemId (NonEmpty ItemId)
    | -- | A start whose branches hold the code of these items, which was taken out of its own: it waits for their merge.
      BaseTakenOut ItemId (NonEmpty ItemId)
    | -- | The need of these items stays while their code is in its branch: take the code out first.
      CodeInBranch ItemId (NonEmpty ItemId)
    | -- | These items merged with their code in its branch: the code stays there, and so does the need.
      BaseMerged ItemId (NonEmpty ItemId)
    | -- | The code of the second item is not in the branch of the first.
      NotABase ItemId ItemId
    | -- | The pull request is the second item's already.
      PrOfAnother ItemId PrAddress ItemId
    | -- | Its pull request, this one, was closed: something must change before it gets another.
      PrClosed ItemId PrAddress
    | -- | It was started, and its pull request, this one, is open: not dropped until that is closed.
      AlreadyStarted ItemId PrAddress
    | -- | A done item is not parked.
      AlreadyDone ItemId
    | -- | Only the user's words that this step is done move it on.
      UserStepOpen ItemId NonBlank
    | -- | No step for the user while this failure is open: log what changed first.
      FailureOpen ItemId NonBlank
    | -- | It has no pull request to leave open: set its pull request first.
      NoPr ItemId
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
        (found, underway) <- unmerged item
        traverse_ (keepsBases roadmap found underway) change.after
        traverse_ (closesNoWait roadmap found) change.after
    ItemDropped item ->
        unless (item `Set.member` roadmap.dropped) $ unmerged item >>= uncurry mayDrop
    ItemMovedFirst item -> void (unmerged item)
    ItemPrSet item pr -> unmerged item >>= uncurry (maySetPr roadmap pr)
    CodeTakenOut item lower _ -> do
        (_, underway) <- unmerged item
        -- One in the branch may be dropped by now: no link of this item keeps an inherited one.
        when (Set.notMember lower (bases underway)) $
            known lower >> Left (NotABase item lower)
        when (hasMerged roadmap lower) $ Left (BaseMerged item (pure lower))
    ItemBuilding item _ onto -> do
        (found, underway) <- unmerged item
        traverse_ known onto
        mayBuildOn roadmap onto found underway.takenOut
    PrSeen item _ _ _ -> void (known item)
    PrLeftOpen item _ _ -> do
        (found, _) <- unmerged item
        when (isNothing found.pr) $ Left (NoPr item)
    ItemParked item park -> known item >>= uncurry (mayPark park)
    ItemReleased item release -> known item >>= mayRelease release item . snd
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

-- | The new needs drop the link to no item whose code is in the branch.
keepsBases :: Roadmap -> Item -> Underway -> Set ItemId -> Either Refusal ()
keepsBases roadmap item underway needs = do
    refuseAny (BaseMerged item.id) merged
    refuseAny (CodeInBranch item.id) open
  where
    (merged, open) =
        Set.partition (hasMerged roadmap) $
            bases underway `Set.intersection` (item.after `Set.difference` needs)

{- | None of the new needs has this item's code in its branch: each would wait for
the merge of the other. The graph cannot see it, as an inherited base is no link.
-}
closesNoWait :: Roadmap -> Item -> Set ItemId -> Either Refusal ()
closesNoWait roadmap item needs =
    traverse_
        (\need -> Left (ItemGraph (Work.Cycle (item.id :| [need]))))
        [ need.id
        | need <- items roadmap
        , need.id `Set.member` (needs `Set.difference` item.after)
        , item.id `Set.member` basesOf roadmap need.id
        ]

mayDrop :: Item -> Underway -> Either Refusal ()
mayDrop item underway =
    when (everStarted underway && not (seenClosed underway)) $
        traverse_ (Left . AlreadyStarted item.id) item.pr

maySetPr :: Roadmap -> PrAddress -> Item -> Underway -> Either Refusal ()
maySetPr roadmap pr item underway = do
    when (seenClosed underway) $ traverse_ (Left . PrClosed item.id) item.pr
    ofNoOther roadmap item.id pr

-- | No other live item has this pull request.
ofNoOther :: Roadmap -> ItemId -> PrAddress -> Either Refusal ()
ofNoOther roadmap item pr =
    traverse_
        (Left . PrOfAnother item pr)
        [other.id | other <- items roadmap, other.id /= item, any (samePr pr) other.pr]

mayBuildOn :: Roadmap -> Set ItemId -> Item -> Set ItemId -> Either Refusal ()
mayBuildOn roadmap onto item takenOut = do
    refuseAny (BaseNotNeeded item.id) (onto `Set.difference` item.after)
    refuseAny (BaseTakenOut item.id) (broughtBack roadmap takenOut onto)

mayPark :: Park -> Item -> Progress -> Either Refusal ()
mayPark park item progress = do
    when (isDone item.until progress) $ Left (AlreadyDone item.id)
    case park of
        NeedsUser _ -> noPark item.id progress
        Failed _ -> noUserStep item.id progress

mayRelease :: Release -> ItemId -> Progress -> Either Refusal ()
mayRelease release item progress = case release of
    Changed _ -> noUserStep item progress
    UserDid _ -> case openPark progress of
        Just (NeedsUser _) -> Right ()
        Just (Failed why) -> Left (NoUserStep item (Just why))
        Nothing -> Left (NoUserStep item Nothing)

-- | A live item needs no request before it: a deploy by hand is live too.
mayDeploy :: Item -> Progress -> Either Refusal ()
mayDeploy item progress = case (item.until, progress) of
    (UntilMerged, _) -> Left (EndsAtMerge item.id)
    (UntilLive, Unmerged _) -> Left (NotMerged item.id)
    (UntilLive, Landed _) -> Right ()

noPark :: ItemId -> Progress -> Either Refusal ()
noPark item progress = case openPark progress of
    Just (NeedsUser step) -> Left (UserStepOpen item step)
    Just (Failed why) -> Left (FailureOpen item why)
    Nothing -> Right ()

noUserStep :: ItemId -> Progress -> Either Refusal ()
noUserStep item progress = case openPark progress of
    Just (NeedsUser step) -> Left (UserStepOpen item step)
    Just (Failed _) -> Right ()
    Nothing -> Right ()

refuseAny :: (NonEmpty ItemId -> Refusal) -> Set ItemId -> Either Refusal ()
refuseAny why = traverse_ (Left . why) . someOf
