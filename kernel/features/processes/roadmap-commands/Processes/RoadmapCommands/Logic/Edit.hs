{- | What a command logs of an item, from its flags as read. The roadmap's own
rules judge each event again: here is only what they cannot say.
-}
module Processes.RoadmapCommands.Logic.Edit (
    ChangeFlags (..),
    noFlags,
    EditRefusal (..),
    changeEvents,
    retry,
    leaveOpen,
) where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (catMaybes)
import Facts.Roadmap.Api
import Shared.Stored.Id (SessionId)
import Shared.Stored.StepArtifact (NonBlank, PrAddress)

-- | The flags of @state roadmap change@.
data ChangeFlags = ChangeFlags
    { tookOut :: Maybe (ItemId, NonBlank)
    -- ^ The lower item whose code left the branch, and how.
    , change :: Change
    , pr :: Maybe PrAddress
    , first :: Bool
    }
    deriving stock (Eq, Show)

noFlags :: ChangeFlags
noFlags =
    ChangeFlags
        { tookOut = Nothing
        , change = unchanged
        , pr = Nothing
        , first = False
        }

-- | Why a command makes no event.
data EditRefusal
    = -- | A change with no flag.
      NothingToChange ItemId
    | -- | A logged change retries a failure, and the item stands so instead.
      NotFailed ItemId Standing
    | -- | The watch saw no finished pull request of it, so there is no head to leave open.
      NothingToLeaveOpen ItemId
    deriving stock (Eq, Show)

{- | An event per flag given, to log in one append. The code goes out first: a
link to an item whose code is in the branch cannot be dropped.
-}
changeEvents ::
    ItemId -> ChangeFlags -> Either EditRefusal (NonEmpty RoadmapEvent)
changeEvents item flags =
    maybe (Left (NothingToChange item)) Right . nonEmpty . catMaybes $
        [ uncurry (CodeTakenOut item) <$> flags.tookOut
        , if flags.change == unchanged
            then Nothing
            else Just (ItemChanged item flags.change)
        , ItemPrSet item <$> flags.pr
        , if flags.first then Just (ItemMovedFirst item) else Nothing
        ]

unchanged :: Change
unchanged =
    Change
        { issues = Nothing
        , brief = Nothing
        , role = Nothing
        , after = Nothing
        , until = Nothing
        }

{- | Ends a park. The roadmap itself refuses the user's words where no step of
theirs is open, and any retry of a dropped item.
-}
retry ::
    Map SessionId Ended ->
    Roadmap ->
    ItemId ->
    Release ->
    Either EditRefusal RoadmapEvent
retry ended roadmap item release = case (release, standing ended roadmap item) of
    (UserDid _, _) -> released
    (Changed _, Nothing) -> released
    (Changed _, Just (Parked (ByFailure _))) -> released
    (Changed _, Just stands) -> Left (NotFailed item stands)
  where
    released = Right (ItemReleased item release)

-- | Leaves the pull request open at the head the watch saw last.
leaveOpen :: Roadmap -> ItemId -> NonBlank -> Either EditRefusal RoadmapEvent
leaveOpen roadmap item why = case progressOf roadmap item of
    -- The roadmap refuses it as merged.
    Landed landing -> leftAt landing.head
    Unmerged underway -> case underway.sighting of
        Just sighting | isFinished sighting.seen -> leftAt sighting.head
        _ -> Left (NothingToLeaveOpen item)
  where
    leftAt at = Right (PrLeftOpen item at why)

isFinished :: UnmergedPr -> Bool
isFinished = \case
    Unfinished _ -> False
    CanMerge -> True
    Cannot _ -> True
    Closed -> False
