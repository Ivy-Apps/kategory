{- | What a run logs of its roadmap: the edits of its items, the starts, what
the watch saw of each pull request, and the parks and deploys.
-}
module Facts.Roadmap.Data.Stored.Event (
    RoadmapEvent (..),
    Change (..),
    Seen (..),
    UnmergedPr (..),
    Pending (..),
    Why (..),
    Obstacle (..),
    Park (..),
    Release (..),
    aboutItem,
    RoadmapEventType (..),
    roadmapEventType,
    roadmapEventTypeText,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Set (Set)
import Data.Text (Text)
import Facts.Roadmap.Data.Stored.Item (Item (id), ItemId, Role, Until)
import Shared.Stored.Id (EventRef, SessionId)
import Shared.Stored.StepArtifact (NonBlank, PrAddress, Sha, Url)
import Shared.Stored.Text (Verbatim)

data RoadmapEvent
    = ItemAdded Item
    | ItemChanged ItemId Change
    | ItemDropped ItemId
    | -- | Moved to the front of the roadmap's order.
      ItemMovedFirst ItemId
    | ItemPrSet ItemId PrAddress
    | -- | The code of the lower item, the second one, is out of the item's branch, and how.
      CodeTakenOut ItemId ItemId NonBlank
    | -- | This session builds it, on the branches of these open items: none is main alone.
      ItemBuilding ItemId SessionId (Set ItemId)
    | -- | Its pull request, at the pull request's own head: for a merged one too, as a squash leaves that head out of main.
      PrSeen ItemId PrAddress Sha Seen
    | -- | Chief leaves the finished pull request open at this head, and why.
      PrLeftOpen ItemId Sha NonBlank
    | ItemParked ItemId Park
    | ItemReleased ItemId Release
    | DeployRequested ItemId
    | DeployLive ItemId
    deriving stock (Eq, Show)

-- | An item's new fields: one that is 'Nothing' stays as it was.
data Change = Change
    { issues :: Maybe [Url]
    , brief :: Maybe EventRef
    , role :: Maybe Role
    , after :: Maybe (Set ItemId)
    , until :: Maybe Until
    }
    deriving stock (Eq, Show)

-- | A pull request as the watch saw it.
data Seen
    = -- | Merged into main. A merge into another branch is logged as 'Closed'.
      Merged
    | SeenUnmerged UnmergedPr
    deriving stock (Eq, Show)

data UnmergedPr
    = Unfinished Pending
    | CanMerge
    | Cannot Why
    | Closed
    deriving stock (Eq, Show)

-- | Why a pull request is not finished.
data Pending
    = -- | A draft, or a red check.
      NeedsWork
    | -- | A required check that never reported runs too, as GitHub's own @PENDING@ says.
      ChecksRunning
    deriving stock (Bounded, Enum, Eq, Show)

-- | Why a finished pull request cannot merge now.
data Why
    = -- | Its branch lacks the final head of these items.
      LacksHeadOf (NonEmpty ItemId)
    | HasObstacle Obstacle
    deriving stock (Eq, Show)

-- | What keeps a pull request from its merge, whatever the other items do.
data Obstacle
    = NotApproved
    | ChangesRequested
    | Commented
    | Conflicting
    | Blocked
    | -- | Its base is not main.
      OtherBase
    | AgentAtWork
    deriving stock (Bounded, Enum, Eq, Show)

data Park
    = -- | Only the user can do this step.
      NeedsUser NonBlank
    | Failed NonBlank
    deriving stock (Eq, Show)

-- | What ends a park: each case ends its own only.
data Release
    = -- | The user's words that the step is done.
      UserDid Verbatim
    | -- | What changed since it failed.
      Changed NonBlank
    deriving stock (Eq, Show)

-- | The item an event is logged for: of two, the one that changes.
aboutItem :: RoadmapEvent -> ItemId
aboutItem = \case
    ItemAdded item -> item.id
    ItemChanged item _ -> item
    ItemDropped item -> item
    ItemMovedFirst item -> item
    ItemPrSet item _ -> item
    CodeTakenOut item _ _ -> item
    ItemBuilding item _ _ -> item
    PrSeen item _ _ _ -> item
    PrLeftOpen item _ _ -> item
    ItemParked item _ -> item
    ItemReleased item _ -> item
    DeployRequested item -> item
    DeployLive item -> item

-- | An event without its data: the log's event type.
data RoadmapEventType
    = ItemAddedType
    | ItemChangedType
    | ItemDroppedType
    | ItemMovedFirstType
    | ItemPrSetType
    | CodeTakenOutType
    | ItemBuildingType
    | PrSeenType
    | PrLeftOpenType
    | ItemParkedType
    | ItemReleasedType
    | DeployRequestedType
    | DeployLiveType
    deriving stock (Bounded, Enum, Eq, Show)

roadmapEventType :: RoadmapEvent -> RoadmapEventType
roadmapEventType = \case
    ItemAdded _ -> ItemAddedType
    ItemChanged _ _ -> ItemChangedType
    ItemDropped _ -> ItemDroppedType
    ItemMovedFirst _ -> ItemMovedFirstType
    ItemPrSet _ _ -> ItemPrSetType
    CodeTakenOut {} -> CodeTakenOutType
    ItemBuilding {} -> ItemBuildingType
    PrSeen {} -> PrSeenType
    PrLeftOpen {} -> PrLeftOpenType
    ItemParked _ _ -> ItemParkedType
    ItemReleased _ _ -> ItemReleasedType
    DeployRequested _ -> DeployRequestedType
    DeployLive _ -> DeployLiveType

-- | The type as the log and @state sql@'s @events.type@ spell it.
roadmapEventTypeText :: RoadmapEventType -> Text
roadmapEventTypeText = \case
    ItemAddedType -> "roadmap_item_added"
    ItemChangedType -> "roadmap_item_changed"
    ItemDroppedType -> "roadmap_item_dropped"
    ItemMovedFirstType -> "roadmap_item_moved_first"
    ItemPrSetType -> "roadmap_item_pr_set"
    CodeTakenOutType -> "roadmap_code_taken_out"
    ItemBuildingType -> "roadmap_item_building"
    PrSeenType -> "roadmap_pr_seen"
    PrLeftOpenType -> "roadmap_pr_left_open"
    ItemParkedType -> "roadmap_item_parked"
    ItemReleasedType -> "roadmap_item_released"
    DeployRequestedType -> "roadmap_deploy_requested"
    DeployLiveType -> "roadmap_deploy_live"
