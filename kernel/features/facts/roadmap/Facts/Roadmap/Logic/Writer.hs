-- | Who logs each roadmap event.
module Facts.Roadmap.Logic.Writer (Writer (..), loggedBy) where

import Facts.Roadmap.Data.Stored.Event (RoadmapEventType (..))

data Writer
    = -- | The agent of any run, as its work: an edit of the roadmap's items.
      AnyRun
    | -- | Chief's agent, in chief's own run: what it did about an item.
      ChiefsAgent
    | -- | The watch beside chief's agent, in chief's own run: no act of the agent.
      ChiefsWatch
    deriving stock (Bounded, Enum, Eq, Show)

loggedBy :: RoadmapEventType -> Writer
loggedBy = \case
    ItemAddedType -> AnyRun
    ItemChangedType -> AnyRun
    ItemDroppedType -> AnyRun
    ItemMovedFirstType -> AnyRun
    ItemPrSetType -> AnyRun
    CodeTakenOutType -> ChiefsAgent
    ItemBuildingType -> ChiefsAgent
    PrSeenType -> ChiefsWatch
    PrLeftOpenType -> ChiefsAgent
    ItemParkedType -> ChiefsAgent
    ItemReleasedType -> ChiefsAgent
    DeployRequestedType -> ChiefsAgent
    DeployLiveType -> ChiefsAgent
