{- | Which tiers a line may take. The retier command, the replay of its event
and the list before a handover all ask here, so none offers a move another
refuses.
-}
module Facts.Notes.Logic.Tiers (
    tiersFor,
    staysWhole,
    itemBound,
    movable,
    onReplay,
) where

import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Facts.Notes.Data.Derived.State (
    Bound (..),
    Captured (..),
    Item (..),
    Memory (..),
    Movable (..),
 )
import Facts.Notes.Data.Stored.Message (Message (..))
import Facts.Notes.Logic.Places (tierAt)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (FileKind (Brief, Plan))
import Shared.Stored.Tier (Tier (..))

{- | The tiers it may take, most important first: those each of its bounds
allows. Every line may be core. The current goal is never useful, as a fresh
agent reads it whole; only a fleet run outlives its goals, so only it archives
one.
-}
tiersFor :: Movable -> NonEmpty Tier
tiersFor = \case
    Free -> Core :| [Useful, Archive]
    Bound bounds -> Core :| filter (\tier -> all (elem tier . below) bounds) [Useful, Archive]
  where
    below = \case
        Rule -> [Useful]
        Decided -> [Useful]
        CurrentFleetGoal -> [Archive]
        CurrentGoal -> []
        NewestPlan -> []
        NewestBrief -> []
        FirstMessage -> []
        MessageInCore -> []

-- | Whether a fresh agent reads the line on its own, so it stands under no other.
staysWhole :: Movable -> Bool
staysWhole = \case
    Free -> False
    Bound bounds -> any whole bounds
  where
    whole = \case
        CurrentGoal -> True
        CurrentFleetGoal -> True
        NewestPlan -> True
        NewestBrief -> True
        FirstMessage -> True
        Rule -> False
        Decided -> False
        MessageInCore -> False

-- | A line under these bounds: its own and those of the lines under it, which move with it.
movable :: [Bound] -> Movable
movable = maybe Free Bound . nonEmpty

-- | What keeps the item at this seq from a tier, in a run that began then.
itemBound :: UTCTime -> Memory -> Natural -> Maybe Bound
itemBound began memory n =
    Map.lookup n memory.items >>= \case
        Plain -> Nothing
        File Plan | newestOf Plan -> Just NewestPlan
        File Brief | newestOf Brief -> Just NewestBrief
        File _ -> Nothing
        Decision -> Just Decided
        Captured (Found _) -> Nothing
        Captured (Said _)
            | isFirst -> Just FirstMessage
            | tierAt memory n == Just Core -> Just MessageInCore
            | otherwise -> Nothing
  where
    newestOf kind = Just n == (fst <$> Map.lookupMax (Map.filter (== File kind) memory.items))
    {- A message equal to the goal is never logged, so the first one logged may
    be a later one: what started the run was sent before the run began. -}
    isFirst =
        Just n
            == ( fst
                    <$> Map.lookupMin
                        ( Map.filter
                            (\case Captured (Said message) -> message.sent <= began; _ -> False)
                            memory.items
                        )
               )

{- | The line as a replay judges it: an old log may hold a move of its newest
plan or brief off core, taken before they were bound.
-}
onReplay :: Movable -> Movable
onReplay = \case
    Free -> Free
    Bound bounds -> movable (NonEmpty.filter (`notElem` [NewestPlan, NewestBrief]) bounds)
