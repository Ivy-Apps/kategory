{- | Where each line of a run's memory stands. Every reader asks here, so a
merged line and its target never differ in tier.
-}
module Facts.Notes.Logic.Places (
    tiers,
    tierAt,
    standingUnder,
    unsorted,
    linked,
    rest,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (
    Captured (..),
    Item (..),
    Memory (..),
    Place (..),
 )
import Facts.Notes.Data.Stored.Event (NoteEvent (Retiered))
import Facts.Notes.Data.Stored.Retier (RankedBy (ByRest), Retier (Ranked))
import Numeric.Natural (Natural)
import Shared.Stored.Tier (Tier (..))

-- | The tier of each line that has one, by its seq.
tiers :: Memory -> Map Natural Tier
tiers memory = Map.mapMaybeWithKey (\n _ -> tierAt memory n) memory.places

{- | The tier of the line at this seq, its target's where it stands under one:
none where that is unsorted or no live line. It ends, as no lines stand in a
circle ("Facts.Notes.Logic.Decide").
-}
tierAt :: Memory -> Natural -> Maybe Tier
tierAt memory n =
    Map.lookup n memory.places >>= \case
        Own tier -> Just tier
        Under target -> tierAt memory target

-- | Each line that stands under this one, under another of them too.
standingUnder :: Memory -> Natural -> [Natural]
standingUnder memory target =
    foldMap
        (\n -> n : standingUnder memory n)
        [n | (n, Under over) <- Map.toList memory.places, over == target]

-- | The messages and facts nobody gave a place, by seq.
unsorted :: Memory -> Map Natural Captured
unsorted memory =
    Map.mapMaybe
        ( \case
            Captured captured -> Just captured
            Plain -> Nothing
            File _ -> Nothing
            Decision -> Nothing
        )
        (Map.withoutKeys memory.items (Map.keysSet memory.places))

{- | The memory with each of these messages under its answer. The links come
from the order of the log and are never saved, so a message's own place wins:
ranking it unlinks it. To read by only: a move is judged without the links.
-}
linked :: Map Natural Natural -> Memory -> Memory
linked answers memory =
    memory {places = memory.places <> Map.mapMaybeWithKey under answers}
  where
    under message answer = case (Map.lookup message memory.items, Map.lookup answer memory.items) of
        (Just (Captured (Said _)), Just Decision) -> Just (Under answer)
        _ -> Nothing

{- | The last resort: a place for each line still unsorted, by its kind alone.
Every line of it is taken, as only unsorted lines stand under an unsorted one.
-}
rest :: Memory -> [NoteEvent]
rest memory =
    [ Retiered n (Ranked (tierOf captured) ByRest)
    | (n, captured) <- Map.toList (unsorted memory)
    ]
  where
    tierOf = \case
        Said _ -> Core
        Found _ -> Useful
