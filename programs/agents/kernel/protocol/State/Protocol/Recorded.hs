{- | The @recorded@ lines a write prints: one per run of events alike, so a
write of many like events (a reviewer planted per slot) prints one line,
not one per event.
-}
module State.Protocol.Recorded (
    Moved (..),
    Folded (..),
    recordedText,
    folded,
    movedText,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Category.Step (StateName, stateNameText)

-- | One event written: its number, its name and where it left the run.
data Moved = Moved {seq :: Natural, event :: Text, reached :: StateName}
    deriving stock (Eq, Show)

{- | Events numbered @first@ to @final@, both included, each of this name and
each leaving the run at this state.
-}
data Folded = Folded {first :: Natural, final :: Natural, event :: Text, reached :: StateName}
    deriving stock (Eq, Show)

{- | @recorded 3 research.spawned -> gather@ per event, but
@recorded 3-5 reviewer_planted -> review_plan@ for events 3 to 5 alike.
-}
recordedText :: [Moved] -> Text
recordedText = foldMap (\f -> "recorded " <> foldedText f <> "\n") . folded

{- | Neighbours with the next number, the same name and the same state, as
one range. A gap in the numbers starts a new range: the range claims each
number in it.
-}
folded :: [Moved] -> [Folded]
folded = foldr add []
  where
    add m (f : rest)
        | f.first == m.seq + 1 && f.event == m.event && f.reached == m.reached =
            f {first = m.seq} : rest
    add m rest = single m : rest

-- | @3 research.spawned -> gather@: the event's number and name, and where it left the run.
movedText :: Moved -> Text
movedText = foldedText . single

-- | One event as a range of its own number.
single :: Moved -> Folded
single m = Folded m.seq m.seq m.event m.reached

foldedText :: Folded -> Text
foldedText f = numbers <> " " <> f.event <> " -> " <> stateNameText f.reached
  where
    numbers
        | f.first == f.final = tshow f.first
        | otherwise = tshow f.first <> "-" <> tshow f.final
    tshow = Text.pack . show
