-- | A child run: what its hand-back said, and how a run stops.
module Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
) where

import Data.Text (Text)
import Engine.Graph.Effect (Waiting (..))
import Engine.Run.Stored.Principal (ChildTask (..), Op (..))
import Engine.Run.Stored.Span (Told (..))
import Engine.Run.Stored.Weight (Weight)
import Shared.Stored.Id (RunId, TaskRef (..))
import Shared.Stored.QId (QId)
import Shared.Stored.Text (OneLine)

{- | A stop and why. A run's own is over 'StopCause'; one handed to a parent
is over 'StopReason', what an agent may give.
-}
data Stop reason = Stop {reason :: reason, why :: Text}
    deriving stock (Eq, Show, Functor)

{- | What ended a run: a reason an agent gave, or chief's close of a run whose
session was gone. No command and no hand-back says the second, so chief can
tell the runs it may bring back from those that stopped.
-}
data StopCause = Gave StopReason | ClosedByChief
    deriving stock (Eq, Show)

instance Bounded StopCause where
    minBound = Gave minBound
    maxBound = ClosedByChief

instance Enum StopCause where
    fromEnum = \case
        Gave reason -> fromEnum reason
        ClosedByChief -> 1 + fromEnum (maxBound :: StopReason)
    toEnum n
        | n == fromEnum ClosedByChief = ClosedByChief
        | otherwise = Gave (toEnum n)

    -- The default runs past 'maxBound': it counts up 'Int's.
    enumFrom from = enumFromTo from maxBound

-- | What an agent may give as its reason. @replan@ ends this run; a new run starts at @Ctx@.
data StopReason = Blocked | Failed | Replan | OutOfRounds
    deriving stock (Eq, Show, Enum, Bounded)

-- | A child run of the fan-out: its run id, what it was spawned for and its worktree.
data Child = Child {run :: RunId, task :: ChildTask TaskRef, worktree :: FilePath}
    deriving stock (Eq, Show)

-- | A child's hand-back, typed: only 'AsksUp' and 'Awaits' leave it running.
data Said
    = {- | @READY@, its summary, and its weightiest ruling: 'Important' when
      any ruling line it carried is.
      -}
      Finished OneLine Weight
    | -- | A question it forwarded up, now pending in this run.
      AsksUp QId
    | -- | What it cannot wait on itself, on these refs: this run waits, then resumes the child.
      Awaits Waiting OneLine
    | -- | It stopped, for a reason its agent gave: chief's close is no hand-back.
      Ended (Stop StopReason)
    deriving stock (Eq, Show)
