-- | What a comparison of eval runs can say.
module Processes.Evals.Data.Derived.Outcome (
    Outcome (..),
    Doubt (..),
    Verdict (..),
    Direction (..),
    Reason (..),
    Side (..),
) where

import Engine.Run.Stored.Span (ModelId)
import Numeric.Natural (Natural)
import Processes.Evals.Data.Derived.Run (GraderVersion)

-- | What a run says beside the baseline and, where one is given, the run of the branch's start.
data Outcome
    = CannotCompare Reason
    | NotSignificant
    | -- | Against the baseline alone: a second look, at the branch's start, is due.
      Significant Direction
    | Unconfirmed Direction Doubt
    | Confirmed Direction
    deriving stock (Eq, Show)

-- | Why the branch's start does not confirm a change.
data Doubt
    = -- | It cannot be compared: 'Then' is the start here.
      StartUnfit Reason
    | StartShowsNone
    | StartShowsOpposite
    deriving stock (Eq, Show)

-- | What the test says of two comparable runs.
data Verdict = NoneSeen | Changed Direction
    deriving stock (Eq, Show)

data Direction = Worse | Better
    deriving stock (Eq, Show, Enum, Bounded)

-- | Why two runs cannot be compared. A pair of values is the earlier run's, then this run's.
data Reason
    = NoBaseline
    | OtherCases
    | OtherGrader GraderVersion GraderVersion
    | OtherModel ModelId ModelId
    | -- | Whose errors, how many, and of how many trials.
      TooManyErrors Side Natural Natural
    deriving stock (Eq, Show)

-- | This run, or the earlier one it is compared with.
data Side = Now | Then
    deriving stock (Eq, Show, Enum, Bounded)
