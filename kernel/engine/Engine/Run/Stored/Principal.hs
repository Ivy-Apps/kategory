-- | Who started a run, and what its interface can do.
module Engine.Run.Stored.Principal (
    Principal (..),
    principalShape,
    principalPlan,
    parentRun,
    Parent (..),
    Link (..),
    ChildTask (..),
    Op (..),
) where

import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (PlanCall (..), Shape, TaskId)

{- | Who started the run, and the shape of its work: the user, who names a
round's PR at init; a parent run, which gave it a task of this shape and
plan call, read from the parent's breakdown when the run started; or the
agent that spawned this subagent with no run link, which names a round's PR
at init as the user does.
-}
data Principal = ByUser Shape | ByRole Parent Shape PlanCall | ByCaller Shape
    deriving stock (Eq, Show)

-- | What the run does to its PR, whoever started it.
principalShape :: Principal -> Shape
principalShape = \case
    ByUser shape -> shape
    ByRole _ shape _ -> shape
    ByCaller shape -> shape

-- | Who settles the run's plan: the user confirms its own run's.
principalPlan :: Principal -> PlanCall
principalPlan = \case
    ByUser _ -> ChildConfirms
    ByRole _ _ plan -> plan
    ByCaller _ -> ChildConfirms

-- | The run that started the run, if a run did.
parentRun :: Principal -> Maybe RunId
parentRun = \case
    ByRole parent _ _ -> Just parent.run
    ByUser _ -> Nothing
    ByCaller _ -> Nothing

-- | The parent run, and how it gave this run its work.
data Parent = Parent {run :: RunId, link :: Link}
    deriving stock (Eq, Show)

{- | A child of a fan-out takes a task of its parent's breakdown, or the
request its parent handed on whole; a direct child, of a parent at no
fan-out, none. Either way its questions go up to the parent.
-}
data Link = InFan (ChildTask TaskId) | Direct
    deriving stock (Eq, Show)

{- | What a fan-out's child was spawned for: a task of the 10x's breakdown,
or work no breakdown names, such as an engineer's slice or reviewer. The task is its id as the child's own run names it, and
its 'Shared.Stored.Id.TaskRef' as the parent's fan-out keeps it.
-}
data ChildTask task = Tasked task | Untasked
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

{- | What the run's interface can do: a subagent cannot ask the user or wait.
'Spawner': the harness gives the lead a tool that starts the spawns the
kernel lists, which a strict run's spawns go through
('Run.Strictness.spawning'). 'Continuer': it gives the lead a tool
that continues a subagent which handed back, with its context kept.
-}
data Op = AskUser | Await | Notify | Hooks | Background | Spawner | Continuer
    deriving stock (Eq, Ord, Show, Enum, Bounded)
