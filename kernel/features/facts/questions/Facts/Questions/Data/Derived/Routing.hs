-- | What decides where a question goes: the cells of the authority table, the run's plan stage and the ways up.
module Facts.Questions.Data.Derived.Routing (
    Cond (..),
    Rule (..),
    PlanStage (..),
    Delivery (..),
    Route (..),
) where

import Facts.Questions.Data.Stored.Question (Above)

{- | What the LLM judges before a role may answer under 'AnswersIf'. The kernel
checks only what a condition leaves in the log, such as the event a
'PlanSettles' ruling names.
-}
data Cond
    = -- | The answer is lower-impact, mostly obvious and reversible.
      RuleTest
    | {- | In a run under a parent run, its confirmed plan or its brief settles
      it, and the ruling names the event that does.
      -}
      PlanSettles
    | -- | The task plan fits the confirmed breakdown.
      FitsBreakdown
    | -- | The user already answered it, or the answer is obvious.
      ObviousOrAnswered
    | -- | No retry was spent on it yet.
      OneRetry
    deriving stock (Eq, Show, Enum, Bounded)

data Rule
    = -- | The role answers; see 'Facts.Questions.Logic.Triage.pass' for when it may still forward.
      Answers
    | -- | The role answers when the LLM judges the condition holds, else forwards.
      AnswersIf Cond
    | Forwards
    | -- | The question never reaches this role.
      NeverAsked
    deriving stock (Eq, Show)

-- | Whether the run's current plan round is confirmed.
data PlanStage = Planning | Confirmed
    deriving stock (Eq, Show, Enum, Bounded)

-- | Where a question goes next.
data Delivery
    = -- | The asking role's own row may answer it: rule, or forward it.
      AnswerSelf
    | -- | Up to whoever started the run.
      Up Above
    deriving stock (Eq, Show)

-- | How a run's own question is sent: as 'Facts.Questions.Logic.Route.ask' says, or put to the user at once.
data Route = ByRow | ToUser
    deriving stock (Eq, Show)
