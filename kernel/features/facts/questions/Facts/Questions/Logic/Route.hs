{- | Where a question goes: kept by the run, or up to whoever started it.

Once the run's plan is confirmed ('PlanStage'), a question its row would send
up to the user stays with the run: it rules ('sendUp'). A parent run or the
caller above it is asked as before: it applies the same rule to its own plan.

'deliver' reads the 'Principal', the run's environment. A flow does not branch
on who runs it (law Principal-blind), so the flow modules never import this
module.
-}
module Facts.Questions.Logic.Route (
    route,
    ask,
    sendUp,
    deliver,
) where

import Engine.Run.Rung (Rung)
import Engine.Run.Stored.Principal (Parent (..), Principal (..))
import Facts.Questions.Data.Derived.Routing (
    Cond (..),
    Delivery (..),
    PlanStage (..),
    Route (..),
    Rule (..),
 )
import Facts.Questions.Data.Derived.Ruling (Refusal)
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Kind,
    Question (..),
 )
import Facts.Questions.Logic.Authority (authority)
import Facts.Questions.Logic.Triage (passOn)

{- | Where a run's own question goes on this route. Put to the user, it goes
up from a row that may pass it on, and is refused where the row answers it
itself: a 'Fact' below the user. Either way it goes up as 'sendUp' says.
-}
route :: Route -> Delivery -> Rung -> Question -> Either Refusal Delivery
route how up role question = case how of
    ByRow -> Right (ask up role question.kind)
    ToUser -> up <$ passOn role question.kind question

{- | Where a role's own question goes: its own row first, then where one it
sends up goes ('sendUp').
'FitsBreakdown' never holds for a run's own question: the 10x's own Confirm is of the breakdown
itself, before any is confirmed. Asked as its row says, a question under
'PlanSettles' is one the plan does not settle, so it goes up at once. The LLM
judges every other condition, and may still forward.
-}
ask :: Delivery -> Rung -> Kind -> Delivery
ask up role kind = case authority role kind of
    Answers -> AnswerSelf
    AnswersIf RuleTest -> AnswerSelf
    AnswersIf PlanSettles -> up
    AnswersIf FitsBreakdown -> up
    AnswersIf ObviousOrAnswered -> AnswerSelf
    AnswersIf OneRetry -> AnswerSelf
    Forwards -> up
    -- Only the user's Fact cell, and the user runs no flow that asks.
    NeverAsked -> AnswerSelf

{- | Where a question the run's row sends up goes: to whoever is above, but
once the run's plan is confirmed, one bound for the user stays with the run.
-}
sendUp :: PlanStage -> Above -> Delivery
sendUp stage above = case stage of
    Planning -> Up above
    Confirmed -> case above of
        TheUser -> AnswerSelf
        ParentRun _ -> Up above
        TheCaller -> Up above

-- | Where a forwarded question goes: up to whoever started the run.
deliver :: Principal -> Above
deliver = \case
    ByUser _ -> TheUser
    ByRole parent _ _ -> ParentRun parent.run
    ByCaller _ -> TheCaller
