{- | Who answers a question (#351 section 4, "Ifc - who answers"). A question
is judged by the asking role's own row of 'authority', then by each parent's
row, and reaches the user when no role below may answer it.

The 'Cond' cells are judged by the LLM: no code can tell whether a Design
answer passes the rule test. The kernel checks structure only
("Facts.Questions.Logic.Triage").
-}
module Facts.Questions.Logic.Authority (authority) where

import Engine.Run.Rung (Rung (..))
import Facts.Questions.Data.Derived.Routing (Cond (..), Rule (..))
import Facts.Questions.Data.Stored.Question (Kind (..))

-- | #351's table of who answers, as #360 writes it but for a lead's 'PlanSettles' cells, keyed by rung.
authority :: Rung -> Kind -> Rule
authority = \case
    -- A worker never answers: it hands every question to its engineer.
    Worker -> const Forwards
    Lead -> \case
        Fact -> Answers
        Pick -> Answers
        Design -> AnswersIf PlanSettles
        Scope -> AnswersIf PlanSettles
        Confirm -> Forwards
        Security -> Forwards
        Stuck -> Forwards
    -- P17: a review never asks the user; each question is its lead's call.
    ReviewLead -> const Answers
    Orchestrator -> \case
        Fact -> Answers
        Pick -> Answers
        Design -> AnswersIf RuleTest
        Scope -> AnswersIf RuleTest
        Confirm -> AnswersIf FitsBreakdown
        Security -> AnswersIf ObviousOrAnswered
        Stuck -> AnswersIf OneRetry
    User -> \case
        Fact -> NeverAsked
        Pick -> Answers
        Design -> Answers
        Scope -> Answers
        Confirm -> Answers
        Security -> Answers
        Stuck -> Answers
