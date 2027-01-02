{- | A role's handling of a question. Each role is a handler: it rules on the
question or forwards it, and handlers compose (laws Forward is identity and
Chain).

'triage' refuses a ruling where the row of 'authority' forwards, a forward
where the row answers, a 'Security' ruling with no 'Basis', one under
'PlanSettles' that names no event settling it where a forward goes up, and never re-tags
a question away from 'Security' (law Ceiling).
-}
module Facts.Questions.Logic.Triage (
    triage,
    rule,
    ownLine,
    pass,
    passOn,
    raise,
    Handler,
    forwardAll,
    andThen,
) where

import Engine.Run.Rung (Rung (..))
import Facts.Questions.Data.Derived.Routing (
    Cond (PlanSettles),
    Delivery (..),
    Rule (..),
 )
import Facts.Questions.Data.Derived.Ruling (
    Decision (..),
    Reading (..),
    Refusal (..),
    Ruling (..),
    Verdict (..),
 )
import Facts.Questions.Data.Stored.Question (
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
 )
import Facts.Questions.Logic.Authority (authority)
import Shared.Stored.Id (EventId (Numbered))
import Shared.Stored.QId (QId (..))

{- | A role's handling of a question, on the kind it is raised to, where a
question its row sends up goes ('Facts.Questions.Logic.Route.sendUp').
-}
triage :: Delivery -> Rung -> Reading -> Question -> Either Refusal Verdict
triage up role reading question = case reading.choice of
    RuleOn proposal -> Ruled <$> rule up role reading.kind question proposal
    PassOn -> Forward <$> pass up role reading.kind question

{- | A role's ruling on a question, read as this kind: one its row forwards
too, where the forward would stay with the run ('Facts.Questions.Logic.Route.sendUp').
-}
rule ::
    Delivery -> Rung -> Kind -> Question -> Proposal -> Either Refusal Ruling
rule up role reading question proposal = case authority role raised.kind of
    NeverAsked -> Left (NeverAskedOf role raised.kind)
    Forwards -> case up of
        AnswerSelf -> accept raised proposal
        Up _ -> Left (MayNotRule question.qid role raised.kind)
    Answers -> accept raised proposal
    AnswersIf PlanSettles -> case up of
        AnswerSelf -> accept raised proposal
        Up _ -> acceptSettled raised proposal
    AnswersIf _ -> accept raised proposal
  where
    raised = raiseTo reading question

-- | A ruling on a question the plan settles: it names the event that does, never the question's own line.
acceptSettled :: Question -> Proposal -> Either Refusal Ruling
acceptSettled question proposal = case proposal.basis of
    Just (AnsweredBy event) | event /= ownLine question.qid -> accept question proposal
    Just (AnsweredBy _) -> unsettled
    Just (Obvious _) -> unsettled
    Nothing -> unsettled
  where
    unsettled = Left (NoBasis question.qid question.kind)

{- | The line a question's id names: the one that asked it, in the run that
did. The line a run logs of it may have other ids, which
"Facts.Questions.Logic.Decide" reads as this one.
-}
ownLine :: QId -> EventId
ownLine (QId run n) = Numbered run n

-- | A role passing a question, read as this kind, on to whoever is above: never to the user once confirmed.
pass :: Delivery -> Rung -> Kind -> Question -> Either Refusal Question
pass up role reading question =
    passOn role reading question >>= \raised -> case up of
        AnswerSelf -> Left (ConfirmedRules raised.qid raised.kind)
        Up _ -> Right raised

{- | What the role's row alone allows of a pass, wherever it goes: a run's
log replays a forward its stage refuses now ('pass').
-}
passOn :: Rung -> Kind -> Question -> Either Refusal Question
passOn role reading question = case authority role raised.kind of
    NeverAsked -> Left (NeverAskedOf role raised.kind)
    Forwards -> Right raised
    Answers -> forwardAnswered role raised
    AnswersIf _ -> Right raised
  where
    raised = raiseTo reading question

{- | A forward from a row that answers. The user is the top of the chain, so
it forwards nothing, nor does a review's lead (P17). Below them only a 'Fact'
is refused: the user's 'Fact' cell is 'NeverAsked', so one forwarded could
climb to no one (law Total). Every other kind reaches a user cell that answers
it, so a question needing the user's attention may climb (#351's user "may"
cell for 'Pick').
-}
forwardAnswered :: Rung -> Question -> Either Refusal Question
forwardAnswered role question = case role of
    User -> mustAnswer
    ReviewLead -> mustAnswer
    Worker -> belowUser
    Lead -> belowUser
    Orchestrator -> belowUser
  where
    mustAnswer = Left (MustAnswer question.qid role question.kind)
    belowUser = case question.kind of
        Fact -> mustAnswer
        Pick -> Right question
        Design -> Right question
        Scope -> Right question
        Confirm -> Right question
        Security -> Right question
        Stuck -> Right question

raiseTo :: Kind -> Question -> Question
raiseTo reading question = Question question.qid (raise question.kind reading) question.text

-- | The kind a reader gives a question: 'Security' if either is, else the reading.
raise :: Kind -> Kind -> Kind
raise asked reading = case asked of
    Security -> Security
    Fact -> reading
    Pick -> reading
    Design -> reading
    Scope -> reading
    Confirm -> reading
    Stuck -> reading

accept :: Question -> Proposal -> Either Refusal Ruling
accept question proposal
    | Security <- question.kind
    , Nothing <- proposal.basis =
        Left (NoBasis question.qid question.kind)
    | otherwise = Right (Accepted question.qid question.kind proposal)

{- | One rung's handling of a question: a Kleisli arrow, so rungs compose
with 'andThen' and 'forwardAll' is the identity.
-}
type Handler = Question -> Either Refusal Verdict

-- | The handler that passes every question on as it came.
forwardAll :: Handler
forwardAll = Right . Forward

-- | The first rung, then the next one on what it forwards.
andThen :: Handler -> Handler -> Handler
andThen first next question =
    first question >>= \case
        Ruled ruling -> Right (Ruled ruling)
        Forward forwarded -> next forwarded
