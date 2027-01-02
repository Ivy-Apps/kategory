-- | What a role makes of a question: its reading, and the ruling, forward or refusal that comes of it.
module Facts.Questions.Data.Derived.Ruling (
    Reading (..),
    Decision (..),
    Ruling (..),
    reworded,
    Verdict (..),
    Refusal (..),
) where

import Engine.Run.Rung (Rung)
import Facts.Questions.Data.Stored.Question (Kind, Proposal (..), Question)
import GHC.Records (HasField (..))
import Shared.Stored.QId (QId)
import Shared.Stored.Text (OneLine)

-- | What a role made of a question: the kind it reads it as, and its choice.
data Reading = Reading {kind :: Kind, choice :: Decision}
    deriving stock (Eq, Show)

data Decision = RuleOn Proposal | PassOn
    deriving stock (Eq, Show)

{- | An accepted proposal, on the kind it ruled as. The log holds the
'Proposal', never this. Two places build one: @accept@ in
"Facts.Questions.Logic.Triage", and the feature's @evolve@, which relies on
@decide@ having taken the line. So a 'Facts.Questions.Data.Stored.Question.Security'
ruling always names its basis, and one under
'Facts.Questions.Data.Derived.Routing.PlanSettles' its event. "Facts.Questions.Api" keeps the constructor
in: others read it through the fields @qid@, @kind@ and @proposal@.
-}
data Ruling = Accepted QId Kind Proposal
    deriving stock (Eq, Show)

instance HasField "qid" Ruling QId where
    getField (Accepted qid _ _) = qid

instance HasField "kind" Ruling Kind where
    getField (Accepted _ kind _) = kind

instance HasField "proposal" Ruling Proposal where
    getField (Accepted _ _ proposal) = proposal

-- | The ruling with its answer in these words, to print: its kind and basis stay.
reworded :: OneLine -> Ruling -> Ruling
reworded answer (Accepted qid kind proposal) = Accepted qid kind proposal {answer}

-- | A forwarded question carries the kind it was raised to.
data Verdict = Ruled Ruling | Forward Question
    deriving stock (Eq, Show)

-- | A choice the role's row does not allow.
data Refusal
    = -- | The row forwards this kind.
      MayNotRule QId Rung Kind
    | {- | The row answers this kind and may not forward it: a 'Fact' below the
      user, or any kind at the user, who has no one to forward to.
      -}
      MustAnswer QId Rung Kind
    | -- | The row says this kind never reaches the role.
      NeverAskedOf Rung Kind
    | {- | A ruling on a 'Security' question names no basis, or one its plan
      settles names no event that settles it.
      -}
      NoBasis QId Kind
    | -- | A forward to the user once the run's plan is confirmed: the run rules on it.
      ConfirmedRules QId Kind
    deriving stock (Eq, Show)
