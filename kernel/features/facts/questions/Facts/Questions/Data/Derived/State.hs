-- | A run's questions as its log leaves them, what else judges an event on one, and why one is refused.
module Facts.Questions.Data.Derived.State (
    Questions (..),
    Grounds (..),
    Row (..),
    EventRefusal (..),
) where

import Data.Map.Strict (Map)
import Data.Set (Set)
import Engine.Run.Rung (Rung)
import Engine.Run.Stored.Principal (Principal)
import Facts.Questions.Data.Derived.Pending (Pending)
import Facts.Questions.Data.Derived.Routing (Delivery)
import Facts.Questions.Data.Derived.Ruling (Refusal, Ruling)
import Facts.Questions.Data.Stored.Need (Need)
import Facts.Questions.Data.Stored.Question (Above)
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventId, RunId)
import Shared.Stored.QId (QId)
import Shared.Stored.Reply (Reply)

data Questions = Questions
    { pending :: [Pending]
    -- ^ Oldest first.
    , everAsked :: Set QId
    -- ^ Every question asked, open or closed.
    , rulings :: [Ruling]
    -- ^ Every ruling the run made, oldest first.
    }
    deriving stock (Eq, Show)

-- | What the run knows beside its questions, which an event on one is judged by.
data Grounds = Grounds
    { run :: RunId
    , seen :: Set EventId
    -- ^ Every line the run logged.
    , askedOn :: Set EventId
    -- ^ Every id of the line that asked the question the event names: none when it is not pending.
    , rung :: Rung
    , principal :: Principal
    , held :: Maybe Reply
    -- ^ The answer from above the run holds to the question the event names, if any.
    , row :: Maybe Row
    -- ^ None when the question the event names is not pending, or it names none.
    , needs :: Map Natural Need
    -- ^ What the user has yet to do by hand, by the seq that logged each.
    }
    deriving stock (Eq, Show)

-- | What the run may do with one pending question, by who asked it.
data Row = Row
    { up :: Delivery
    -- ^ Where it goes when the run's row sends it up.
    , forwardsOnly :: Bool
    -- ^ The run may not rule on it.
    }
    deriving stock (Eq, Show)

-- | Why a question's event is refused. A role's choice its row refuses is a 'Refusal'.
data EventRefusal
    = -- | The question was asked already, whether pending or closed.
      AskedTwice QId
    | NotPending QId
    | -- | Forwarded already: only its answer is left.
      AlreadyForwarded QId
    | -- | An answer to, or a park of, a question the run never forwarded.
      NotForwarded QId
    | -- | Parked: only its answer is left.
      IsParked QId
    | -- | Another answer to a question answered already with this one.
      AnsweredOtherwise QId Reply
    | -- | The run's row does not allow it.
      NotAllowed Refusal
    | -- | A forward or answer naming another than whoever started the run.
      NotAbove QId Above
    | -- | A ruling whose basis names a line this run never logged.
      UnknownBasis QId EventId
    | -- | A need's @done@ naming a seq that logged no open need.
      NoOpenNeed Natural
    deriving stock (Eq, Show)
