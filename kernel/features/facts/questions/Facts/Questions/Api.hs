{- | The door of the questions: what a run asks, who may answer, what is still
open, and what the user has yet to do by hand.
-}
module Facts.Questions.Api (
    -- * Events
    QuestionEvent (..),
    questionEventType,
    questionEventData,
    questionEventReaders,
    questionKindName,

    -- * Asking
    Asker (..),
    Asking (..),

    -- * Decider
    Decider (..),
    Proof (..),
    ProofSource (..),
    proofSourceText,

    -- * Need
    Need (..),

    -- * Question
    Above (..),
    Basis (..),
    Cond (..),
    Decision (..),
    Delivery (..),
    Kind (..),
    PlanStage (..),
    Proposal (..),
    Question (..),
    Reading (..),
    Refusal (..),
    Route (..),
    Rule (..),
    Ruling,
    authority,
    byWeight,
    deliver,
    handback,
    kindName,
    otherNote,
    parseKind,
    pass,
    passOn,
    questionLine,
    replyText,
    replyWords,
    route,
    rule,
    rulingLine,
    sendUp,

    -- * Pending
    Pending (..),
    Waits (..),
) where

import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Codec (
    questionEventData,
    questionEventReaders,
    questionKindName,
 )
import Facts.Questions.Data.Stored.Decider (
    Decider (..),
    Proof (..),
    ProofSource (..),
 )
import Facts.Questions.Data.Stored.Event (QuestionEvent (..), questionEventType)
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Cond (..),
    Decision (..),
    Delivery (..),
    Kind (..),
    PlanStage (..),
    Proposal (..),
    Question (..),
    Reading (..),
    Refusal (..),
    Route (..),
    Rule (..),
    Ruling,
    authority,
    byWeight,
    deliver,
    handback,
    kindName,
    otherNote,
    parseKind,
    pass,
    passOn,
    questionLine,
    replyText,
    replyWords,
    route,
    rule,
    rulingLine,
    sendUp,
 )
import Facts.Questions.View.Proof (proofSourceText)
