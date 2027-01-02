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
    isUsersWord,
    proofSourceText,

    -- * Need
    Need (..),
    needLine,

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
    reworded,
    answerCommand,
    answerLine,
    authority,
    basisSlots,
    deliver,
    forwardCommand,
    handback,
    kindName,
    otherNote,
    parseKind,
    pass,
    passOn,
    questionHead,
    questionLine,
    replyNote,
    replyText,
    replyWords,
    route,
    rule,
    ruleCommand,
    rulingLine,
    sendUp,

    -- * Pending
    Pending (..),
    Waits (..),
    openQuestions,
    owedAnswers,
    pendingLine,

    -- * The run's questions
    EventRefusal (..),
    Grounds (..),
    Questions (..),
    Row (..),
    decide,
    evolve,
    evolveNeeds,
    forTriage,
    forwardedAsking,
    fromAbove,

    -- * Commands
    Asked (..),
    Raise (..),
    Raised (..),
    Ruled (..),
    askInfo,
    forwardInfo,
    pendingInfo,
    ruleInfo,

    -- * Refusals
    explainQuestion,
    needCloses,
    answeredBy,

    -- * An answer on its way down
    Down (..),
    Sent (..),

    -- * Tables
    AnswerRow (..),
    Line (..),
    QuestionRow (..),
    RulingBasis (..),
    RulingRow (..),
    Standing (..),
    TableReading (..),
    UserNeedBlockRow (..),
    UserNeedRow (..),
    answerInsert,
    projection,
    questionInsert,
    rows,
    rulingInsert,
    userNeedBlockInsert,
    userNeedInsert,
) where

import Facts.Questions.Data.Derived.Down (Down (..), Sent (..))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Derived.Routing (
    Cond (..),
    Delivery (..),
    PlanStage (..),
    Route (..),
    Rule (..),
 )
import Facts.Questions.Data.Derived.Ruling (
    Decision (..),
    Reading (..),
    Refusal (..),
    Ruling,
    reworded,
 )
import Facts.Questions.Data.Derived.State (
    EventRefusal (..),
    Grounds (..),
    Questions (..),
    Row (..),
 )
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
    isUsersWord,
 )
import Facts.Questions.Data.Stored.Event (QuestionEvent (..), questionEventType)
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (
    Above (..),
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
    kindName,
    parseKind,
 )
import Facts.Questions.Logic.Authority (authority)
import Facts.Questions.Logic.Decide (
    decide,
    forTriage,
    forwardedAsking,
    fromAbove,
 )
import Facts.Questions.Logic.Evolve (evolve, evolveNeeds)
import Facts.Questions.Logic.Route (deliver, route, sendUp)
import Facts.Questions.Logic.Triage (pass, passOn, rule)
import Facts.Questions.View.Asked (
    answerLine,
    needLine,
    openQuestions,
    owedAnswers,
    pendingLine,
    questionHead,
 )
import Facts.Questions.View.Command (
    Asked (..),
    Raise (..),
    Raised (..),
    Ruled (..),
    askInfo,
    forwardInfo,
    pendingInfo,
    ruleInfo,
 )
import Facts.Questions.View.Lines (
    answerCommand,
    basisSlots,
    forwardCommand,
    handback,
    otherNote,
    questionLine,
    replyNote,
    replyText,
    replyWords,
    ruleCommand,
    rulingLine,
 )
import Facts.Questions.View.Proof (proofSourceText)
import Facts.Questions.View.Refusal (answeredBy, explainQuestion, needCloses)
import Facts.Questions.View.Table (
    AnswerRow (..),
    Line (..),
    QuestionRow (..),
    RulingBasis (..),
    RulingRow (..),
    Standing (..),
    TableReading (..),
    UserNeedBlockRow (..),
    UserNeedRow (..),
    answerInsert,
    projection,
    questionInsert,
    rows,
    rulingInsert,
    userNeedBlockInsert,
    userNeedInsert,
 )
