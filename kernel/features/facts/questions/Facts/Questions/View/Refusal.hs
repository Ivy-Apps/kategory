-- | Why a question, a ruling, an answer or a need's close is refused, in words, and the commands that fix it.
module Facts.Questions.View.Refusal (
    explainQuestion,
    needCloses,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Questions.Data.Derived.Ruling (Refusal (..))
import Facts.Questions.Data.Derived.State (EventRefusal (..))
import Facts.Questions.Data.Stored.Question (Kind (Security), kindName)
import Facts.Questions.View.Lines (answerCommand, forwardCommand, replyWords)
import Shared.Console (Failure, choose, refused)
import Shared.FixLine (Slot (..), commented, goOn, orNext, slot, slotName)
import Shared.Stored.Id (EventRef, eventIdText, eventRefText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.Words (tshow)

-- | A refused event of a question or a need. The refs are the run's open needs, which only a need's close reads.
explainQuestion :: [EventRef] -> EventRefusal -> Failure
explainQuestion open = \case
    AskedTwice qid ->
        refused
            (qidText qid)
            "it was asked already"
            (goOn `commented` "its answer is awaited")
    NotPending qid -> refused (qidText qid) "no such question is pending" goOn
    AlreadyForwarded qid ->
        refused
            (qidText qid)
            "it was forwarded: only its answer is left"
            (answerCommand qid)
    NotForwarded qid ->
        choose
            (qidText qid)
            "it was never forwarded: this run rules on it or forwards it"
            (triage qid)
    IsParked qid ->
        refused
            (qidText qid)
            "it is parked: only its answer is left"
            (answerCommand qid)
    AnsweredOtherwise qid earlier ->
        refused
            ("another answer to " <> qidText qid)
            ("it was answered already: " <> replyWords earlier)
            (goOn `commented` "the first answer stands")
    NotAllowed refusal -> case refusal of
        MayNotRule qid _ kind ->
            refused
                ("a ruling on " <> kindName kind)
                ("this run forwards a " <> kindName kind <> " question")
                ( forwardCommand qid
                    -- A refused ruling logs no raise, so the forward raises again; one asked as Security stays so.
                    <> (if kind == Security then " --raise security" else "")
                )
        MustAnswer qid _ kind ->
            refused
                ("a forward of " <> kindName kind)
                ("this run answers a " <> kindName kind <> " question itself")
                (rule qid)
        NeverAskedOf _ kind ->
            refused (kindName kind) "such a question never reaches this run" goOn
        NoBasis qid ->
            refused
                ("a ruling on " <> qidText qid)
                "a Security ruling names its basis"
                (basedRule qid)
        ConfirmedRules qid kind ->
            refused
                ("a forward of " <> kindName kind <> " to the user")
                "the plan is confirmed: this run rules on it, the user reviews the PR"
                (rule qid)
    NotAbove qid _ ->
        refused
            "the answer"
            "only whoever started the run answers it"
            (answerCommand qid `commented` "with no --by: whoever started the run answers")
    UnknownBasis qid event ->
        refused
            "unknown_basis"
            ("the basis " <> eventIdText event <> " names no line this run logged")
            (basedRule qid)
    NoOpenNeed n ->
        choose
            ("need " <> tshow n)
            "the run logged no open need at this seq: none, or one done already"
            (needCloses open)

rule :: QId -> Text
rule qid =
    Text.unwords
        [ "state rule"
        , qidText qid
        , "--answer"
        , slot AnswerSlot
        , "--why"
        , slot WhySlot
        , "--cost"
        , slot CostSlot
        ]

triage :: QId -> NonEmpty Text
triage qid =
    (rule qid `commented` "to rule on it here")
        :| [forwardCommand qid `commented` "to send it up"]

basedRule :: QId -> Text
basedRule qid =
    rule qid
        <> " --basis \"obvious:"
        <> slotName WhySlot
        <> "\""
            `commented` "or --basis with the id of the line that answered it"

-- | The close of each open need, @run:seq@ named.
needCloses :: [EventRef] -> NonEmpty Text
needCloses open =
    orNext
        "the run has no open need"
        ["state record user_needed " <> eventRefText ref <> " --done" | ref <- open]
