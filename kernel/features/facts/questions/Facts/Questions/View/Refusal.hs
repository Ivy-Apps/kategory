-- | Why a question, a ruling, an answer or a need's close is refused, in words, and the commands that fix it.
module Facts.Questions.View.Refusal (
    explainQuestion,
    needCloses,
    answeredBy,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Engine.Run.Stored.Principal (Principal (..))
import Facts.Questions.Data.Derived.Ruling (Refusal (..))
import Facts.Questions.Data.Derived.State (EventRefusal (..))
import Facts.Questions.Data.Stored.Question (
    Above (ParentRun),
    Kind (..),
    kindName,
 )
import Facts.Questions.Data.Stored.Question qualified as Ask
import Facts.Questions.Logic.Route qualified as Ask
import Facts.Questions.View.Lines (
    answerCommand,
    forwardCommand,
    replyWords,
    ruleCommand,
 )
import Shared.Console (Exit (..), Failure (..), choose, refused)
import Shared.FixLine (Slot (..), commented, goOn, orNext, slot, slotName)
import Shared.Stored.Id (EventRef, eventIdText, eventRefText, runIdText)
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
                (ruleCommand qid)
        NeverAskedOf _ kind ->
            refused (kindName kind) "such a question never reaches this run" goOn
        NoBasis qid kind -> case kind of
            Security ->
                refused
                    ("a ruling on " <> qidText qid)
                    "a Security ruling names its basis"
                    (obviousRule qid)
            Fact -> unsettled qid kind
            Pick -> unsettled qid kind
            Design -> unsettled qid kind
            Scope -> unsettled qid kind
            Confirm -> unsettled qid kind
            Stuck -> unsettled qid kind
        ConfirmedRules qid kind ->
            refused
                ("a forward of " <> kindName kind <> " to the user")
                "the plan is confirmed: this run rules on it, the user reviews the PR"
                (ruleCommand qid)
    NotAbove qid _ ->
        refused
            "the answer"
            "only whoever started the run answers it"
            (answerCommand qid `commented` "with no --by: whoever started the run answers")
    UnknownBasis qid event ->
        refused
            "unknown_basis"
            ("the basis " <> eventIdText event <> " names no line this run logged")
            (eventRule qid)
    NoOpenNeed n ->
        choose
            ("need " <> tshow n)
            "the run logged no open need at this seq: none, or one done already"
            (needCloses open)

-- | A ruling that names no event settling its question.
unsettled :: QId -> Kind -> Failure
unsettled qid kind =
    choose
        ("a ruling on " <> qidText qid)
        ( "a "
            <> kindName kind
            <> " ruling here names the event that settles it, never the question's own"
        )
        (eventRule qid :| [upward qid])

triage :: QId -> NonEmpty Text
triage qid =
    (ruleCommand qid `commented` "to rule on it here")
        :| [upward qid]

upward :: QId -> Text
upward qid = forwardCommand qid `commented` "to send it up"

-- | A ruling on what an event answered or settles.
eventRule :: QId -> Text
eventRule qid =
    ruleCommand qid
        <> " --basis "
        <> slot EventIdSlot
            `commented` "the id of the line that answered or settles it"

-- | A ruling on a Security question whose answer is obvious.
obviousRule :: QId -> Text
obviousRule qid =
    ruleCommand qid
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

{- | Who an answer is from: whoever @--by@ names, else whoever relays it to
the run's agent, the user or the caller. A parent run writes its answer down
itself, so the agent of a run under one gives none: it would close here a
question the parent still holds open.
-}
answeredBy :: Principal -> QId -> Maybe Above -> Either Failure Above
answeredBy principal qid = \case
    Just above -> Right above
    Nothing -> case Ask.deliver principal of
        Ask.TheUser -> Right Ask.TheUser
        Ask.TheCaller -> Right Ask.TheCaller
        ParentRun parent ->
            Left
                ( Failure
                    BadInput
                    ("the answer to " <> qidText qid)
                    ("the parent run " <> runIdText parent <> " answers it")
                    ( pure
                        "hand it back as state next prints; the parent's answer comes down to this run"
                    )
                )
