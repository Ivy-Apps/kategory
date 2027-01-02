-- | Questions, replies and rulings as text: the lines of a hand-back and of what a run prints.
module Facts.Questions.View.Lines (
    questionLine,
    replyText,
    replyWords,
    otherNote,
    replyNote,
    handback,
    rulingLine,
    answerCommand,
    forwardCommand,
    ruleCommand,
    basisSlots,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (byWeight, rulingPrefix)
import Facts.Questions.Data.Derived.Ruling (Ruling)
import Facts.Questions.Data.Stored.Question (
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
    kindName,
 )
import Shared.FixLine (Slot (..), slot, slotName)
import Shared.Stored.Id (RunId, eventIdText, runIdText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.Text (oneLineText)

-- | A question on one line, @<Kind> <qid>: <question>@, as a hand-back's @NEEDS_DECISION@ carries it (#360's wire format).
questionLine :: Question -> Text
questionLine question =
    kindName question.kind
        <> " "
        <> qidText question.qid
        <> ": "
        <> oneLineText question.text

-- | The reply's text, marked with what it asks of the run that reads it, if anything ('otherNote').
replyText :: Kind -> Reply -> Text
replyText kind reply =
    replyWords reply
        <> foldMap (\note -> " (" <> note <> ")") (otherNote kind reply)

-- | The reply's words alone.
replyWords :: Reply -> Text
replyWords = \case
    Chose answer -> answer
    Other reply -> reply

{- | What a reply to a question of this kind asks of the run that reads it:
only an 'Other' to a question that offered options to choose from. A
free-text reply to a Design or Scope question is the decision itself.
-}
otherNote :: Kind -> Reply -> Maybe Text
otherNote kind = \case
    Chose _ -> Nothing
    Other _ -> case kind of
        Design -> Nothing
        Scope -> Nothing
        Fact -> Just replyNote
        Pick -> Just replyNote
        Confirm -> Just replyNote
        Security -> Just replyNote
        Stuck -> Just replyNote

-- | What an 'Other' reply asks of the run that reads it, where 'otherNote' says it asks anything.
replyNote :: Text
replyNote =
    "none of the options: it may be a new request - re-plan for it, or take it up as one"

{- | A flow role's hand-back: its first line (#360's wire format), its run,
then a line per ruling it made, so the reader sees each one (law Audit).
-}
handback :: Text -> RunId -> [Ruling] -> Text
handback first run rulings =
    Text.unlines $
        [first, "Run: " <> runIdText run]
            <> map rulingLine (byWeight (.proposal.weight) rulings)

-- | As @state show@ lists one: what, why, and what it costs if wrong.
rulingLine :: Ruling -> Text
rulingLine ruling =
    rulingPrefix ruling.proposal.weight
        <> qidText ruling.qid
        <> " "
        <> kindName ruling.kind
        <> ": "
        <> Text.intercalate
            " - "
            (map oneLineText [proposal.answer, proposal.why, proposal.cost])
        <> foldMap ((" - basis: " <>) . basisText) proposal.basis
  where
    proposal = ruling.proposal

basisText :: Basis -> Text
basisText = \case
    AnsweredBy event -> eventIdText event
    Obvious why -> "obvious: " <> oneLineText why

-- | @state answer@ to this question, the answer a slot.
answerCommand :: QId -> Text
answerCommand qid = "state answer " <> qidText qid <> " " <> slot AnswerSlot

-- | @state forward@ of this question, up to whoever started the run.
forwardCommand :: QId -> Text
forwardCommand qid = "state forward " <> qidText qid

-- | @state rule@ on this question here, its answer, why and cost each a slot.
ruleCommand :: QId -> Text
ruleCommand qid =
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

-- | What @--basis@ takes, as its help and the line advising it spell it.
basisSlots :: Text
basisSlots = slotName EventIdSlot <> "|obvious:" <> slotName WhySlot
