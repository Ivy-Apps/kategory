-- | What was asked, as a run prints it: the questions open and answered, and what the user owes.
module Facts.Questions.View.Asked (
    pendingLine,
    openQuestions,
    questionHead,
    answerLine,
    needLine,
    owedAnswers,
) where

import Data.Foldable (toList)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Facts.Questions.Data.Derived.Pending (Pending (..), Waits (..))
import Facts.Questions.Data.Stored.Asking (Asker (..), Asking (..))
import Facts.Questions.Data.Stored.Decider (Decider (..), Proof (..))
import Facts.Questions.Data.Stored.Need (Need (..))
import Facts.Questions.Data.Stored.Question (Question (..), kindName)
import Facts.Questions.View.Lines (otherNote, replyText, replyWords)
import Facts.Questions.View.Proof (proofSourceText)
import Numeric.Natural (Natural)
import Shared.Layout (Section, capped, titled)
import Shared.Show (quoted)
import Shared.Stored.Artifact (uriText)
import Shared.Stored.Id (RunId, TaskRef (..), numberedText, runIdText)
import Shared.Stored.QId (qidText)
import Shared.Stored.Quote (Quote)
import Shared.Stored.Reply (Reply)
import Shared.Stored.StepArtifact (nonBlankText, taskIdText)
import Shared.Stored.Text (oneLineText, verbatimText)
import Shared.Stored.Words (tshow)

-- | An open question on one line: what it waits on and who asked it.
pendingLine :: Pending -> Text
pendingLine p =
    qidText p.asking.question.qid
        <> " "
        <> kindName p.asking.question.kind
        <> " "
        <> waiting p.waits
        <> " from "
        <> askerText p.asking.from
        <> ": "
        <> oneLineText p.asking.question.text
  where
    waiting = \case
        ForTriage -> "to triage"
        ForAnswer -> "forwarded"
        ForLater why -> "parked (" <> oneLineText why <> ")"
    askerText = \case
        Itself -> "this run"
        Subagent (AgentRole role) -> role
        ChildRun run -> runIdText run

-- | The open questions, newest first, under their count: given oldest first.
openQuestions :: [Pending] -> [Section]
openQuestions pending =
    titled
        ("open questions (" <> tshow (length pending) <> "):")
        (capped "state pending" (reverse (map pendingLine pending)))

{- | A forwarded question and the answer that came down, and who decided it
when chief relayed it.
-}
answerLine ::
    -- | A proof's quote as the review shows one.
    (Quote -> Text) ->
    Question ->
    Decider ->
    Reply ->
    Text
answerLine quoteText about decider given =
    questionHead about
        <> " - "
        <> case decider of
            InAgentSession -> replyText about.kind given
            UserSaid words' ->
                relayed ("the user, through chief: " <> quoted (verbatimText words'))
            ByProof proof ->
                relayed
                    ( "chief, on its own: "
                        <> quoted (quoteText proof.quote)
                        <> ", "
                        <> proofSourceText proof
                    )
  where
    relayed who =
        Text.unwords
            ( quoted (replyWords given)
                : map
                    (\note -> "(" <> note <> ")")
                    (maybeToList (otherNote about.kind given) <> [who])
            )

questionHead :: Question -> Text
questionHead question =
    qidText question.qid
        <> " "
        <> kindName question.kind
        <> ": "
        <> oneLineText question.text

-- | What the user must do by hand, by the line of this run that logged it.
needLine :: RunId -> Natural -> Need -> Text
needLine run n need =
    Text.unwords
        ( ["- do", numberedText run n, quoted (nonBlankText need.text)]
            <> [ "blocks "
                    <> Text.intercalate "," (map (taskIdText . (.task)) (toList need.blocks))
               | not (null need.blocks)
               ]
            <> ["at " <> uriText url | Just url <- [need.url]]
        )

-- | The answers the user owes, newest first: one per forwarded question of these, given oldest first.
owedAnswers :: [Pending] -> [Text]
owedAnswers pending =
    capped
        "state pending"
        [ "- answer " <> qidText p.asking.question.qid
        | p <- reverse pending
        , ForAnswer <- [p.waits]
        ]
