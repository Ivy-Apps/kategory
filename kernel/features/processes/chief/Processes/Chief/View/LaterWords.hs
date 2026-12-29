-- | The lines under an answer or a ruling: what it replaced, and the user's words that came after it.
module Processes.Chief.View.LaterWords (
    replacedNote,
    LaterWords (..),
    laterWords,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Notes.Api (Instruction (..))
import Facts.Questions.Api (
    Asking (..),
    Question (..),
    questionHead,
    replyWords,
 )
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askerBelow,
    askingOf,
    newestDecided,
    replacedBefore,
 )
import Run.Event (Envelope)
import Run.State (Answer (..), RunState (..))
import Shared.Show (quoted)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.Text (verbatimText)

{- | The line under an answer that replaced another one of chief's own: work
may stand on the old one. A question a child run asked had its answer handed
down, so that child is told too. None when nothing was replaced.
-}
replacedNote :: RunId -> NonEmpty Envelope -> QId -> [Text]
replacedNote run logged qid =
    [ "  replaced: chief had answered "
        <> quoted (replyWords old.reply)
        <> ". Check what you did with it"
        <> foldMap
            (\child -> " and tell run " <> runIdText child)
            (askerBelow run logged qid)
    | old <- maybeToList (replacedBefore logged qid)
    ]

{- | The user's words chief logged beside a question, as they came after its
answer or ruling and could not replace it.
-}
data LaterWords = LaterWords
    { under :: QId -> [Text]
    -- ^ The line to print under the question's answer or ruling, if there is one.
    , alone :: [(QId, Text)]
    -- ^ The same for each question with neither, as its task was parked.
    }

laterWords :: RunState -> NonEmpty Envelope -> LaterWords
laterWords state logged =
    LaterWords
        { under = \qid ->
            [ "  the user also said, " <> said one | one <- maybeToList (Map.lookup qid later)
            ]
        , alone =
            [ (qid, asked qid <> " - the user said, " <> said one)
            | (qid, one) <- Map.toList (Map.withoutKeys later closed)
            ]
        }
  where
    -- An answer newer than the words settled them: its line is no instruction.
    later =
        Map.mapMaybe
            (\one -> (one.reply,) <$> Map.lookup one.line state.instructions)
            (newestDecided state logged)
    closed =
        Set.fromList (map (.qid) state.rulings <> map (.about.qid) state.answers)
    said (reply, instruction) =
        "through chief: "
            <> quoted (replyWords reply)
            <> " ("
            <> quoted (verbatimText instruction.text)
            <> ")"
    asked qid =
        maybe
            (qidText qid)
            (questionHead . (.question))
            (askingOf logged qid)
