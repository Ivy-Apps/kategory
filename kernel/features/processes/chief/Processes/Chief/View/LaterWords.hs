-- | The lines under an answer or a ruling: what it replaced, and the user's words that came after it.
module Processes.Chief.View.LaterWords (
    replacedNote,
    LaterWords (..),
    laterWords,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Notes.Api (
    Captured (..),
    Instruction (..),
    Item (Captured),
    Memory (..),
    Message (..),
    Reading (..),
    reading,
    standing,
 )
import Facts.Questions.Api (
    Asking (..),
    Question (..),
    questionHead,
    replyWords,
 )
import Numeric.Natural (Natural)
import Processes.Chief.Logic.RelayedAnswer (
    Decided (..),
    askerBelow,
    askingOf,
    newestDecided,
    replacedBefore,
 )
import Run.Event (Envelope)
import Run.Fold (unvoided)
import Run.Said (underQuestion)
import Run.State (Answer (..), RunState (..))
import Shared.Show (quoted)
import Shared.Stored.Id (RunId, numberedText, runIdText)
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

laterWords ::
    -- | The user's words of the line at this seq, as the view quotes them.
    (Natural -> Text -> Text) ->
    RunState ->
    NonEmpty Envelope ->
    LaterWords
laterWords quote state logged =
    LaterWords
        { under = \qid ->
            foldMap heardLine (underQuestion state kept qid)
                <> [ "  the user also said, " <> said one | one <- maybeToList (Map.lookup qid later)
                   ]
        , alone =
            [ (qid, asked qid <> " - the user said, " <> said one)
            | (qid, one) <- Map.toList (Map.withoutKeys later closed)
            ]
        }
  where
    kept = fst (unvoided (toList logged))
    heardLine n = case Map.lookup n state.memory.items of
        Just (Captured (Said message)) ->
            let said' = reading message.text (Map.lookup n state.memory.fixes)
             in ( "  message "
                    <> numberedText state.run n
                    <> ": "
                    <> quote n (verbatimText (standing said'))
                )
                    : case said' of
                        Plainly _ -> []
                        Beside _ edit -> ["    the agent wrote it as: " <> quoted (verbatimText edit)]
        _ -> []
    -- An answer newer than the words settled them: its line is no instruction.
    later =
        Map.mapMaybe
            (\one -> (one.line,one.reply,) <$> Map.lookup one.line state.instructions)
            (newestDecided state logged)
    closed =
        Set.fromList (map (.qid) state.rulings <> map (.about.qid) state.answers)
    said (n, reply, instruction) =
        "through chief: "
            <> quoted (replyWords reply)
            <> " ("
            <> quote n (verbatimText instruction.text)
            <> ")"
    asked qid =
        maybe
            (qidText qid)
            (questionHead . (.question))
            (askingOf logged qid)
