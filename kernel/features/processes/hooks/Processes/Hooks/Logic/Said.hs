-- | What the person said to a run's lead that the run does not hold yet.
module Processes.Hooks.Logic.Said (
    Elsewhere (..),
    elsewhere,
    unsaved,
) where

import Control.Monad (guard)
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Engine.Run.Stored.Event (EngineEvent (SessionStarted))
import Facts.Notes.Api (Message (..), MessageId (..), NoteEvent (UserMessage))
import Processes.Hooks.Logic.LeadSkill (leadSkill)
import Run.Event (Envelope (..), Event (OfEngine, OfNote))
import Shared.Stored.Id (RunId, SessionId, runIdText)
import Shared.Stored.Text (Verbatim, parseVerbatim, verbatimText)

{- | What the other runs this session led hold: when it first started on each,
and the messages they logged.
-}
data Elsewhere = Elsewhere {began :: [UTCTime], held :: [MessageId]}
    deriving stock (Eq, Show)

-- | What these logs, of the session's other runs, hold.
elsewhere :: SessionId -> [NonEmpty Envelope] -> Elsewhere
elsewhere session logs =
    Elsewhere (mapMaybe (firstStart session) logs) (foldMap heldBy logs)

{- | The session's messages, oldest first, this run lacks, as it logs them;
none when the session never started on the run.

Before the session's first start on the run: from the newest lead-skill line,
one typed for an earlier run left out, else from the newest message, else
none is there. After it: all but those another run holds, as the session led
that one when they were said. A line that resumes this run by name is this
run's, wherever it was typed.
-}
unsaved ::
    SessionId ->
    Elsewhere ->
    Maybe Verbatim ->
    NonEmpty Envelope ->
    [Message] ->
    [Message]
unsaved session others goal logged messages = case firstStart session logged of
    Nothing -> []
    Just start ->
        let (before, after) = span ((<= start) . (.sent)) messages
            led = filter (\m -> named m || m.id `notElem` others.held) after
         in mapMaybe (kept run goal) (filter new (opening start before <> led))
  where
    run = (NonEmpty.head logged).run
    new message = message.id `notElem` heldBy logged
    named message = case skillArgs (verbatimText message.text) of
        Just args | Just (Just word, _) <- resumed args -> word == runIdText run
        _ -> False
    opening start before =
        let since = maximum (Nothing : [Just at | at <- others.began, at < start])
            begins message =
                isJust (skillArgs (verbatimText message.text))
                    && Just message.sent > since
            (fromSkill, rest) = break begins (reverse before)
         in case rest of
                line : _ -> line : reverse fromSkill
                [] -> take 1 (reverse before)

firstStart :: SessionId -> NonEmpty Envelope -> Maybe UTCTime
firstStart session logged =
    listToMaybe
        [ envelope.ts
        | envelope <- NonEmpty.toList logged
        , envelope.session == Just session
        , OfEngine (SessionStarted _) <- [envelope.event]
        ]

heldBy :: NonEmpty Envelope -> [MessageId]
heldBy logged =
    [m.id | e <- NonEmpty.toList logged, OfNote (UserMessage m) <- [e.event]]

{- | The message as the run logs it: none for its goal, which it holds, and
for a bare @resume@ line, whose words after this run's id are kept. Another
word after @resume@ may be the person's own, so it stays.
-}
kept :: RunId -> Maybe Verbatim -> Message -> Maybe Message
kept run goal message = do
    guard (Just (Text.strip said) /= goalText)
    case skillArgs said of
        Nothing -> Just message
        Just args -> case resumed args of
            Nothing -> message <$ guard (Just (Text.strip args) /= goalText)
            Just (Just word, rest)
                | word == runIdText run || Text.null rest -> reworded rest
            Just (_, _) -> reworded (Text.strip (Text.drop 6 (Text.stripStart args)))
  where
    said = verbatimText message.text
    goalText = Text.strip . verbatimText <$> goal
    reworded words' = (\text -> message {text}) <$> parseVerbatim words'

-- | The words after a lead skill's name, when the message is its line.
skillArgs :: Text -> Maybe Text
skillArgs said = do
    (name, args) <- Text.break isSpace <$> Text.stripPrefix "/" said
    args <$ leadSkill name

-- | The word after @resume@, if any, and the text after that; 'Nothing' for other words.
resumed :: Text -> Maybe (Maybe Text, Text)
resumed args = case Text.words args of
    "resume" : word : _ ->
        let after = Text.stripStart (Text.drop 6 (Text.stripStart args))
         in Just (Just word, Text.strip (Text.drop (Text.length word) after))
    ["resume"] -> Just (Nothing, "")
    _ -> Nothing
