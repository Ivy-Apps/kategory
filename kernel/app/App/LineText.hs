{- | What @state show <run:seq>@ prints of a line, out of its event: the text
a reader wants whole, or the line's row where no text stands for it.
-}
module App.LineText (
    LineText (..),
    lineText,
    agentText,
    voidMark,
) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (closingText)
import Run.Event
import Shared.Stored.Artifact (Artifact)
import Shared.Stored.Id (EventRef (..), eventRefText)

data LineText
    = -- | Its bytes or URL, which the store holds.
      AnArtifact Artifact
    | -- | Its text, ended by a newline.
      InWords Text
    | -- | A span's start: 'agentText' over the run's log.
      AnAgent SpanId SpanStart
    | -- | Any other line: its row, as stored.
      AsRow
    deriving stock (Eq, Show)

lineText :: Envelope -> LineText
lineText line = case line.event of
    ArtifactLogged artifact _ _ _ _ -> AnArtifact artifact
    Noted _ text _ _ -> InWords (ended text)
    Instructed instruction _ -> InWords (ended (verbatimText instruction.text))
    SpanStarted start -> AnAgent (SpanId line.seq) start
    _ -> AsRow

-- | A subagent's brief, then its hand-back, from the lines a replay keeps.
agentText :: SpanId -> SpanStart -> [Envelope] -> Text
agentText spanId start kept =
    "brief:\n" <> ended start.brief <> "\n" <> handback
  where
    handback = case closingText . snd <$> lastEnd kept spanId of
        Nothing -> "hand-back: none yet, the agent has not ended\n"
        Just Nothing -> "hand-back: none, the agent ended with no text\n"
        Just (Just text) -> "hand-back:\n" <> ended text

-- | That the line is void and which line voided it, of the lines a replay drops, if it is.
voidMark :: EventRef -> [Envelope] -> Maybe Text
voidMark ref dropped =
    listToMaybe
        [ "line "
            <> eventRefText ref
            <> " is void: "
            <> eventRefText (EventRef ref.run void.seq)
            <> " voided it"
        | void <- dropped
        , Voided n _ <- [void.event]
        , n == ref.seq
        ]

ended :: Text -> Text
ended text
    | "\n" `Text.isSuffixOf` text = text
    | otherwise = text <> "\n"
