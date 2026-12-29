-- | How a hand-back's line 1 reads: its token word, and the payload past it.
module Engine.Run.LineOne (lineOneWord, lineOne, tokenWordOf, tokenSplit) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (tokenWordText)
import Engine.Run.Stored.Span (TokenWord)
import Shared.Stored.Fuel (parseByName)

-- | The token word line 1 opens with, also when the rest of the hand-back does not parse.
lineOneWord :: Text -> Maybe TokenWord
lineOneWord = tokenWordOf . fst . lineOne

-- | Line 1, less the @HANDBACK @ an agent may paste as @state next@ delivered it, and the lines below.
lineOne :: Text -> (Text, [Text])
lineOne message = case Text.lines message of
    [] -> ("", [])
    top : below -> (fromMaybe top (Text.stripPrefix "HANDBACK " top), below)

-- | The token word a line 1 opens with, if any.
tokenWordOf :: Text -> Maybe TokenWord
tokenWordOf line = parseByName tokenWordText (fromMaybe written (Text.stripSuffix ":" written))
  where
    -- "READY: done" reads as "READY done": agents often colon the token.
    written = fst (tokenSplit line)

-- | Line 1's first word, and the payload after the space past it.
tokenSplit :: Text -> (Text, Text)
tokenSplit = fmap (Text.drop 1) . Text.breakOn " "
