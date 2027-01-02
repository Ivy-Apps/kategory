-- | A finding the run keeps, who found it and the lines of code it cites.
module Facts.Notes.Data.Stored.Fact (
    Fact (..),
    Origin (..),
    Piece (..),
    pieceText,
    Cited (..),
    LineSpan,
    lineSpan,
    firstLine,
    lastLine,
) where

import Data.Text (Text)
import Shared.Stored.FilePath (Line, Path)
import Shared.Stored.Id (SpanId)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Text (Verbatim)

data Fact = Fact
    { text :: Verbatim
    , source :: Maybe NonBlank
    -- ^ Where it says it was found, as written: a place in the code, a URL, a command.
    , origin :: Origin
    , cited :: [Cited]
    -- ^ The places whose text was sure when the fact was saved: none when in doubt.
    }
    deriving stock (Eq, Show)

-- | Who brought the fact (@prov:wasGeneratedBy@).
data Origin
    = -- | The lead recorded it itself.
      ByLead
    | -- | This piece of the report the agent of this span handed back.
      FromReport SpanId Piece
    deriving stock (Eq, Show)

-- | What of a report a fact holds.
data Piece
    = -- | One numbered line, and the lines that continue it.
      NumberedLine
    | -- | All that no numbered line holds: the whole report when it has none.
      Remainder
    deriving stock (Bounded, Enum, Eq, Show)

-- | A piece, as the log spells it.
pieceText :: Piece -> Text
pieceText = \case
    NumberedLine -> "line"
    Remainder -> "remainder"

{- | Lines of a file of the run's repository and the text that stood there,
after the Web Annotation model's @TextQuoteSelector@: a later reader tells
by the text whether they changed.
-}
data Cited = Cited {path :: Path, lines :: LineSpan, text :: Verbatim}
    deriving stock (Eq, Show)

-- | The lines from a first to a last, both in it. Built only by 'lineSpan'.
data LineSpan = LineSpan Line Line
    deriving stock (Eq, Ord, Show)

-- | None when the last comes before the first.
lineSpan :: Line -> Line -> Maybe LineSpan
lineSpan start end
    | start <= end = Just (LineSpan start end)
    | otherwise = Nothing

firstLine :: LineSpan -> Line
firstLine (LineSpan start _) = start

lastLine :: LineSpan -> Line
lastLine (LineSpan _ end) = end
