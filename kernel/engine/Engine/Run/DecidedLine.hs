-- | A worker's @Decided:@ line: a design decision it tells in its hand-back.
module Engine.Run.DecidedLine (
    DecidedLine (..),
    parseDecidedLine,
) where

import Data.Foldable (asum)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Weight (Weight (..))
import Shared.Stored.Text (Verbatim, labelledValue, parseVerbatim)

-- | What was decided and how much it weighs, or a line that holds no words: it logs nothing.
data DecidedLine = Said Weight Verbatim | Blank
    deriving stock (Eq, Show)

-- | A line that opens @Decided:@ or @Decided IMPORTANT:@, read as 'labelledValue' reads one.
parseDecidedLine :: Text -> Maybe DecidedLine
parseDecidedLine line =
    asum
        [ said weight <$> labelledValue (label weight) line
        | weight <- [minBound .. maxBound]
        ]
  where
    said weight = maybe Blank (Said weight) . parseVerbatim . Text.strip
    label = \case
        Routine -> "Decided:"
        Important -> "Decided IMPORTANT:"
