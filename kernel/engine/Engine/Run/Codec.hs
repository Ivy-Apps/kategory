-- | How the log and the store spell a span and a weight.
module Engine.Run.Codec (
    tokenWordName,
    tokenWordText,
    weightData,
    weightOf,
) where

import Data.Aeson (Object, (.:?), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Functor ((<&>))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (TokenWord (..))
import Engine.Run.Stored.Weight (Weight (..))

-- | A hand-back token as the log and @state resume@ spell it: its wire word in lowercase.
tokenWordName :: TokenWord -> Text
tokenWordName = Text.toLower . tokenWordText

-- | A hand-back token as line 1 opens with it, on the wire (#360).
tokenWordText :: TokenWord -> Text
tokenWordText = \case
    ReadyWord -> "READY"
    NeedsDecisionWord -> "NEEDS_DECISION"
    AwaitWord -> "AWAIT"
    BlockedWord -> "BLOCKED"
    FailedWord -> "FAILED"

{- | Only an 'Important' weight writes its key: a payload without one, as
every one before weights came, is 'Routine'.
-}
weightData :: Weight -> Series
weightData = \case
    Routine -> mempty
    Important -> "important" .= True

weightOf :: Object -> Parser Weight
weightOf obj =
    obj .:? "important" <&> \case
        Just True -> Important
        Just False -> Routine
        Nothing -> Routine
