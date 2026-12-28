-- | How the log and the store spell a span.
module Engine.Run.Codec (tokenWordName, tokenWordText) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (TokenWord (..))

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
