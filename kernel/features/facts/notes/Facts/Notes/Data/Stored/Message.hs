-- | What the user typed to the agent, as the harness kept it.
module Facts.Notes.Data.Stored.Message (
    Message (..),
    MessageId (..),
) where

import Data.Time (UTCTime)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Text (Verbatim)

-- | One message of the user's: its words as typed, and when it was sent, which is before it is logged.
data Message = Message {id :: MessageId, text :: Verbatim, sent :: UTCTime}
    deriving stock (Eq, Show)

-- | The harness's own id of a message, opaque here: one message is logged once by it.
newtype MessageId = MessageId NonBlank
    deriving stock (Eq, Show)
