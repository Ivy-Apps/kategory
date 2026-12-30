{- | What came back from a host's socket. An answer can echo what it was sent, a
token too, so nothing here keeps its text.
-}
module Processes.Relay.Data.Derived.Answer (
    Reply (..),
    Silence (..),
    Answer (..),
    ErrorCode (..),
    codeText,
    codeOf,
    Report (..),
    Cause (..),
    Oddity (..),
) where

import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Shared.Stored.Fuel (parseByName)

-- | How one request over the socket ended.
data Reply
    = -- | All that came until the line's end, or the connection's.
      Line ByteString
    | NoReply Silence
    | -- | There is no socket, or it refuses: the host is not running.
      NobodyListens
    deriving stock (Eq, Show)

-- | Why there is no answer from a host that may be running.
data Silence
    = NotReached
    | -- | The connection failed after it was made.
      Broken
    | TimedOut
    | -- | Longer than the relay reads.
      TooLong
    deriving stock (Bounded, Enum, Eq, Show)

data Answer a
    = Clear a
    | {- | The host answered with an error. For a new tab that does not prove that
      none started.
      -}
      Refused ErrorCode
    | -- | No host is running, so it did nothing.
      Gone
    | -- | The host may have done it, or not.
      Unclear Report
    deriving stock (Eq, Show)

data ErrorCode
    = PaneNotFound
    | WorkspaceNotFound
    | LayoutApplyFailed
    | InvalidLayout
    | InvalidRequest
    | SpawnFailed
    | Unavailable
    | -- | One we do not know. Its text is dropped, as it could be anything.
      OtherCode
    deriving stock (Bounded, Enum, Eq, Show)

-- | The word for a code, as the host sends it and a log shows it. @other@ is ours.
codeText :: ErrorCode -> Text
codeText = \case
    PaneNotFound -> "pane_not_found"
    WorkspaceNotFound -> "workspace_not_found"
    LayoutApplyFailed -> "layout_apply_failed"
    InvalidLayout -> "invalid_layout"
    InvalidRequest -> "invalid_request"
    SpawnFailed -> "spawn_failed"
    Unavailable -> "unavailable"
    OtherCode -> "other"

codeOf :: Text -> ErrorCode
codeOf = fromMaybe OtherCode . parseByName codeText

-- | All a log may hold of an unclear answer.
data Report = Report
    { method :: Text
    -- ^ The one we asked for.
    , cause :: Cause
    }
    deriving stock (Eq, Show)

data Cause
    = Silent Silence
    | -- | An answer came, of this size in bytes.
      Odd Int Oddity
    deriving stock (Eq, Show)

-- | What is wrong with an answer. Where it holds an error, with its code if any.
data Oddity
    = NotJson
    | NotAnObject
    | NoResultNoError
    | ResultAndError (Maybe ErrorCode)
    | ResultWithOtherId
    | UnreadableResult
    | ErrorWithOtherId (Maybe ErrorCode)
    | ErrorWithoutCode
    deriving stock (Eq, Show)
