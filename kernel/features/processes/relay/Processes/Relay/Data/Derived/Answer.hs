{- | What came back from a host's socket. An answer can echo what it was sent, a
token too, so nothing here keeps its text.
-}
module Processes.Relay.Data.Derived.Answer (
    Reply (..),
    Silence (..),
    Answer (..),
    ErrorCode (..),
    Report (..),
    Cause (..),
    Oddity (..),
    Kind (..),
    Reason (..),
) where

import Data.ByteString (ByteString)
import Data.Text (Text)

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
    | -- | The host did not do it.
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
    | -- | One we do not know. Its text is dropped, as it could be anything.
      OtherCode
    deriving stock (Bounded, Enum, Eq, Show)

-- | All a log may hold of an unclear answer.
data Report = Report
    { method :: Text
    -- ^ The one we asked for.
    , cause :: Cause
    }
    deriving stock (Eq, Show)

data Cause = Silent Silence | Odd Oddity
    deriving stock (Eq, Show)

data Oddity = Oddity
    { size :: Int
    -- ^ In bytes.
    , kind :: Kind
    , code :: Maybe ErrorCode
    , reason :: Reason
    }
    deriving stock (Eq, Show)

data Kind
    = NotJson
    | NotAnObject
    | ResultOnly
    | ErrorOnly
    | ResultAndError
    | NoResultNoError
    deriving stock (Bounded, Enum, Eq, Show)

data Reason
    = -- | Not an object with exactly one of a result and an error.
      WrongShape
    | OtherId
    | UnreadableResult
    | -- | An error with no code.
      UnreadableError
    deriving stock (Bounded, Enum, Eq, Show)
