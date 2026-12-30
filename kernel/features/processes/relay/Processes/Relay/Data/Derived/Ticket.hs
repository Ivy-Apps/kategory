{- | What the old side hands the new tab, as a file beside the log. The tab
renames it to take it, and the old side deletes it to withdraw it, so one wins.
-}
module Processes.Relay.Data.Derived.Ticket (
    LaunchName,
    launchName,
    parseLaunchName,
    launchNameText,
    ticketFile,
    takenFile,
    lockFile,
    logFile,
    Ticket (..),
) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (Command)
import Processes.Relay.Data.Derived.Environment (Name)
import Processes.Relay.Data.Derived.Process (Process)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.Words (tshow)

{- | One launch of a run: ASCII letters, digits, @_@ and @-@, as chief reads it
and as no file name can leave its folder.
-}
newtype LaunchName = LaunchName Text
    deriving stock (Eq, Show)

-- | Nothing when the run's id, which may hold a @/@, fits no file name.
launchName :: RunId -> Natural -> Maybe LaunchName
launchName run restart = parseLaunchName (runIdText run <> "-" <> tshow restart)

parseLaunchName :: Text -> Maybe LaunchName
parseLaunchName raw
    | Text.null raw || Text.any (not . allowed) raw = Nothing
    | otherwise = Just (LaunchName raw)
  where
    allowed c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ['_', '-']

launchNameText :: LaunchName -> Text
launchNameText (LaunchName name) = name

-- | The lock file is never deleted: a second relay could then lock a new one.
ticketFile, takenFile, lockFile, logFile :: LaunchName -> FilePath
ticketFile = fileOf ".ticket"
takenFile = fileOf ".taken"
lockFile = fileOf ".lock"
logFile = fileOf ".log"

fileOf :: Text -> LaunchName -> FilePath
fileOf ending name = Text.unpack (launchNameText name <> ending)

data Ticket = Ticket
    { run :: RunId
    , runFolder :: AbsPath
    -- ^ Where @state@ finds the run.
    , nextFolder :: AbsPath
    -- ^ Where the next agent starts. It can be another one.
    , command :: Command
    -- ^ The next agent's, with all its arguments.
    , sent :: Set Name
    -- ^ The variables the tab was given. Names only: a value may be a token.
    , old :: Process
    }
    deriving stock (Eq, Show)
