-- | The program @CHIEF_SESSIONS@ names, and what its answers prove.
module Processes.Chief.Effects.Impl.Sessions (
    runSessionsIO,
) where

import Control.Exception (IOException, try)
import Data.Aeson (Value, eitherDecodeStrictText, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (asum, find)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Data.Stored.Event (Address (..))
import Processes.Chief.Effects.Sessions (
    Reach (..),
    SessionState (..),
    Sessions (..),
 )
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.Impl.FileSystem (procHere)
import Shared.Show (firstLine)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Id (SessionId (..), parseSessionId)
import Shared.Stored.Words (tshow)
import System.Exit (ExitCode (..))
import System.Process (readCreateProcessWithExitCode)

runSessionsIO ::
    (IOE :> es, RoFileSystem :> es, Environment :> es) =>
    Eff (Sessions : es) a -> Eff es a
runSessionsIO = interpret $ \_ -> \case
    StateOf session -> told <$> alive session
    ReachOf session -> reached <$> alive session
    Live -> either (`Partial` []) listed <$> answerTo ["live"]
  where
    alive (SessionId session) =
        (>>= processesOf) <$> answerTo ["alive", Text.unpack session]

-- | What the program answers, or why it did not run: that proves nothing of a session.
answerTo ::
    (IOE :> es, RoFileSystem :> es, Environment :> es) =>
    [String] -> Eff es (Either Text (ExitCode, String, String))
answerTo args =
    lookupEnv "CHIEF_SESSIONS" >>= \case
        Nothing -> pure (Left "CHIEF_SESSIONS names no session program")
        Just program -> do
            process <- procHere program args
            first (\e -> tshow (e :: IOException))
                <$> liftIO (try (readCreateProcessWithExitCode process ""))

-- | What @alive@ proves of a session.
data Processes
    = None
    | -- | Those that run, and any doubt left of another.
      Some (Maybe Text) (NonEmpty Process)

data Process = Process {kind :: Text, address :: Maybe Address}

processesOf :: (ExitCode, String, String) -> Either Text Processes
processesOf = \case
    (ExitSuccess, out, err) -> do
        processes <- first Text.pack . traverse processOf . Text.lines . Text.pack $ out
        maybe
            (Left "the session program named no process")
            (Right . Some (doubtIn err))
            (nonEmpty processes)
    (ExitFailure 1, _, _) -> Right None
    (ExitFailure code, _, err) -> Left (failure code err)
  where
    doubtIn err = case firstLine err of
        "" -> Nothing
        why -> Just why

told :: Either Text Processes -> SessionState
told = \case
    Left why -> CannotTell why
    Right None -> Dead
    Right (Some doubt processes) -> ofKinds doubt (fmap (.kind) processes)

reached :: Either Text Processes -> Reach
reached = \case
    Left why -> Unreached why
    Right None -> Gone
    Right (Some _ processes) ->
        maybe
            (Unreached "the session program named no address of it")
            ReachedAt
            (asum (fmap (.address) processes))

failure :: Int -> String -> Text
failure code err = "exit " <> tshow code <> ": " <> firstLine err

{- | A session resumed twice has two processes: it is idle only when both are,
and no doubt is left of another.
-}
ofKinds :: Maybe Text -> NonEmpty Text -> SessionState
ofKinds doubt kinds = case (find (/= "idle") kinds, doubt) of
    (Just kind, _) -> AtWork kind
    (Nothing, Just why) -> CannotTell why
    (Nothing, Nothing) -> Idle

processOf :: Text -> Either String Process
processOf line = eitherDecodeStrictText line >>= parseEither process
  where
    process :: Value -> Parser Process
    process = withObject "session" $ \o ->
        Process
            <$> (o .: "activity" >>= (.: "kind"))
            <*> (fmap Address <$> o .:? "address")

listed :: (ExitCode, String, String) -> Listing
listed = \case
    (ExitSuccess, out, _) -> either ((`Partial` []) . Text.pack) Whole (parsed out)
    -- A program that failed outright printed no object: its exit says why.
    (ExitFailure code, out, err) ->
        Partial (failure code err) (either (const []) (.sessions) (parsed out))
  where
    parsed out = eitherDecodeStrictText (Text.pack out) >>= parseEither live

live :: Value -> Parser LiveSessions
live = withObject "live sessions" $ \o ->
    LiveSessions
        <$> (o .: "root" >>= path)
        <*> (o .: "sessions" >>= traverse liveSession)

liveSession :: Value -> Parser LiveSession
liveSession = withObject "session" $ \o ->
    LiveSession
        <$> (o .: "sessionId" >>= maybe (fail "an empty session id") pure . parseSessionId)
        <*> (o .:? "question" >>= \asked -> o .: "activity" >>= activityOf asked)
        <*> o .:? "title"
        <*> o .:? "since"

-- | What it does, given the question its last text ends on.
activityOf :: Maybe Text -> Value -> Parser Activity
activityOf question = withObject "activity" $ \o -> do
    kind <- o .: "kind"
    case (kind, question) of
        ("waiting", _) -> AtDialog <$> o .: "for"
        (_, Just line) -> pure (Asking line)
        ("idle", Nothing) -> pure Resting
        (_, Nothing) -> pure (Working kind)

path :: FilePath -> Parser AbsPath
path raw = maybe (fail (show raw <> " is no absolute path")) pure (absPath raw)
