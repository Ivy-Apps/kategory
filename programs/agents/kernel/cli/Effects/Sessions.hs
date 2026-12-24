{- | Which sessions run and whether one is at work, as the program the environment names in
@CHIEF_SESSIONS@ tells: the kernel knows no harness, and the program does.

The contract: @<program> alive <session id>@ exits 0 with one JSON line per
live process of the session, its state at @.activity.kind@, and a line on
stderr when it could not read some process, which may be the session's too;
exits 1 when it proved that none runs; anything else is "cannot tell".
@<program> live@ exits 0 with one JSON object, @{root, sessions}@, only when
it could judge every session: any other exit is "cannot tell".
-}
module Effects.Sessions (
    Sessions (..),
    SessionState (..),
    sessionState,
    liveSessions,
    runSessionsIO,
) where

import Control.Exception (IOException, try)
import Data.Aeson (Value, eitherDecodeStrictText, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, send)
import Effects.Environment (Environment, lookupEnv)
import Effects.FileSystem (RoFileSystem, procHere)
import State.Artifact (AbsPath, absPath)
import State.Protocol.LiveSessions (
    Activity (..),
    LiveSession (..),
    LiveSessions (..),
 )
import State.Run.Event (SessionId (..), parseSessionId)
import State.Show (firstLine, tshow)
import System.Exit (ExitCode (..))
import System.Process (readCreateProcessWithExitCode)

data Sessions :: Effect where
    StateOf :: SessionId -> Sessions m SessionState
    Live :: Sessions m (Either Text LiveSessions)

type instance DispatchOf Sessions = Dynamic

data SessionState
    = -- | Proven: no process of the session runs.
      Dead
    | -- | It runs, and every process of it waits for a prompt.
      Idle
    | -- | It runs and is not idle: the kind the program gave, as @busy@.
      AtWork Text
    | -- | Nothing is proven, and why.
      CannotTell Text
    deriving stock (Eq, Show)

sessionState :: (Sessions :> es) => SessionId -> Eff es SessionState
sessionState = send . StateOf

-- | Every session that runs, or why that cannot be told of them all.
liveSessions :: (Sessions :> es) => Eff es (Either Text LiveSessions)
liveSessions = send Live

runSessionsIO ::
    (IOE :> es, RoFileSystem :> es, Environment :> es) =>
    Eff (Sessions : es) a -> Eff es a
runSessionsIO = interpret $ \_ -> \case
    StateOf (SessionId session) ->
        either CannotTell told <$> answerTo ["alive", Text.unpack session]
    Live -> (>>= allLive) <$> answerTo ["live"]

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

told :: (ExitCode, String, String) -> SessionState
told = \case
    (ExitSuccess, out, doubt) ->
        either
            (CannotTell . Text.pack)
            (ofKinds (firstLine doubt))
            (traverse kindOf (Text.lines (Text.pack out)))
    (ExitFailure 1, _, _) -> Dead
    (ExitFailure code, _, err) -> CannotTell (failure code err)

failure :: Int -> String -> Text
failure code err = "exit " <> tshow code <> ": " <> firstLine err

{- | A session resumed twice has two processes: it is idle only when both are,
and no doubt is left of another.
-}
ofKinds :: Text -> [Text] -> SessionState
ofKinds doubt = \case
    [] -> CannotTell "the session program named no process"
    kinds -> case find (/= "idle") kinds of
        Just kind -> AtWork kind
        Nothing
            | Text.null doubt -> Idle
            | otherwise -> CannotTell doubt

kindOf :: Text -> Either String Text
kindOf line = eitherDecodeStrictText line >>= parseEither kind
  where
    kind :: Value -> Parser Text
    kind = withObject "session" $ \o -> o .: "activity" >>= (.: "kind")

allLive :: (ExitCode, String, String) -> Either Text LiveSessions
allLive = \case
    (ExitSuccess, out, _) ->
        first Text.pack (eitherDecodeStrictText (Text.pack out) >>= parseEither live)
    (ExitFailure code, _, err) -> Left (failure code err)

live :: Value -> Parser LiveSessions
live = withObject "live sessions" $ \o ->
    LiveSessions
        <$> (o .: "root" >>= path)
        <*> (o .: "sessions" >>= traverse liveSession)

liveSession :: Value -> Parser LiveSession
liveSession = withObject "session" $ \o ->
    LiveSession
        <$> (o .: "sessionId" >>= maybe (fail "an empty session id") pure . parseSessionId)
        <*> (o .: "cwd" >>= path)
        <*> (o .:? "question" >>= \asked -> o .: "activity" >>= activityOf asked)
        <*> o .:? "title"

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
