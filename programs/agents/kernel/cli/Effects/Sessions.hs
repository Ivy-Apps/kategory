{- | Whether a session is at work, as the program the environment names in
@CHIEF_SESSIONS@ tells: the kernel knows no harness, and the program does.

The contract: @<program> alive <session id>@ exits 0 with one JSON line per
live process of the session, its state at @.activity.kind@, and a line on
stderr when it could not read some process, which may be the session's too;
exits 1 when it proved that none runs; anything else is "cannot tell".
-}
module Effects.Sessions (
    Sessions (..),
    SessionState (..),
    sessionState,
    runSessionsIO,
) where

import Control.Exception (IOException, try)
import Data.Aeson (Value, eitherDecodeStrictText, withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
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
import State.Run.Event (SessionId (..))
import State.Show (firstLine, tshow)
import System.Exit (ExitCode (..))
import System.Process (readCreateProcessWithExitCode)

data Sessions :: Effect where
    StateOf :: SessionId -> Sessions m SessionState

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

runSessionsIO ::
    (IOE :> es, RoFileSystem :> es, Environment :> es) =>
    Eff (Sessions : es) a -> Eff es a
runSessionsIO = interpret $ \_ (StateOf (SessionId session)) ->
    lookupEnv "CHIEF_SESSIONS" >>= \case
        Nothing -> pure (CannotTell "CHIEF_SESSIONS names no session program")
        Just program -> do
            process <- procHere program ["alive", Text.unpack session]
            -- A program that does not start proves nothing of the session.
            either (\e -> CannotTell (tshow (e :: IOException))) told
                <$> liftIO (try (readCreateProcessWithExitCode process ""))

told :: (ExitCode, String, String) -> SessionState
told = \case
    (ExitSuccess, out, doubt) ->
        either
            (CannotTell . Text.pack)
            (ofKinds (firstLine doubt))
            (traverse kindOf (Text.lines (Text.pack out)))
    (ExitFailure 1, _, _) -> Dead
    (ExitFailure code, _, err) ->
        CannotTell ("exit " <> tshow code <> ": " <> firstLine err)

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
