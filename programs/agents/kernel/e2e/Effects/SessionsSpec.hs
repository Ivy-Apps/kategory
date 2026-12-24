-- | The session port on a stub program, which answers as the contract says.
module Effects.SessionsSpec (spec) where

import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Doubles.Environment (runEnvironmentGiven)
import Effectful (runEff)
import Effects.FileSystem (runFileSystemIO)
import Effects.Sessions (SessionState (..), runSessionsIO, sessionState)
import State.Run.Event (SessionId (..))
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (
    Spec,
    around,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "Effects.Sessions" $ around (withSystemTempDirectory "state-sessions") $ do
    for_
        [ ("idle when its one process is", process "idle", Idle)
        , ("at work when any process is", process "idle" <> process "busy", AtWork "busy")
        , ("dead on exit 1", "exit 1\n", Dead)
        ,
            ( "not known on any other exit"
            , "echo why >&2\nexit 2\n"
            , CannotTell "exit 2: why"
            )
        ,
            ( "not known when no process is named"
            , "exit 0\n"
            , CannotTell "the session program named no process"
            )
        ]
        $ \(name, body, expected) ->
            it ("reads a session as " <> name) $ \dir -> do
                program <- stub dir body
                ask [("CHIEF_SESSIONS", program)] `shouldReturn` expected

    it "asks for the session by its id" $ \dir -> do
        program <-
            stub dir ("printf '%s ' \"$@\" > '" <> dir </> "argv" <> "'\nexit 1\n")
        _ <- ask [("CHIEF_SESSIONS", program)]
        argv <- readFile (dir </> "argv")
        argv `shouldBe` "alive s1 "

    it
        "cannot tell from a line it cannot read, a program that is not there, or none named"
        $ \dir -> do
            program <- stub dir "echo '{\"pid\":7}'\n"
            states <-
                traverse
                    ask
                    [[("CHIEF_SESSIONS", program)], [("CHIEF_SESSIONS", dir </> "gone")], []]
            states
                `shouldSatisfy` all (\case CannotTell why -> not (Text.null why); _ -> False)
  where
    ask env =
        runEff
            . runFileSystemIO
            . runEnvironmentGiven (Map.fromList env)
            . runSessionsIO
            $ sessionState (SessionId "s1")
    process kind = "echo '{\"pid\":7,\"activity\":{\"kind\":\"" <> kind <> "\"}}'\n"

stub :: FilePath -> String -> IO FilePath
stub dir body = do
    let program = dir </> "sessions"
    writeFile program ("#!/bin/sh\n" <> body)
    getPermissions program >>= setPermissions program . setOwnerExecutable True
    pure program
