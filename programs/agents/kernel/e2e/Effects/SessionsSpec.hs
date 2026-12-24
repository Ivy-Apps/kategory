-- | The session port on a stub program, which answers as the contract says.
module Effects.SessionsSpec (spec) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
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
        [ ("at work when any process is", process "idle" <> process "busy", AtWork "busy")
        ,
            ( "at work when a process is, whatever it could not read"
            , process "busy" <> "echo why >&2\n"
            , AtWork "busy"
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

    -- The program's own suite holds what it prints to the same file.
    it "reads each answer the harness's program gives" $ \dir -> do
        answers <-
            either fail pure
                =<< Aeson.eitherDecodeFileStrict "test/golden/sessions-alive.json"
        states <- for answers $ \answer -> do
            program <- stub dir (answering answer)
            ask [("CHIEF_SESSIONS", program)]
        states
            `shouldBe` Map.fromList
                [ ("idle" :: Text, Idle)
                , ("busy", AtWork "busy")
                , ("at a dialog", AtWork "waiting")
                , ("dead", Dead)
                , ("cannot tell", CannotTell "exit 2: why")
                , ("idle, and in a process it cannot read", CannotTell "why")
                ]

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

data Answer = Answer {exit :: Int, out :: [String], doubt :: Bool}

instance FromJSON Answer where
    parseJSON = withObject "answer" $ \o ->
        Answer <$> o .: "exit" <*> o .: "out" <*> o .: "doubt"

-- | The body of a program that gives this answer, the reason for a doubt on stderr.
answering :: Answer -> String
answering answer =
    unlines $
        ["cat <<'END'"]
            <> answer.out
            <> ["END"]
            <> ["echo why >&2" | answer.doubt]
            <> ["exit " <> show answer.exit]

stub :: FilePath -> String -> IO FilePath
stub dir body = do
    let program = dir </> "sessions"
    writeFile program ("#!/bin/sh\n" <> body)
    getPermissions program >>= setPermissions program . setOwnerExecutable True
    pure program
