-- | The session port on a stub program, which answers as the contract says.
module App.E2E.Effects.SessionsSpec (spec) where

import App.E2E.Harness (liveJson, writeExecutable)
import Control.Monad ((<=<))
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (POSIXTime, posixSecondsToUTCTime)
import Data.Traversable (for)
import Effectful (runEff)
import Hedgehog (Gen, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Data.Stored.Event (Address (..))
import Processes.Chief.Effects.Impl.Sessions (runSessionsIO)
import Processes.Chief.Effects.Sessions (
    Reach (..),
    SessionState (..),
    liveSessions,
    sessionReach,
    sessionState,
 )
import Processes.Chief.Logic.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Testlib.LineageGen (live, running)
import Shared.Effects.Impl.FileSystem (runFileSystemIO)
import Shared.Stored.Id (SessionId (..))
import Shared.Testlib.Doubles.Environment (runEnvironmentGiven)
import Shared.Testlib.Spelled (absolutePath)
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
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Effects.Sessions" $ around (withSystemTempDirectory "state-sessions") $ do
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
                (ask =<< stub dir body) `shouldReturn` expected

    -- The program's own suite holds what it prints to the same file.
    it "reads each answer the harness's program gives" $ \dir -> do
        answers <- answersIn "golden/sessions-alive.json"
        states <- for answers (ask <=< stub dir . answering)
        states
            `shouldBe` Map.fromList
                [ ("idle" :: Text, Idle)
                , ("busy", AtWork "busy")
                , ("at a dialog", AtWork "waiting")
                , ("dead", Dead)
                , ("cannot tell", CannotTell "exit 2: why")
                , ("idle, and in a process it cannot read", CannotTell "why")
                , ("idle, and has an address", Idle)
                ]

    it
        "reads where a session takes messages in each answer the harness's program gives"
        $ \dir -> do
            answers <- answersIn "golden/sessions-alive.json"
            reaches <- for answers (askReach <=< stub dir . answering)
            reaches
                `shouldBe` Map.fromList
                    [ ("idle" :: Text, noAddress)
                    , ("busy", noAddress)
                    , ("at a dialog", noAddress)
                    , ("dead", Gone)
                    , ("cannot tell", Unreached "exit 2: why")
                    , ("idle, and in a process it cannot read", noAddress)
                    , ("idle, and has an address", ReachedAt (Address "uds:/run/s.sock"))
                    ]

    it "reaches a session by the first of its processes that has an address" $ \dir -> do
        (askReach =<< stub dir (process "idle" <> addressed "a" <> addressed "b"))
            `shouldReturn` ReachedAt (Address "a")

    it "tells no address for want of a process when none is named" $ \dir -> do
        (askReach =<< stub dir "exit 0\n")
            `shouldReturn` Unreached "the session program named no process"

    it "reads every live session the harness's program gives" $ \dir -> do
        answers <- answersIn "golden/sessions-live.json"
        told <- for answers (askLive <=< stub dir . answering)
        told
            `shouldBe` Map.fromList
                [ ("none runs" :: Text, Whole (running "/config" []))
                , ("busy", Whole (running "/config" [doing (Working "busy")]))
                ,
                    ( "idle"
                    , Whole (running "/config" [(doing Resting) {since = Just (at' 1796385600.25)}])
                    )
                , ("at a dialog", Whole (running "/config" [doing (AtDialog "input needed")]))
                ,
                    ( "asks, and has a title"
                    , Whole
                        ( running
                            "/config"
                            [ (doing (Asking "**Q: Ship it now, or wait for the review?**"))
                                { title = Just "\1046\twatch"
                                }
                            ]
                        )
                    )
                , ("cannot tell of one", Partial "exit 2: why" [doing (Working "busy")])
                ]

    it "reads back whatever the live sessions are, in their order" $ \dir -> hedgehog $ do
        let file = dir </> "live.json"
        sessions <- forAll genLiveSessions
        cover 20 "more than one session" (length sessions.sessions > 1)
        cover
            20
            "one that asks"
            (or [True | Asking _ <- map (.activity) sessions.sessions])
        cover 20 "one with a since" (any (isJust . (.since)) sessions.sessions)
        cover 20 "one with a title" (any (isJust . (.title)) sessions.sessions)

        told <- evalIO $ do
            Aeson.encodeFile file (liveJson sessions)
            askLive =<< stub dir ("cat '" <> file <> "'\n")

        told === Whole sessions

    it "reads a live session whose working directory is no absolute path" $ \dir -> do
        told <-
            (askLive <=< stub dir . answering) $
                Answer
                    0
                    [ "{\"root\":\"/c\",\"sessions\":["
                        <> "{\"sessionId\":\"s1\",\"cwd\":\"\",\"activity\":{\"kind\":\"idle\"}}]}"
                    ]
                    False

        told `shouldBe` Whole (running "/c" [live "s1" Resting])

    for_
        [ ("no JSON", "oops")
        , ("nothing", "")
        , ("a root that is no absolute path", "{\"root\":\"x\",\"sessions\":[]}")
        ,
            ( "one session it cannot read beside one it can"
            , "{\"root\":\"/c\",\"sessions\":["
                <> "{\"sessionId\":\"s1\",\"cwd\":\"/w\",\"activity\":{\"kind\":\"idle\"}},"
                <> "{\"sessionId\":\"s2\"}]}"
            )
        ]
        $ \(name, out) ->
            it ("knows of no live session from " <> name) $ \dir -> do
                told <- askLive =<< stub dir (answering (Answer 0 [out] False))
                told
                    `shouldSatisfy` \case
                        Partial why [] -> not (Text.null why)
                        _ -> False

    it "knows of no live session, and why, when the program fails outright" $ \dir -> do
        (askLive =<< stub dir (answering (Answer 2 [] True)))
            `shouldReturn` Partial "exit 2: why" []

    it "asks for all live sessions with no more words" $ \dir -> do
        argvOf askLive dir `shouldReturn` "live "

    it "asks for the session by its id" $ \dir -> do
        argvOf ask dir `shouldReturn` "alive s1 "

    it
        "cannot tell from a line it cannot read, a program that is not there, or none named"
        $ \dir -> do
            program <- stub dir "echo '{\"pid\":7}'\n"
            named <- traverse ask [program, dir </> "gone"]
            unnamed <- asking [] (sessionState (SessionId "s1"))
            (unnamed : named)
                `shouldSatisfy` all (\case CannotTell why -> not (Text.null why); _ -> False)
  where
    ask = asked $ sessionState (SessionId "s1")
    askReach = asked $ sessionReach (SessionId "s1")
    askLive = asked liveSessions
    asked act program = asking [("CHIEF_SESSIONS", program)] act
    -- The words the program is called with.
    argvOf askWith dir = do
        program <-
            stub dir ("printf '%s ' \"$@\" > '" <> dir </> "argv" <> "'\nexit 1\n")
        _ <- askWith program
        readFile (dir </> "argv")
    asking env =
        runEff
            . runFileSystemIO
            . runEnvironmentGiven (Map.fromList env)
            . runSessionsIO
    doing = live "00000000-0000-4000-8000-000000000001"
    noAddress = Unreached "the session program named no address of it"
    addressed name =
        "echo '{\"activity\":{\"kind\":\"busy\"},\"address\":\"" <> name <> "\"}'\n"
    process kind = "echo '{\"pid\":7,\"activity\":{\"kind\":\"" <> kind <> "\"}}'\n"

-- | ASCII, as the program escapes the rest.
genLiveSessions :: Gen LiveSessions
genLiveSessions = LiveSessions <$> genPath <*> Gen.list (Range.constant 0 4) session
  where
    session =
        LiveSession . SessionId
            <$> Gen.text (Range.linear 1 8) Gen.alphaNum
            <*> activity
            <*> Gen.maybe line
            <*> Gen.maybe (at' . (/ 1000) . fromIntegral <$> milliseconds)
    milliseconds = Gen.int (Range.linear 0 4102444800000)
    activity =
        Gen.frequency
            [ (1, pure Resting)
            , (2, Asking <$> line)
            , (1, AtDialog <$> line)
            , (1, Working <$> Gen.element ["busy", "shell", "starting"])
            ]
    line = Gen.text (Range.linear 0 12) Gen.ascii
    genPath = absolutePath . ("/work/" <>) <$> Gen.string (Range.linear 1 8) Gen.alphaNum

-- | This many seconds after 1970 began.
at' :: POSIXTime -> UTCTime
at' = posixSecondsToUTCTime

data Answer = Answer {exit :: Int, out :: [String], doubt :: Bool}

instance FromJSON Answer where
    parseJSON = withObject "answer" $ \o ->
        Answer <$> o .: "exit" <*> o .: "out" <*> o .: "doubt"

-- | The answers a golden file holds, each by its name.
answersIn :: FilePath -> IO (Map.Map Text Answer)
answersIn = either fail pure <=< Aeson.eitherDecodeFileStrict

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
    program <$ writeExecutable program ("#!/bin/sh\n" <> body)
