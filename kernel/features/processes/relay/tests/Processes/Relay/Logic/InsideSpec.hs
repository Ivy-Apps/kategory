module Processes.Relay.Logic.InsideSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Foreign.C.Error (Errno (..), eAGAIN, eCONNREFUSED, eNOENT, ePERM)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Host (
    App (..),
    PaneId (..),
    Place (..),
 )
import Processes.Relay.Data.Derived.Process (Pid, Process (..), StartTime (..))
import Processes.Relay.Logic.Inside
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the place the variables name" $ do
        it "is the socket's path as it came, and the pane" $
            for_ apps $ \(app, socket, pane) ->
                placeOf app [(socket, "/run/\xff.sock"), (pane, "w1:p1")]
                    `shouldBe` Just
                        Place
                            { app
                            , socket = "/run/\xff.sock"
                            , pane = PaneId (knownNonBlank "w1:p1")
                            }

        it "is none when either is missing or empty" $
            for_ apps $ \(app, socket, pane) ->
                for_ (incomplete socket pane) $ \environment ->
                    placeOf app environment `shouldBe` Nothing

    describe "a failed connect" $ do
        it "proves that no host runs when the socket is missing or refuses" $
            for_ [eNOENT, eCONNREFUSED] $ \(Errno number) ->
                connectFailure (Just number) `shouldBe` NobodyListens

        it "proves nothing when the queue is full, or for any other cause" $
            for_ (Nothing : [Just number | Errno number <- [eAGAIN, ePERM]]) $ \number ->
                connectFailure number `shouldBe` NoReply NotReached

    describe "the relay" $ do
        it "is inside when the pane's root process is above it" $
            decided (Clear (knownPid 10)) `shouldBe` Inside "host"

        it "is outside when the pane's root process is not: the variables leaked" $
            decided (Clear (knownPid 99)) `shouldBe` Outside

        it "is outside with no variables" $
            inside above (Nothing :: Maybe (ByteString, Answer Pid)) `shouldBe` Outside

        it "is outside when the host or the pane is gone" $
            for_ [Gone, Refused PaneNotFound] $ \answer ->
                decided answer `shouldBe` Outside

        it "cannot tell after any other error" $
            for_ (filter (/= PaneNotFound) [minBound ..]) $ \code ->
                decided (Refused code) `shouldBe` Unknown (RefusedWith code)

        it "cannot tell without a clear answer" $
            decided (Unclear silent) `shouldBe` Unknown (NoClearAnswer silent)

        it "cannot tell when no process can be read" $
            inside [] (Just ("host" :: ByteString, Clear (knownPid 10)))
                `shouldBe` Unknown NoProcessFacts

        it "exits 0 inside, 1 outside and 2 when it cannot tell" $
            map insideExit [Inside (), Outside, Unknown NoProcessFacts] `shouldBe` [0, 1, 2]

    describe "the relay with the variables of both apps" $ do
        it "gives the same whichever app answers first" . hedgehog $ do
            terminal <- (terminalPlace,) <$> forAll genAnswer
            desktop <- (desktopPlace,) <$> forAll genAnswer

            let alone = [inside above (Just answer) | answer <- [terminal, desktop]]
                insides = length [() | Inside _ <- alone]
                unknowns = length [() | Unknown _ <- alone]

            cover 5 "both inside" (insides == 2)
            cover 5 "unknown beside inside" (insides == 1 && unknowns == 1)
            cover 5 "outside beside inside" (insides == 1 && Outside `elem` alone)
            nearest above [terminal, desktop] === nearest above [desktop, terminal]

        it "is in the nearer app when both are around it" $ do
            both (Clear near) (Clear far) `shouldBe` Inside terminalPlace
            both (Clear far) (Clear near) `shouldBe` Inside desktopPlace

        it "cannot tell when one is unclear, though the other is around it" $ do
            both (Unclear silent) (Clear near) `shouldBe` Unknown (NoClearAnswer silent)
            both (Clear near) (Unclear silent) `shouldBe` Unknown (NoClearAnswer silent)

        it "is in the live app when the other's variables are left of a dead one" $ do
            both Gone (Clear far) `shouldBe` Inside desktopPlace
            both (Clear far) Gone `shouldBe` Inside terminalPlace

        it "is outside when neither is around it, or no variables are there" $ do
            both (Clear (knownPid 99)) Gone `shouldBe` Outside
            nearest above [] `shouldBe` Outside

        it "cannot tell when no process can be read" $
            nearest [] [(terminalPlace, Clear near), (desktopPlace, Gone)]
                `shouldBe` Unknown NoProcessFacts
  where
    apps =
        [ (TerminalApp, "HERDR_SOCKET_PATH", "HERDR_PANE_ID")
        , (DesktopApp, "HC_TERMINAL_SOCKET", "HC_TERMINAL_ID")
        ]
    incomplete socket pane =
        [ []
        , [(socket, "/s")]
        , [(pane, "w1:p1")]
        , [(socket, ""), (pane, "w1:p1")]
        , [(socket, "/s"), (pane, "")]
        ]
    both terminal desktop =
        nearest above [(terminalPlace, terminal), (desktopPlace, desktop)]
    decided answer = inside above (Just ("host" :: ByteString, answer))

-- | The relay's own process first.
above :: [Process]
above = [Process {pid, start = StartTime "1"} | pid <- [near, far]]

near, far :: Pid
near = knownPid 20
far = knownPid 10

silent :: Report
silent = Report {method = "ask", cause = Silent TimedOut}

terminalPlace, desktopPlace :: Place
terminalPlace = placeIn TerminalApp
desktopPlace = placeIn DesktopApp

placeIn :: App -> Place
placeIn app = Place {app, socket = "/s", pane = PaneId (knownNonBlank "p1")}

genAnswer :: Gen (Answer Pid)
genAnswer =
    Gen.choice
        [ Clear <$> Gen.element [near, far]
        , Gen.element [Clear (knownPid 99), Gone, Refused PaneNotFound]
        , Gen.element [Unclear silent, Refused OtherCode, Refused Unavailable]
        ]
