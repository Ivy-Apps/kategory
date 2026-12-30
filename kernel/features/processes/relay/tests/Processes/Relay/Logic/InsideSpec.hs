module Processes.Relay.Logic.InsideSpec (spec) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Foreign.C.Error (Errno (..), eACCES, eAGAIN, eCONNREFUSED, eNOENT)
import Processes.Relay.Data.Derived.Answer
import Processes.Relay.Data.Derived.Environment (knownName)
import Processes.Relay.Data.Derived.Host (
    PaneId (..),
    Place (..),
    Variables (..),
 )
import Processes.Relay.Data.Derived.Process (Pid, Process (..), StartTime (..))
import Processes.Relay.Logic.Inside
import Processes.Relay.Testlib.ProcessGen (knownPid)
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "the place the variables name" $ do
        it "is the socket's path as it came, and the pane" $
            placeOf variables [("SOCKET", "/run/\xff.sock"), ("PANE", "w1:p1")]
                `shouldBe` Just
                    Place
                        { socket = "/run/\xff.sock"
                        , pane = PaneId (knownNonBlank "w1:p1")
                        }

        it "is none when either is missing or empty" $
            for_ incomplete $ \environment ->
                placeOf variables environment `shouldBe` Nothing

    describe "a failed connect" $ do
        it "proves that no host runs when the socket is missing or refuses" $
            for_ [eNOENT, eCONNREFUSED] $ \(Errno number) ->
                connectFailure (Just number) `shouldBe` NobodyListens

        it "proves nothing when the queue is full, or for any other cause" $
            for_ (Nothing : [Just number | Errno number <- [eAGAIN, eACCES]]) $ \number ->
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
  where
    variables = Variables {socket = knownName "SOCKET", pane = knownName "PANE"}
    incomplete =
        [ []
        , [("SOCKET", "/s")]
        , [("PANE", "w1:p1")]
        , [("SOCKET", ""), ("PANE", "w1:p1")]
        , [("SOCKET", "/s"), ("PANE", "")]
        ]
    above = [process 20, process 10]
    process number = Process {pid = knownPid number, start = StartTime "1"}
    decided answer = inside above (Just ("host" :: ByteString, answer))
    silent = Report {method = "ask", cause = Silent TimedOut}
