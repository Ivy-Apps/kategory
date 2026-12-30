module Processes.Relay.View.TicketSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Maybe (isJust)
import Hedgehog (forAll, tripping, (===))
import Processes.Relay.Data.Derived.Ticket
import Processes.Relay.Testlib.TicketGen (genTicket)
import Processes.Relay.View.Ticket (readTicket, ticketBytes)
import Shared.Stored.Id (parseRunId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "a ticket" $ do
        it "reads back as it was written" . hedgehog $ do
            ticket <- forAll genTicket

            tripping ticket ticketBytes readTicket

        it "is none when its file is cut short" . hedgehog $ do
            ticket <- forAll genTicket

            let bytes = ticketBytes ticket

            isJust (readTicket (ByteString.dropEnd 1 bytes)) === False

    describe "a launch's name" $ do
        it "names its files after the run and the restart" $
            fmap
                (\name -> map ($ name) [ticketFile, takenFile, lockFile, logFile])
                (named "f3f84609")
                `shouldBe` Just
                    [ "f3f84609-2.ticket"
                    , "f3f84609-2.taken"
                    , "f3f84609-2.lock"
                    , "f3f84609-2.log"
                    ]

        it "is none for a run whose id could leave the folder" $
            for_ ["../x", "a/b", "a.b", "a b", "\233"] $ \run ->
                named run `shouldBe` Nothing
  where
    named run = (`launchName` 2) =<< parseRunId run
