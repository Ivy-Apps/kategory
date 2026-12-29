module Facts.Planning.Logic.EvolveSpec (spec) where

import Facts.Planning.Api
import Shared.Stored.StepArtifact (Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Planning.Logic.Evolve" $ do
    it "takes the correction from an adjusted plan, and none from its confirm" $ do
        let correction = parseCorrection "split the second slice"
        (correctedBy . AdjustDone =<< correction) `shouldBe` correction
        correctedBy ConfirmAdjusted `shouldBe` Nothing

    it "takes the ticket from its writing, and none from a document's" $ do
        ticketOf (TicketWritten ticket) `shouldBe` Just ticket
        ticketOf (DocWritten "design.md") `shouldBe` Nothing

    it "counts a spawn in either research loop, and no hand-back" $ do
        spawnOf ResearchSpawned `shouldBe` Just ()
        spawnOf DeriskResearchSpawned `shouldBe` Just ()
        spawnOf ResearchHandedBack `shouldBe` Nothing

    it "merges the notes at their done alone" $ do
        notesDone NotesDone `shouldBe` Just ()
        notesDone DiscussAsked `shouldBe` Nothing
  where
    ticket = Url "https://github.com/o/r/issues/1"
