{- | The facts of a run over the doubles: those of a report handed back, and
the lead's own.
-}
module App.Shell.FactsSpec (spec) where

import App.Testlib.World
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Facts.Notes.Api qualified as Notes
import Run.Event (Event (..))
import Shared.Stored.StepArtifact (nonBlankText)
import Shared.Stored.Text (verbatimText)
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldContain, shouldSatisfy)

spec :: Spec
spec = describe "a run's facts over the doubles" $ before newWorld $ do
    for_ ["researcher", "skeptic", "spike"] $ \role ->
        it ("keeps each numbered line of the hand-back of a " <> Text.unpack role) $ \world -> do
            _ <- startedRun world
            said <- handsBack role report world
            saved <- factsOf world
            map shape saved
                `shouldBe` [ (Just Notes.NumberedLine, "1. Pages are 25 KB, `Page.hs:150`\n   - measured", Just "Page.hs:150")
                           , (Just Notes.NumberedLine, "2. No hook saves it", Nothing)
                           , (Just Notes.Remainder, "READY looked\nAlso: it stops at 50\nGap: harness tool papercut slow grep", Nothing)
                           ]
            -- The lead reads the line the kernel took nothing of, and no other.
            filter ("state:  " `Text.isInfixOf`) said
                `shouldBe` ["state:   Also: it stops at 50"]
            length (filter ("saved facts" `Text.isInfixOf`) said) `shouldBe` 1

    it "keeps none of a worker that does no research" $ \world -> do
        _ <- startedRun world
        _ <- handsBack "implementer" report world
        factsOf world >>= (`shouldBe` [])

    it "keeps a text once, whoever brings it again" $ \world -> do
        _ <- startedRun world
        _ <- handsBack "researcher" report world
        once <- factsOf world
        _ <- stateIn world (encodeUtf8 report) ["handback", "researcher"]
        again <- called world ["record", "fact", "2. No hook saves it"]
        twice <- factsOf world
        twice `shouldBe` once
        take 1 again `shouldBe` ["fact saved already: nothing written"]

    it "keeps the lead's own fact with its source, and prints it whole" $ \world -> do
        _ <- startedRun world
        succeeds world ["record", "fact", "Two\nlines", "--source", "docs/a.md:3"]
        saved <- factsOf world
        map shape saved `shouldBe` [(Nothing, "Two\nlines", Just "docs/a.md:3")]
        recorded <- length <$> eventsOf world
        run <- runOf world
        shown <- called world ["show", run <> ":" <> Text.pack (show recorded)]
        shown `shouldContain` ["Two", "lines", "source: docs/a.md:3"]

    it "refuses a blank fact with a fix, logging nothing" $ \world -> do
        _ <- startedRun world
        refused <- state world ["record", "fact", " "]
        Text.unlines refused.err `shouldSatisfy` ("fix: " `Text.isInfixOf`)
        factsOf world >>= (`shouldBe` [])

report :: Text
report =
    "READY looked\n\n1. Pages are 25 KB, `Page.hs:150`\n   - measured\n2. No hook saves it\n\n\
    \Also: it stops at 50\nGap: harness tool papercut slow grep\n"

-- | A worker of this role spawned, then its report handed back by its hook: what the lead is told.
handsBack :: Text -> Text -> IORef World -> IO [Text]
handsBack role text world = do
    spawnedAndBound world role "a1" "Topic: the store"
    (.out) <$> hook world "handback" (handedBackBy role "a1" text)

factsOf :: IORef World -> IO [Notes.Fact]
factsOf world = do
    events <- eventsOf world
    pure [fact | OfNote (Notes.FactLogged fact) <- events]

shape :: Notes.Fact -> (Maybe Notes.Piece, Text, Maybe Text)
shape fact = (piece, verbatimText fact.text, nonBlankText <$> fact.source)
  where
    piece = case fact.origin of
        Notes.ByLead -> Nothing
        Notes.FromReport _ found -> Just found
