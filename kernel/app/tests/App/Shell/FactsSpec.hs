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
import Data.Time (UTCTime (..), fromGregorian)
import Facts.Notes.Api qualified as Notes
import Run.Event (Event (..))
import Shared.Stored.StepArtifact (nonBlankText)
import Shared.Stored.Text (verbatimText)
import Shared.Testlib.Spelled (titled, verbatim)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "a run's facts over the doubles" $ before newWorld $ do
    for_ ["researcher", "skeptic", "spike"] $ \role ->
        it ("keeps each numbered line of the hand-back of a " <> Text.unpack role) $ \world -> do
            _ <- startedRun world
            said <- handsBack role report world
            saved <- factsOf world
            map shape saved
                `shouldBe` [
                               ( Just Notes.NumberedLine
                               , "1. Pages are 25 KB, `Page.hs:150`\n   - measured"
                               , Just "Page.hs:150"
                               )
                           , (Just Notes.NumberedLine, "2. No hook saves it", Nothing)
                           ,
                               ( Just Notes.Remainder
                               , "READY looked\nAlso: it stops at 50\nGap: harness tool papercut slow grep"
                               , Nothing
                               )
                           ]
            -- The lead reads the line the kernel took nothing of, and no other.
            drop 1 said
                `shouldBe` [ "state: saved facts 5-7 from the report: save none of it again"
                           , "state: not numbered, together in 7:"
                           , "state:   Also: it stops at 50"
                           ]

    it "keeps none of a worker that does no research" $ \world -> do
        _ <- startedRun world
        _ <- handsBack "implementer" report world
        factsOf world >>= (`shouldBe` [])

    it "keeps none in a review run" $ \world -> do
        _ <- startedIn world ["--flow", "review", "--base", "main"]
        _ <- handsBack "researcher" report world
        loggedEvents world >>= (`shouldContain` ["span_ended"])
        factsOf world >>= (`shouldBe` [])

    it "keeps a report once, handed back by its hook, then piped in" $ \world -> do
        _ <- startedRun world
        _ <- handsBack "researcher" report world
        once <- factsOf world
        _ <- stateIn world (encodeUtf8 report) ["handback", "researcher"]
        length once `shouldBe` 3
        factsOf world >>= (`shouldBe` once)

    it "keeps a line once that a report says twice" $ \world -> do
        _ <- startedRun world
        _ <- handsBack "researcher" "1. Same\n1. Same\n" world
        saved <- factsOf world
        map (verbatimText . (.text)) saved `shouldBe` ["1. Same"]

    it "tells a lead that the run holds its fact already, and writes nothing" $ \world -> do
        _ <- startedRun world
        _ <- handsBack "researcher" report world
        once <- factsOf world
        again <- called world ["record", "fact", "2. No hook saves it"]
        twice <- factsOf world
        twice `shouldBe` once
        take 1 again `shouldBe` ["fact saved already: nothing written"]

    it "keeps the lead's own fact with its source, and prints it whole" $ \world -> do
        _ <- startedRun world
        succeeds world ["record", "fact", "Two\nlines", "--source", "docs/a.md:3"]
        saved <- factsOf world
        map shape saved `shouldBe` [(Nothing, "Two\nlines", Just "docs/a.md:3")]
        held <- length <$> eventsOf world
        run <- runOf world
        shown <- called world ["show", run <> ":" <> Text.pack (show held)]
        shown `shouldContain` ["Two", "lines", "source: docs/a.md:3"]

    it "prints a user's message whole" $ \world -> do
        run <- startedRun world
        editLog world (appendEvent (OfNote (Notes.UserMessage message)))
        shown <- called world ["show", run <> ":2"]
        shown `shouldBe` ["Fix it.", "", "  Keep the old API."]

    it "refuses a blank fact with a fix, logging nothing" $ \world -> do
        _ <- startedRun world
        refused <- state world ["record", "fact", " "]
        Text.unlines refused.err `shouldSatisfy` ("fix: " `Text.isInfixOf`)
        factsOf world >>= (`shouldBe` [])

message :: Notes.Message
message =
    Notes.Message
        { id = Notes.MessageId (titled "m1")
        , text = verbatim "Fix it.\n\n  Keep the old API."
        , sent = UTCTime (fromGregorian 2026 1 1) 0
        }

report :: Text
report =
    "READY looked\n\n1. Pages are 25 KB, `Page.hs:150`\n   - measured\n2. No hook saves it\n\n\
    \Also: it stops at 50\nGap: harness tool papercut slow grep\n"

-- | A worker of this role spawned, then its report handed back by its hook: what the lead is told.
handsBack :: Text -> Text -> IORef World -> IO [Text]
handsBack role text world = do
    spawnedAndBound world role "a1" "Topic: the store"
    foldMap Text.lines . contextOf
        <$> hook world "handback" (handedBackBy role "a1" text)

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
