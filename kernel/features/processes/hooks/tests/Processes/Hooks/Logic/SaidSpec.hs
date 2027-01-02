module Processes.Hooks.Logic.SaidSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (EngineEvent (SessionStarted), Session (..))
import Engine.Run.Stored.Span (parseHarness)
import Facts.Notes.Api (Message (..), MessageId (..), NoteEvent (UserMessage))
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Hooks.Logic.Said (Elsewhere (..), unsaved)
import Run.Event (Envelope (..), Event (OfEngine, OfNote))
import Run.Testlib.LogLines (inSession, line)
import Shared.Stored.Id (SessionId (..), runIdText)
import Shared.Stored.StepArtifact (parseNonBlank)
import Shared.Stored.Text (parseVerbatim, verbatimText)
import Shared.Stored.Trigger (Trigger (ByInit))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "unsaved" $ do
    it "starts at the newest lead-skill line before the session's start on the run" $
        saved nowhere Nothing ["old talk", "/engineer X", "a reply"] ["later"]
            `shouldBe` ["/engineer X", "a reply", "later"]
    it "starts at the newest message before it, when no lead skill was typed" $
        saved nowhere Nothing ["old talk", "fix it"] ["later"]
            `shouldBe` ["fix it", "later"]
    it "starts at the file's start, when the session started before any message" $
        saved nowhere Nothing [] ["one", "two"] `shouldBe` ["one", "two"]
    it "takes no skill line typed for a run the session led before" $
        saved
            (Elsewhere [(said 1 "").sent] [])
            Nothing
            ["/engineer A", "about A", "start B"]
            []
            `shouldBe` ["start B"]
    it "leaves out what another run holds since the start, as back from B to A" $
        saved
            (Elsewhere [] [(said 11 "").id])
            Nothing
            ["/engineer A"]
            ["about A", "about B", "again A"]
            `shouldBe` ["/engineer A", "about A", "again A"]
    it "leaves out the run's goal, typed bare or after its skill" $
        saved nowhere (Just "X") ["/engineer X"] ["X", "Y"] `shouldBe` ["Y"]
    it "keeps only the words after a resume of this run" $
        saved
            nowhere
            Nothing
            [resume]
            [resume <> " and do Y", "/engineer resume the fix"]
            `shouldBe` ["and do Y", "the fix"]
    it "saves nothing of a session that never started on the run" $
        map (.text) (unsaved (SessionId "other") nowhere Nothing started [said 1 "hi"])
            `shouldBe` []
    it "logs each message once, in order, however the hooks fall" . hedgehog $ do
        count <- forAll (Gen.int (Range.linear 0 12))
        seen <- forAll (Gen.list (Range.linear 0 8) (Gen.int (Range.linear 0 count)))
        let messages = [said (10 + n) (Text.pack ("m" <> show n)) | n <- [1 .. count]]
            hook logged upTo = foldl' append logged (fresh logged (take upTo messages))
            fresh = unsaved session nowhere Nothing
            append logged m = logged <> pure (line (fromIntegral (length logged)) (OfNote (UserMessage m)))
        [ m
          | e <- NonEmpty.toList (foldl' hook started (seen <> [count]))
          , OfNote (UserMessage m) <- [e.event]
          ]
            === messages
  where
    nowhere = Elsewhere [] []
    resume = "/engineer resume " <> runIdText (NonEmpty.head started).run

-- | What is saved of these texts, said before the session's start on the run and after it.
saved :: Elsewhere -> Maybe Text -> [Text] -> [Text] -> [Text]
saved elsewhere goal before after =
    map (verbatimText . (.text))
        . unsaved session elsewhere (goal >>= parseVerbatim) started
        $ zipWith said [0 ..] before <> zipWith said [10 ..] after

-- | A message said at this second, its id that second's.
said :: Int -> Text -> Message
said n text =
    Message
        (MessageId (fromJust (parseNonBlank ("m" <> Text.pack (show n)))))
        (fromJust (parseVerbatim (if Text.null text then "-" else text)))
        (line (fromIntegral n) start).ts

-- | The run's log, its session started at second 9.
started :: NonEmpty Envelope
started = inSession session (line 9 start) :| []

start :: Event
start =
    OfEngine
        ( SessionStarted
            ( Session
                (fromJust (parseHarness "claude-code"))
                Nothing
                Nothing
                (ByInit Nothing)
                Nothing
            )
        )

session :: SessionId
session = SessionId "s"
