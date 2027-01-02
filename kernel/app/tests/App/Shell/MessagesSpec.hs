-- | @state-hook messages@ over the test doubles: which of the person's words a run saves, and how often.
module App.Shell.MessagesSpec (spec) where

import App.Testlib.World
import Data.Aeson (Value (Null), object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Api (Message (..), NoteEvent (UserMessage))
import Run.Event (Envelope (..), Event (OfNote))
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.Text (verbatimText)
import Shared.Stored.Words (tshow)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = before newWorld . describe "state-hook messages over the doubles" $ do
    it "saves a typed message once, word for word, at the next tool call" $ \world -> do
        _ <- boundRun world
        let said = calls Null [typed "m1" afterStart "Keep it\n  simple."]

        first <- hook world "messages" said
        hookSucceeds world "messages" said

        saved <- savedWords world
        (first.code, first.out, first.err) `shouldBe` (0, [], [])
        saved `shouldBe` [(Just (SessionId "s1"), "Keep it\n  simple.")]

    it
        "saves one typed after the last tool at the stop, and one after that at the session's end"
        $ \world -> do
            _ <- boundRun world
            let one = typed "m1" afterStart "One."
                two = typed "m2" afterStart "Two."

            hookSucceeds world "messages" (stops [one])
            hookSucceeds world "messages" (ends [one, two])

            savedTexts world >>= (`shouldBe` ["One.", "Two."])

    it "skips the run's goal and its resume line, keeping the words after that" $ \world -> do
        hookSucceeds world "begin" (typedSkill "engineer" (Just "fix the build"))
        run <- boundRun world

        hookSucceeds world "messages" $
            calls
                Null
                [ typed "m1" beforeStart "/engineer fix the build"
                , typed "m2" afterStart ("/engineer resume " <> run)
                , typed "m3" afterStart ("/engineer resume " <> run <> " and add a test")
                ]

        savedTexts world >>= (`shouldBe` ["and add a test"])

    it
        "gives each run only what was said while its session led it, from A to B and back"
        $ \world -> do
            runA <- boundRun world
            let toA = [typed "m1" (minute 1) "About A."]
                startB = typed "m2" (minute 2) "/engineer build B"
                toB = [startB, typed "m3" (minute 4) "About B."]
                backToA = [typed "m4" (minute 6) "A again."]
                hears = hookSucceeds world "messages" . calls Null

            hears toA
            later world 180
            atOther world $ do
                leadStarted world ["--notes", Text.pack otherNotes]
                hears (toA <> toB)
            later world 120
            takenOverBy world "s1" Null runA
            hears (toA <> toB <> backToA)

            inA <- savedTexts world
            inB <- savedTextsIn world otherNotes
            (inA, inB)
                `shouldBe` (["About A.", "A again."], ["/engineer build B", "About B."])

    it "saves one typed once the run stopped" $ \world -> do
        _ <- boundRun world
        stopRun world

        hookSucceeds world "messages" (stops [typed "m1" afterStart "Why?"])

        savedTexts world >>= (`shouldBe` ["Why?"])

    it "saves one typed to the old session once another took the run over" $ \world -> do
        run <- boundRun world
        takenOverBy world "s2" Null run

        hookSucceeds world "messages" (stops [typed "m1" afterStart "One more."])

        savedWords world >>= (`shouldBe` [(Just (SessionId "s1"), "One more.")])

    it "saves none at a subagent's call" $ \world -> do
        _ <- boundRun world

        hookSucceeds world "messages" $
            calls (subagentOf "implementer" "a1") [typed "m1" afterStart "Hi."]

        savedWords world >>= (`shouldBe` [])

    it "drops a message it cannot read and saves the rest" $ \world -> do
        _ <- boundRun world

        hookSucceeds world "messages" $
            stops [object ["id" .= ("m0" :: Text)], typed "m1" afterStart "Hi."]

        savedTexts world >>= (`shouldBe` ["Hi."])

    it "says nothing and fails nothing with no run" $ \world -> do
        said <- hook world "messages" (calls Null [typed "m1" afterStart "Hi."])

        (said.code, said.out, said.err) `shouldBe` (0, [], [])

-- | The words the run saved.
savedTexts :: IORef World -> IO [Text]
savedTexts world = map snd <$> savedWords world

-- | 'savedTexts' of the run of these notes.
savedTextsIn :: IORef World -> FilePath -> IO [Text]
savedTextsIn world dir = map snd . wordsOf <$> loggedIn world dir

-- | The words the run saved, by the session that said them.
savedWords :: IORef World -> IO [(Maybe SessionId, Text)]
savedWords world = wordsOf <$> logged world

wordsOf :: [Envelope] -> [(Maybe SessionId, Text)]
wordsOf envelopes =
    [ (line.session, verbatimText message.text)
    | line@Envelope {event = OfNote (UserMessage message)} <- envelopes
    ]

-- | These calls of session @s1@ at a second worktree; later calls run at @/work@ again.
atOther :: IORef World -> IO a -> IO a
atOther world calls' = addWorktree world "/other" *> bySession world "s1" "/other" calls'

-- | Before, and after, every start the world's clock tells.
beforeStart, afterStart :: Text
beforeStart = "2026-11-12T00:00:00.000Z"
afterStart = "2027-01-01T00:00:00.000Z"

-- | This many minutes, under ten, after the world's clock starts.
minute :: Int -> Text
minute n = "2026-11-13T00:0" <> tshow n <> ":00.000Z"

typed :: Text -> Text -> Text -> Value
typed message sent text = object ["id" .= message, "sent" .= sent, "text" .= text]

calls :: Value -> [Value] -> LBS.ByteString
calls agent messages =
    hookEvent
        agent
        [ "event" .= ("beforeTool" :: Text)
        , "tool" .= ("shell" :: Text)
        , "call" .= Null
        , "input" .= object ["command" .= ("ls" :: Text)]
        , "history" .= ([] :: [Text])
        , "response_model" .= Null
        , told messages
        ]

stops :: [Value] -> LBS.ByteString
stops messages = hookEvent Null (told messages : stopFields Null Null [])

ends :: [Value] -> LBS.ByteString
ends messages =
    hookEvent
        Null
        [ "event" .= ("sessionEnded" :: Text)
        , "reason" .= ("exited" :: Text)
        , "context_peak_tokens" .= Null
        , told messages
        ]

told :: [Value] -> Pair
told messages = "messages" .= messages
