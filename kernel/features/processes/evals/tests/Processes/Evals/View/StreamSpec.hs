module Processes.Evals.View.StreamSpec (spec) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Maybe (isJust)
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen, cover, eval, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Evals.Api (
    ClientVersion (..),
    Command (..),
    Session (..),
    Step (..),
    Tokens (..),
    Transcript (..),
    readTranscript,
 )
import Processes.Evals.Testlib.Turns (ran, turn)
import Shared.Stored.Artifact (AbsPath)
import Shared.Testlib.Spelled (absolutePath)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "readTranscript" $ do
    describe "the steps" $ do
        it "are what each tool call did" $
            [ (tool, input, stepsOf [says "m1" [call tool input]])
            | (tool, input, _) <- toolTable
            ]
                `shouldBe` toolTable

        it "keep the order of the calls" $
            stepsOf
                [ says "m1" [bash "ls"]
                , says "m2" [call "SendMessage" []]
                , says "m2" [bash "cd docs && state next"]
                ]
                `shouldBe` [ran ["ls"], Messaged, ran ["cd", "docs"], ran ["state", "next"]]

    describe "the final text"
        $ it
            "is the lead's last text of a turn that ended well, with no tool call after it"
        $ [(why, (transcriptOf stream).final) | (why, stream, _) <- finalTable]
            `shouldBe` [(why, final) | (why, _, final) <- finalTable]

    describe "the end of the turn" $ do
        it "is the first result" $
            transcriptOf ([says "m1" [bash "ls"], finished 5] <> later)
                `shouldBe` (turn [ran ["ls"]] Nothing) {tokens = mempty {output = 5}}

        it "is the second start" $
            transcriptOf ([started, says "m1" [text "I wait."], started] <> later)
                `shouldBe` (turn [] (Just "I wait.")) {session = Just session}

    describe "the session" $ do
        it "is what the first start names, wherever it stands" $
            (transcriptOf [hookLine, started, startedOn "claude-opus-5-6" "9.9.9"]).session
                `shouldBe` Just session

        it "is none where the start leaves out the model or the client" $
            [ (transcriptOf [start]).session
            | start <-
                [ startedOn "" "2.1.357"
                , startedOn "claude-haiku-5-5" " "
                , object ["type" .= t "system", "subtype" .= t "init"]
                ]
            ]
                `shouldBe` [Nothing, Nothing, Nothing]

    describe "the tokens" $ do
        it "count both caches as input, and the output of the result alone" $
            tokensOf [spends "m1" (usage 10 200 3000 7), finished 40, finished 50]
                `shouldBe` Tokens {input = 3210, cacheRead = 200, cacheWrite = 3000, output = 40}

        it "sum the messages, each once" $
            (tokensOf [spends id' (usage 1 10 100 0) | id' <- ["m1", "m1", "m2", "m1"]]).input
                `shouldBe` 222

        it "take a count that is null, absent or no count for 0" $
            tokensOf
                [ spends "m1" ["input_tokens" .= Null, "cache_read_input_tokens" .= n 4]
                , spends "m2" ["input_tokens" .= (-3 :: Int), "cache_read_input_tokens" .= t "x"]
                , spends "m3" []
                ]
                `shouldBe` mempty {input = 4, cacheRead = 4}

    describe "any stream" $ do
        it "gives a transcript, whatever its bytes" . hedgehog $ do
            good <- forAll genStream
            bytes <- forAll (genBroken (written good))
            let transcript = readTranscript cwd bytes

            cover 10 "some steps" (not (null transcript.steps))
            _ <- eval (length (show transcript))
            pure ()

        it "says the same with junk lines between its own" . hedgehog $ do
            stream <- forAll genStream
            noisy <- forAll (spliced genJunk (map line stream))

            coverTurns stream
            readTranscript cwd (Char8.unlines noisy) === transcriptOf stream

        it "says the same with a subagent's lines between its own" . hedgehog $ do
            stream <- forAll genStream
            noisy <- forAll (spliced (ofSubagent <$> genLine) stream)

            coverTurns stream
            transcriptOf noisy === transcriptOf stream

        it "counts a message once, however many lines it takes" . hedgehog $ do
            id' <- forAll genId
            spent <- forAll (usage <$> genCount <*> genCount <*> genCount <*> genCount)
            others <- forAll (Gen.list (Range.constant 0 8) genMessage)
            let one = spends id' spent
                opened = transcriptOf . ([started, one] <>)
            repeated <- forAll (spliced (pure one) others)

            cover 30 "a repeat past another" (one `elem` dropWhile (== one) repeated)
            opened repeated === opened others
  where
    -- Lines that would each change the transcript, were they read.
    later =
        [ says "m8" [bash "state next"]
        , spends "m9" (usage 1 2 3 4)
        , says "m9" [text "READY late"]
        , finished 900
        ]
    session =
        Session {model = ModelId "claude-haiku-5-5", client = ClientVersion "2.1.357"}
    coverTurns stream = do
        let transcript = transcriptOf stream
        cover 10 "some steps" (not (null transcript.steps))
        cover 10 "a final text" (isJust transcript.final)

cwd :: AbsPath
cwd = absolutePath "/work/repo"

-- | Tools, what they were given, and the steps that is.
toolTable :: [(Text, [Pair], [Step])]
toolTable =
    [ ("Bash", ["command" .= t "ls -la"], [ran ["ls", "-la"]])
    , ("Monitor", ["command" .= t "pr-ci-wait"], [ran ["pr-ci-wait"]])
    ,
        ( "Bash"
        , ["command" .= t "echo x > a.md"]
        , [Ran Command {words = ["echo", "x"], wroteFile = True}]
        )
    , ("Bash", ["command" .= t "echo $(state next)"], [UnreadState])
    ,
        ( "Agent"
        , ["subagent_type" .= t "implementer"]
        , [Spawned (AgentRole "implementer")]
        )
    , ("Task", ["subagent_type" .= t "engineer"], [Spawned (AgentRole "engineer")])
    , ("Edit", ["file_path" .= t "/work/repo/a.md"], [Edited])
    , ("Write", ["file_path" .= t "/work/repo/docs/a.md"], [Edited])
    , ("Write", ["file_path" .= t "/tmp/a.md"], [])
    , ("SendMessage", ["to" .= t "lead", "message" .= t "done"], [Messaged])
    , -- A tool no case names, and calls that lack what the tool needs.
      ("Read", ["file_path" .= t "/work/repo/a.md"], [])
    , ("Bash", [], [])
    , ("Bash", ["command" .= n 3], [])
    , ("Agent", ["description" .= t "look"], [])
    , ("Edit", [], [])
    ]

finalTable :: [(Text, [Value], Maybe Text)]
finalTable =
    [ ("a result", [says "m1" [text "READY"], finished 1], Just "READY")
    ,
        ( "a second start"
        , [started, says "m1" [text "I wait."], started]
        , Just "I wait."
        )
    ,
        ( "the last of two texts"
        , [says "m1" [text "Wait."], says "m2" [text "READY"], finished 1]
        , Just "READY"
        )
    ,
        ( "a text after a call"
        , [says "m1" [bash "ls"], says "m2" [text "READY"], finished 1]
        , Just "READY"
        )
    ,
        ( "a thought after the text"
        , [says "m1" [text "READY"], says "m1" [thought], finished 1]
        , Just "READY"
        )
    ,
        ( "a call last"
        , [says "m1" [text "I look."], says "m1" [bash "ls"], finished 1]
        , Nothing
        )
    ,
        ( "a call of an unknown tool last"
        , [says "m1" [text "I look."], says "m1" [call "Skill" []], finished 1]
        , Nothing
        )
    , ("no end", [started, says "m1" [text "READY"]], Nothing)
    ,
        ( "a result of another kind"
        , [says "m1" [text "READY"], ended "error_max_turns" ["is_error" .= True]]
        , Nothing
        )
    ,
        ( "a success that is an error"
        , [says "m1" [text "READY"], ended "success" ["is_error" .= True]]
        , Nothing
        )
    ,
        ( "a success that says nothing of errors"
        , [says "m1" [text "READY"], ended "success" []]
        , Just "READY"
        )
    ,
        ( "the client's own error text"
        , [failed "m1" [text "API error"], finished 1]
        , Nothing
        )
    , ("no text", [finished 1], Nothing)
    ]

transcriptOf :: [Value] -> Transcript
transcriptOf = readTranscript cwd . written

stepsOf :: [Value] -> [Step]
stepsOf stream = (transcriptOf stream).steps

tokensOf :: [Value] -> Tokens
tokensOf stream = (transcriptOf stream).tokens

-- * The lines a client prints

written :: [Value] -> ByteString
written = Char8.unlines . map line

line :: Value -> ByteString
line = Lazy.toStrict . encode

started :: Value
started = startedOn "claude-haiku-5-5" "2.1.357"

startedOn :: Text -> Text -> Value
startedOn model client =
    object
        [ "type" .= t "system"
        , "subtype" .= t "init"
        , "model" .= model
        , "claude_code_version" .= client
        ]

hookLine :: Value
hookLine = object ["type" .= t "system", "subtype" .= t "hook_started"]

says :: Text -> [Value] -> Value
says id' = message id' [] []

spends :: Text -> [Pair] -> Value
spends id' spent = message id' [] ["usage" .= object spent] [thought]

-- | A line of the client's own words where the agent's answer failed.
failed :: Text -> [Value] -> Value
failed id' = message id' ["error" .= t "max_output_tokens"] []

message :: Text -> [Pair] -> [Pair] -> [Value] -> Value
message id' beside inside blocks =
    object $
        [ "type" .= t "assistant"
        , "parent_tool_use_id" .= Null
        , "message" .= object (["id" .= id', "content" .= blocks] <> inside)
        ]
            <> beside

-- | Input, cache reads, cache writes and the placeholder for the output.
usage :: Natural -> Natural -> Natural -> Natural -> [Pair]
usage fresh cacheRead cacheWrite output =
    [ "input_tokens" .= fresh
    , "cache_read_input_tokens" .= cacheRead
    , "cache_creation_input_tokens" .= cacheWrite
    , "output_tokens" .= output
    ]

text :: Text -> Value
text words' = object ["type" .= t "text", "text" .= words']

thought :: Value
thought = object ["type" .= t "thinking", "thinking" .= t "READY?"]

bash :: Text -> Value
bash command = call "Bash" ["command" .= command]

call :: Text -> [Pair] -> Value
call tool input =
    object ["type" .= t "tool_use", "name" .= tool, "input" .= object input]

-- | A clean end that used this many output tokens.
finished :: Natural -> Value
finished output =
    ended
        "success"
        ["is_error" .= False, "usage" .= object ["output_tokens" .= output]]

ended :: Text -> [Pair] -> Value
ended subtype more = object (["type" .= t "result", "subtype" .= subtype] <> more)

ofSubagent :: Value -> Value
ofSubagent = \case
    Object fields -> Object (KeyMap.insert "parent_tool_use_id" (String "toolu_1") fields)
    other -> other

-- | A literal is of no one type to aeson.
t :: Text -> Text
t = id

n :: Int -> Int
n = id

-- * Generators

-- | A turn as a client prints it, whole or cut off, at times with lines after its end.
genStream :: Gen [Value]
genStream = do
    lines' <- Gen.list (Range.constant 0 8) genLine
    end <-
        Gen.element
            [[], [finished 40], [started], [says "m9" [text "READY"], finished 40]]
    pure (hookLine : started : lines' <> end)

genLine :: Gen Value
genLine =
    Gen.frequency
        [ (9, genMessage)
        ,
            ( 1
            , Gen.element [started, finished 7, ended "error_max_turns" ["is_error" .= True]]
            )
        ]

-- | A line of the turn that neither starts nor ends one.
genMessage :: Gen Value
genMessage =
    Gen.frequency
        [ (8, message <$> genId <*> pure [] <*> genUsage <*> (pure <$> genBlock))
        , (1, failed <$> genId <*> (pure <$> genBlock))
        ]
  where
    genUsage = do
        spent <- usage <$> genCount <*> genCount <*> genCount <*> genCount
        Gen.element [[], ["usage" .= object spent]]

genBlock :: Gen Value
genBlock =
    Gen.frequency
        [ (2, text <$> Gen.element ["READY done", "Shall I go on?", ""])
        , (1, pure thought)
        , (3, Gen.element [call tool input | (tool, input, _) <- toolTable])
        ]

genId :: Gen Text
genId = Gen.element ["m1", "m2", "m3", "m4"]

genCount :: Gen Natural
genCount = Gen.integral (Range.linear 1 1000)

-- | A line that says nothing of the lead's turn.
genJunk :: Gen ByteString
genJunk =
    Gen.choice
        [ Gen.bytes (Range.linear 0 12)
        , Gen.element
            [ ""
            , "null"
            , "[1]"
            , "{\"type\":"
            , "{\"type\":3}"
            , "{\"type\":\"assistant\"}"
            , "{\"type\":\"assistant\",\"message\":[]}"
            , "{\"type\":\"system\"}"
            , "{\"type\":\"rate_limit_event\"}"
            , "{\"type\":\"user\",\"message\":{\"id\":\"m1\",\"content\":[{\"type\":\"text\",\"text\":\"READY\"}]}}"
            , "\xff\xfe"
            ]
        ]

-- | The bytes with some taken out and others put in, here and there.
genBroken :: ByteString -> Gen ByteString
genBroken whole = do
    at <- Gen.int (Range.constant 0 (Bytes.length whole))
    skipped <- Gen.int (Range.linear 0 40)
    put <- Gen.bytes (Range.linear 0 20)
    let (before, after) = Bytes.splitAt at whole
    pure (before <> put <> Bytes.drop skipped after)

-- | The list with up to two generated values before each of its own, and after the last.
spliced :: Gen a -> [a] -> Gen [a]
spliced gen own = do
    parts <- traverse (\one -> (<> [one]) <$> extra) own
    (concat parts <>) <$> extra
  where
    extra = Gen.list (Range.linear 0 2) gen
