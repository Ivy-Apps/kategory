module App.LineTextSpec (spec) where

import App.LineText
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (
    SpanEnding (..),
    SpanOrigin (..),
    TokenWord (..),
    Told (..),
    unreported,
 )
import Facts.Notes.Api (
    About (..),
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
 )
import Hedgehog (annotateShow, assert, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Run.Event
import Run.Testlib.EventGen (told)
import Run.Testlib.LogLines (line, noted, started)
import Run.Testlib.SpanLines (agentBegan)
import Shared.Stored.Id (EventRef (..), SpanId (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Testlib.Spelled (runId, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.LineText" $ do
    it
        "prints a note's text whole, ended by a newline, which it adds only where there is none"
        . hedgehog
        $ do
            text <- forAll (Gen.text (Range.linear 0 40) (Gen.element ("ab \n" :: String)))
            printed <- case lineText (line 2 (noted text)) of
                InWords words' -> pure words'
                other -> annotateShow other >> failure
            annotateShow printed
            assert (text `Text.isPrefixOf` printed)
            assert ("\n" `Text.isSuffixOf` printed)
            assert (Text.length printed - Text.length text <= 1)
            lineText (line 2 (noted printed)) === InWords printed

    it "prints an instruction's text word for word" $
        lineText (line 2 (told RuleInstruction "Ask  me\nfirst."))
            `shouldBe` InWords "Ask  me\nfirst.\n"

    it "names the question and the reply an instruction is about, after its text" $
        lineText (line 2 relayed)
            `shouldBe` InWords "Yes.\n(the reply to r7f2:3: \"Merge\")\n"

    it "prints a line that holds no such text as its row" $
        lineText (line 1 started) `shouldBe` AsRow

    it
        "says of an agent its brief, then its last hand-back, that it left none, or that it has not ended"
        $ map
            agent
            [ []
            , [NoHandback Nothing]
            , [NoHandback (Just "stopped here"), WithHandback (Told ReadyWord) "READY it\n"]
            ]
            `shouldBe` map
                ("brief:\nMap the tests.\n\n" <>)
                [ "hand-back: none yet, the agent has not ended\n"
                , "hand-back: none, the agent ended with no text\n"
                , "hand-back:\nREADY it\n"
                ]

    it "names the line that voided an agent's hand-back, unless another one stands" $
        [ agentOf (shown, [end 3 "wrong", line 4 (OfEngine (Voided 3 "not its own"))])
        | shown <- [[], [end 5 "READY it"]]
        ]
            `shouldBe` map
                ("brief:\nMap the tests.\n\n" <>)
                [ "hand-back: void, r7f2:4 voided it\n"
                , "hand-back:\nREADY it\n"
                ]

    it "names the line that voided a line, and marks no other" $
        [ voidMark
            (EventRef (runId "r7f2") n)
            [line 2 (noted "a"), line 3 (OfEngine (Voided 2 "wrong"))]
        | n <- [2, 3, 4]
        ]
            `shouldBe` [Just "line r7f2:2 is void: r7f2:3 voided it", Nothing, Nothing]

-- | The user's words chief relayed on a question.
relayed :: Event
relayed =
    OfNote
        (Instructed (Instruction PermissionInstruction (verbatim "Yes.") about) Nothing)
  where
    about = Just (About (QId (runId "r7f2") 3) (Chose "Merge"))

-- | What the span at line 2 shows, ended in these ways in turn.
agent :: [SpanEnding] -> Text
agent endings = agentOf (zipWith ended [3 ..] endings, [])

-- | What the span at line 2 shows, of the later lines a replay keeps and those it drops.
agentOf :: ([Envelope], [Envelope]) -> Text
agentOf (kept, dropped) = case lineText start of
    AnAgent spanId began -> agentText spanId began (Just (start : kept, dropped))
    other -> error ("no agent's line: " <> show other)
  where
    start = line 2 (agentBegan Fresh (AgentRole "researcher") "Map the tests.")

-- | The end of the span at line 2, logged at this seq with this hand-back.
end :: Natural -> Text -> Envelope
end n = ended n . WithHandback (Told ReadyWord)

ended :: Natural -> SpanEnding -> Envelope
ended n ending = line n (OfEngine (SpanEnded (SpanId 2) ending unreported Nothing))
