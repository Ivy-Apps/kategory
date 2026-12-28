module App.LineTextSpec (spec) where

import App.LineText
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Event
import Run.Testlib.LogLines (line, noted, started, told)
import Run.Testlib.SpanLines (agentBegan)
import Shared.Stored.Id (EventRef (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.LineText" $ do
    it "prints a note's text, with one newline more only when it ends in none"
        . hedgehog
        $ do
            text <- forAll (Gen.text (Range.linear 0 40) (Gen.element ("ab \n" :: String)))
            lineText (line 2 (noted text))
                === InWords (if Text.takeEnd 1 text == "\n" then text else text <> "\n")

    it "prints an instruction's text word for word" $
        lineText (line 2 (told RuleInstruction "Ask  me\nfirst."))
            `shouldBe` InWords "Ask  me\nfirst.\n"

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

    it "names the line that voided a line, and marks no other" $
        [ voidMark
            (EventRef (runId "r1") n)
            [line 2 (noted "a"), line 3 (Voided 2 "wrong")]
        | n <- [2, 3, 4]
        ]
            `shouldBe` [Just "line r1:2 is void: r1:3 voided it", Nothing, Nothing]

-- | What the span at line 2 shows, ended in these ways in turn.
agent :: [SpanEnding] -> Text
agent endings = case lineText start of
    AnAgent spanId began -> agentText spanId began (start : ends)
    other -> error ("no agent's line: " <> show other)
  where
    start = line 2 (agentBegan Fresh (AgentRole "researcher") "Map the tests.")
    ends =
        [ line n (SpanEnded (SpanId 2) ending unreported Nothing)
        | (n, ending) <- zip [3 ..] endings
        ]
