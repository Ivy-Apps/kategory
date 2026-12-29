-- | A gap's hand-back line: what it reads as, and the gap it logs.
module Facts.Gaps.Logic.LineSpec (spec) where

import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Facts.Gaps.Data.Derived.Draft (GapLine (..))
import Facts.Gaps.Data.Stored.Gap
import Facts.Gaps.Logic.Line (gapLineText, lineGap, parseGapLine)
import Facts.Gaps.Testlib.GapGen (gapText, genGapLine)
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.Spelled (oneLine)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a hand-back's Gap: line" $ do
    it "reads a source, a kind, a severity and the text" $
        parseGapLine "Gap: code kernel blocker the fold drops a line"
            `shouldBe` Just (WellFormed Code Kernel Blocker (gapText "the fold drops a line"))

    it "keeps a line with no source whole, as no source is assumed" $
        parseGapLine "Gap: kernel blocker the fold drops a line"
            `shouldBe` Just (Malformed (gapText "kernel blocker the fold drops a line"))

    it "keeps a line whose words after a source are no kind and severity whole" $
        parseGapLine "Gap: code is broken"
            `shouldBe` Just (Malformed (gapText "code is broken"))

    it "keeps a line with a source, kind and severity but no text whole" $
        parseGapLine "Gap: setup ci blocker"
            `shouldBe` Just (Malformed (gapText "setup ci blocker"))

    it "reads back every line it writes" . hedgehog $ do
        gapLine <- forAll genGapLine
        cover 30 "well-formed" (isWellFormed gapLine)
        cover 10 "malformed" (not (isWellFormed gapLine))
        parseGapLine ("Gap: " <> gapLineText gapLine) === Just gapLine

    it "keeps any line in the old form, no source, whole" . hedgehog $ do
        kind <- forAll Gen.enumBounded
        severity <- forAll Gen.enumBounded
        text <-
            forAll
                ( gapText . Text.unwords
                    <$> Gen.list (Range.linear 1 4) (Gen.element ["slow", "grep", "code", "x"])
                )
        let value = Text.unwords [gapKindText kind, severityText severity, gapTextText text]
        parseGapLine ("Gap: " <> value) === Just (Malformed (gapText value))

    it "keeps a line whose words are no kind and severity whole" $
        parseGapLine "Gap: core blocker a slip"
            `shouldBe` Just (Malformed (gapText "core blocker a slip"))

    it "keeps a line with a kind and severity but no text whole" $
        parseGapLine "Gap:kernel blocker"
            `shouldBe` Just (Malformed (gapText "kernel blocker"))

    it "reads a blank line as no gap" $
        parseGapLine "Gap:  " `shouldBe` Nothing

    it "reads a Gap: line indented, or as a - or * list item" $
        map
            parseGapLine
            [ "  Gap: harness tool papercut slow grep"
            , "- Gap: harness tool papercut slow grep"
            , "  *  Gap: harness tool papercut slow grep"
            ]
            `shouldBe` replicate 3 (Just (WellFormed Harness Tool Papercut (gapText "slow grep")))

    it "reads no gap from a line that only mentions Gap: or has another marker" $
        map
            parseGapLine
            [ "see Gap: harness tool papercut slow grep"
            , "+ Gap: harness tool papercut slow grep"
            , "-Gap: x"
            ]
            `shouldBe` [Nothing, Nothing, Nothing]

    it "logs no gap for a malformed line" $
        lineGap
            (GapArea (oneLine "fix"))
            fixer
            (Malformed (gapText "core blocker a slip"))
            `shouldBe` Nothing

    it
        "logs a well-formed line with its source, kind and severity, met where the hand-back closes"
        $ lineGap
            (GapArea (oneLine "fix"))
            fixer
            (WellFormed Setup Tool Papercut (gapText "slow grep"))
            `shouldBe` Just
                (Gap Setup Tool Papercut (GapArea (oneLine "fix")) (gapText "slow grep") fixer [])
  where
    fixer = AgentRole "fixer"
    isWellFormed = \case
        WellFormed {} -> True
        Malformed _ -> False
