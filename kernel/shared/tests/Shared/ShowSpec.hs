module Shared.ShowSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Show (clippedLine, onOneLine, spanText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "Shared.Show" $ do
        it "puts a text on one line: each run of blanks and line breaks is one space" $
            onOneLine " a\nb\r\nc \t d\x85\&e\x2028\&f\x2029\&g " `shouldBe` "a b c d e f g"

        it "names a span in whole hours, else in minutes" $
            map spanText [60, 30 * 60, 60 * 60, 90 * 60, 24 * 60 * 60]
                `shouldBe` ["1 min", "30 min", "1 h", "90 min", "24 h"]

        describe "clippedLine" $ do
            it "shows the first line that is not blank, stripped, with ... where it cut" $
                map
                    (clippedLine 5)
                    ["\n  \n  hello \nworld", "hello world", "\233t\233 warm", " \n"]
                    `shouldBe` ["hello", "hello...", "\233t\233 w...", ""]
            it "shows a line that fits whole, whatever blank lines come before it"
                . hedgehog
                $ do
                    shown <- forAll (Gen.text (Range.linear 1 20) Gen.alphaNum)
                    blanks <- forAll (Gen.text (Range.linear 0 5) (Gen.element [' ', '\n', '\t']))
                    rest <- forAll (Gen.text (Range.linear 0 20) Gen.unicode)
                    clippedLine 20 (blanks <> shown <> "\n" <> rest) === shown
            it "never shows more than the width and its ..." . hedgehog $ do
                width <- forAll (Gen.int (Range.linear 0 30))
                raw <- forAll (Gen.text (Range.linear 0 80) Gen.unicode)
                assert (Text.length (clippedLine width raw) <= width + 3)
