module Shared.ShowSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Show (
    clippedLine,
    cut,
    onOneLine,
    prefixWithin,
    spanText,
    utf8Bytes,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "Shared.Show" $ do
        it "puts a text on one line: each run of blanks and line breaks is one space" $
            onOneLine " a\nb\r\nc \t d\x85\&e\x2028\&f\x2029\&g " `shouldBe` "a b c d e f g"

        it "cuts a text past the width, marked, and keeps one that fits whole" $
            map (cut 3) ["", "abc", "abcd"] `shouldBe` ["", "abc", "abc..."]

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

        it
            "takes the longest start of a text within a limit of bytes, cut on a character"
            . hedgehog
            $ do
                limit <- forAll (Gen.int (Range.linearFrom 0 (-2) 40))
                raw <-
                    forAll
                        (Gen.text (Range.linear 0 30) (Gen.element ['a', '\xE9', '\x20AC', '\x1F600']))
                let start = prefixWithin limit raw
                    longer = Text.take (Text.length start + 1) raw
                cover 20 "a cut text" (start /= raw)
                cover 20 "a whole text" (start == raw)
                assert (start `Text.isPrefixOf` raw)
                assert (Text.null start || fromIntegral (utf8Bytes start) <= limit)
                assert (start == raw || fromIntegral (utf8Bytes longer) > limit)
