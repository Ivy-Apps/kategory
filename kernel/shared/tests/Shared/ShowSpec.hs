module Shared.ShowSpec (spec) where

import Shared.Show (onOneLine, spanText)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
    describe "Shared.Show" $ do
        it "puts a text on one line: each run of blanks and line breaks is one space" $
            onOneLine " a\nb\r\nc \t d\x85\&e\x2028\&f\x2029\&g " `shouldBe` "a b c d e f g"

        it "names a span in whole hours, else in minutes" $
            map spanText [60, 30 * 60, 60 * 60, 90 * 60, 24 * 60 * 60]
                `shouldBe` ["1 min", "30 min", "1 h", "90 min", "24 h"]
