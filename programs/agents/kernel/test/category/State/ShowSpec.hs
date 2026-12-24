module State.ShowSpec (spec) where

import State.Show (onOneLine)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec =
    describe "State.Show" $
        it "puts a text on one line: each run of blanks and line breaks is one space" $
            onOneLine " a\nb\r\nc \t d\x85\&e\x2028\&f\x2029\&g " `shouldBe` "a b c d e f g"
