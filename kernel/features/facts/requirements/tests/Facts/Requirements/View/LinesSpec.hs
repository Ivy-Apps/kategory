-- | The file @state requirements@ prints.
module Facts.Requirements.View.LinesSpec (spec) where

import Facts.Requirements.Data.Derived.State (empty)
import Facts.Requirements.Testlib.Edits (add, change, drop', edited)
import Facts.Requirements.View.Lines (markdown)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "requirements" $ do
    describe "the file the review-lead reads" $ do
        it "is a line per live requirement, by id, with its version" $
            markdown
                (edited [add "a", add "b", add "c", change 1 "a2", drop' 2])
                `shouldBe` "- R1 (v2): a2\n- R3 (v1): c\n"

        it "says no requirements when none is live" $
            map
                markdown
                [empty, edited [add "a", drop' 1]]
                `shouldBe` ["no requirements\n", "no requirements\n"]
