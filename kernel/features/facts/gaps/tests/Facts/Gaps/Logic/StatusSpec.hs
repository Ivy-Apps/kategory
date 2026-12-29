-- | Which statuses count as open.
module Facts.Gaps.Logic.StatusSpec (spec) where

import Facts.Gaps.Data.Derived.State (GapStatus (..))
import Facts.Gaps.Logic.Status (isOpen)
import Facts.Gaps.Testlib.GapsGen (root1)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the gap table" $ do
    it "holds a linked gap not open: its root counts for it" $
        isOpen (Linked root1) `shouldBe` False
