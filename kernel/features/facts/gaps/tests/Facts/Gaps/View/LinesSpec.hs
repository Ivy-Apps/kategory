-- | The words no golden shows: the goldens of @state show@ and @ResumeSpec@ pin the others.
module Facts.Gaps.View.LinesSpec (spec) where

import Facts.Gaps.Data.Derived.State (GapStatus (..), Tracked (..))
import Facts.Gaps.Data.Stored.Gap (Evidence (..), Gap (..))
import Facts.Gaps.Testlib.GapGen (bareGap)
import Facts.Gaps.View.Lines (gapShown)
import Shared.Stored.Id (EventRef (..))
import Shared.Testlib.Spelled (runId, uri)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Gaps.View.Lines" $ do
    it "shows a gap's evidence in the order given" $
        gapShown 4 (Tracked seen Open)
            `shouldBe` "4 harness other slowdown \"no brief\" (area plan, by engineer, evidence r7f2:3 https://ci.test/1): open"

    it "says where the fix of a gap not closed stands" $
        map
            (gapShown 4 . Tracked (bareGap "no brief"))
            [FixProposed (uri "https://ci.test/pr/2"), Linked (EventRef (runId "a1b2") 9)]
            `shouldBe` [ "4 harness other slowdown \"no brief\" (area plan, by engineer): fix proposed https://ci.test/pr/2"
                       , "4 harness other slowdown \"no brief\" (area plan, by engineer): same as a1b2:9"
                       ]
  where
    seen =
        (bareGap "no brief")
            { evidence =
                [OfEvent (EventRef (runId "r7f2") 3), OfUrl (uri "https://ci.test/1")]
            }
