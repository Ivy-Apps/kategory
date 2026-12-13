module Data.Report.GapsSpec (spec) where

import Data.Either (isLeft)
import Data.Report.Gaps (ReportedGap (..), StoredGap (..), reported)
import Data.Text (Text)
import State.Run.EventGen (runId, uri)
import State.Run.Gap (Closure (..))
import State.Run.GapCluster (ClusterStatus (..))
import State.Run.Id (EventRef (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Data.Report.Gaps.reported" $ do
    it "gives a gap linked to a root the store lacks its own root, open" $
        roots [stored "a1" 3 True (Linked' "gone" 9)]
            `shouldBe` Right [(ref "a1" 3, ref "a1" 3, RootOpen)]

    it "resolves a kept gap's root among the gaps the filter leaves out" $
        roots
            [ stored "r0ot" 3 False (Fixed' pr)
            , stored "a1" 4 True (Linked' "r0ot" 3)
            , stored "a1" 3 True Open'
            ]
            `shouldBe` Right
                [ (ref "a1" 3, ref "a1" 3, RootOpen)
                , (ref "a1" 4, ref "r0ot" 3, RootClosed (Fixed (uri pr)))
                ]

    it "refuses a row whose cells the projection never writes" $
        roots [stored "a1" 3 True Broken] `shouldSatisfy` isLeft
  where
    pr = "https://github.com/o/n/pull/1"
    roots = fmap (map (\gap -> (gap.ref, gap.root, gap.status))) . reported

-- | The status cells a stored row holds, by case; 'Broken' a fixed one with no fix.
data Cells = Open' | Fixed' Text | Linked' Text Integer | Broken

ref :: Text -> Integer -> EventRef
ref run n = EventRef (runId run) (fromInteger n)

stored :: Text -> Integer -> Bool -> Cells -> StoredGap
stored run n kept cells =
    StoredGap
        { runId = run
        , id = fromInteger n
        , kept
        , source = "harness"
        , kind = "other"
        , severity = "slowdown"
        , area = "plan"
        , status
        , fixPrUrl
        , wontFixReason = Nothing
        , rootRunId = fst <$> root
        , rootSeq = fromInteger . snd <$> root
        , reporterRole = "engineer"
        , text = "slow"
        }
  where
    (status, fixPrUrl, root) = case cells of
        Open' -> ("open", Nothing, Nothing)
        Fixed' url -> ("fixed", Just url, Nothing)
        Linked' rootRun rootSeq -> ("linked", Nothing, Just (rootRun, rootSeq))
        Broken -> ("fixed", Nothing, Nothing)
