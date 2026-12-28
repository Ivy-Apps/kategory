module Facts.Gaps.Logic.ReportSpec (spec) where

import Data.Text (Text)
import Facts.Gaps.Data.Derived.Cluster (ClusterStatus (..))
import Facts.Gaps.Data.Derived.Report (LoggedGap (..), ReportedGap (..))
import Facts.Gaps.Data.Derived.State (GapStatus (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    GapKind (..),
    GapSource (..),
    Severity (..),
 )
import Facts.Gaps.Logic.Report (ofRepo, reported)
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Testlib.Spelled (runId, uri)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "Facts.Gaps.Logic.Report.reported" $ do
        it "gives a gap linked to a root no gap logged its own root, open" $
            roots [logged "a1" 3 True (Linked (ref "gone" 9))]
                `shouldBe` Right [(ref "a1" 3, ref "a1" 3, RootOpen)]

        it
            "resolves a kept gap's root among the gaps the filter leaves out, in run then seq order"
            $ roots
                [ logged "rt1" 3 False (Closed (Fixed (uri pr)))
                , logged "a1" 4 True (Linked (ref "rt1" 3))
                , logged "a1" 3 True Open
                ]
                `shouldBe` Right
                    [ (ref "a1" 3, ref "a1" 3, RootOpen)
                    , (ref "a1" 4, ref "rt1" 3, RootClosed (Fixed (uri pr)))
                    ]

    describe "Facts.Gaps.Logic.Report.ofRepo" $ do
        it "keeps the gaps of the repo's runs, its owner and name in any case" $
            map
                (.ref)
                ( ofRepo
                    (Repo "ivy-apps" "KATEGORY")
                    [reportedIn 1 (Just kategory), reportedIn 2 (Just (Repo "o" "n"))]
                )
                `shouldBe` [ref "a1" 1]

        it "keeps no gap of a run with no repo" $
            ofRepo kategory [reportedIn 1 Nothing] `shouldBe` []
  where
    pr = "https://github.com/o/n/pull/1"
    kategory = Repo "Ivy-Apps" "kategory"
    roots = fmap (map (\gap -> (gap.ref, gap.root, gap.status))) . reported

ref :: Text -> Integer -> EventRef
ref run n = EventRef (runId run) (fromInteger n)

-- | An open root of run @a1@ at this seq, of a run in this repo.
reportedIn :: Integer -> Maybe Repo -> ReportedGap
reportedIn n repo =
    ReportedGap
        { ref = ref "a1" n
        , root = ref "a1" n
        , status = RootOpen
        , repo
        , source = Harness
        , kind = Other
        , severity = Slowdown
        , area = "plan"
        , reporterRole = "engineer"
        , text = "slow"
        }

-- | A gap of this run at this seq, kept or not, with this status and no repo.
logged :: Text -> Integer -> Bool -> GapStatus -> LoggedGap
logged run n kept status =
    LoggedGap
        { ref = ref run n
        , status
        , kept
        , repo = Nothing
        , source = Harness
        , kind = Other
        , severity = Slowdown
        , area = "plan"
        , reporterRole = "engineer"
        , text = "slow"
        }
