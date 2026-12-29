module Facts.Gaps.View.ReportSpec (spec) where

import Data.Aeson (object, (.=))
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Facts.Gaps.Data.Derived.Cluster (ClusterStatus (..))
import Facts.Gaps.Data.Derived.Report (Format (..), ReportedGap (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    GapKind (..),
    GapSource (..),
    Severity (..),
    gapKindText,
    gapSourceText,
    severityText,
 )
import Facts.Gaps.Logic.Cluster (rootStatus)
import Facts.Gaps.View.Report (StoredGap (..), printed, reported)
import Facts.Gaps.View.Report qualified as Stored (StoredGap (..))
import Facts.Gaps.View.Table (StatusCells (..), statusCells)
import Shared.Show (jsonText)
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Golden (golden)
import Shared.Testlib.Spelled (oneLine, runId, uri)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "Facts.Gaps.View.Report.reported" $ do
        it "reads each row's status cells, its root's run and seq among them" $
            roots
                [ stored "rt1" 3 False (Fixed' pr)
                , stored "a1" 4 True (Linked' "rt1" 3)
                , stored "a1" 3 True Open'
                ]
                `shouldBe` Right
                    [ (ref "a1" 3, ref "a1" 3, RootOpen)
                    , (ref "a1" 4, ref "rt1" 3, RootClosed (Fixed (uri pr)))
                    ]

        it "refuses a row whose cells the projection never writes" $
            roots [stored "a1" 3 True Broken] `shouldBe` Left neverWritten

        it "refuses a kind the projection never writes" $
            roots [(stored "a1" 3 True Open') {Stored.kind = "nope"}]
                `shouldBe` Left neverWritten

        it "reads each gap's run's repo" $
            map (.repo) <$> reported [storedIn (Just "o/n") "a1" 3 True Open']
                `shouldBe` Right [Just (Repo "o" "n")]

        it "refuses a repo the run_states table never writes" $
            reported [storedIn (Just "not a repo") "a1" 3 True Open']
                `shouldBe` Left neverWritten

    describe "Facts.Gaps.View.Report.printed"
        $ it
            "prints the JSON gaps-report.v1.schema.json states: each status its cluster's, a root its own root"
        $ do
            expected <- BS.readFile "golden/report/gaps-report.json"
            encodeUtf8 (printed Json goldenRows) `shouldBe` expected

    describe "the schema's enums"
        $ it
            "are the kernel's wire names of each gap source, kind, severity and cluster status"
        $ golden
            "report/gap-enums.json"
            ( jsonText
                ( object
                    [ "source" .= map gapSourceText [minBound .. maxBound]
                    , "kind" .= map gapKindText [minBound .. maxBound]
                    , "severity" .= map severityText [minBound .. maxBound]
                    , "status" .= map statusName clusterStatuses
                    ]
                )
                <> "\n"
            )
  where
    pr = "https://github.com/o/n/pull/1"
    neverWritten = "a gaps row the projection never writes: a1"
    roots = fmap (map (\gap -> (gap.ref, gap.root, gap.status))) . reported
    statusName status = (statusCells (rootStatus status)).status
    -- One of each case: a cluster status has no Bounded, as its cases carry data.
    clusterStatuses =
        [ RootOpen
        , RootFixProposed (uri pr)
        , RootClosed (Fixed (uri pr))
        , RootClosed (WontFix (oneLine "not worth it"))
        ]

{- | One gap of each cluster status, a linked one among them, and one of a
run with no repo: the golden JSON test_gaps_report_schema.py validates.
-}
goldenRows :: [ReportedGap]
goldenRows =
    [ reportedGap 1 RootOpen (Just (Repo "Ivy-Apps" "kategory"))
    , gapOf
        2
        (RootFixProposed (uri (pull 7)))
        Nothing
        (Code, Tool, Blocker)
        (ref "a1" 2)
        "slow"
    , gapOf
        3
        (RootClosed (Fixed (uri (pull 8))))
        Nothing
        (Harness, Other, Slowdown)
        (EventRef (runId "rt1") 12)
        "a \"quoted\" word, and a tab\tin it"
    , gapOf
        4
        (RootClosed (WontFix (oneLine "not worth it")))
        Nothing
        (Setup, Other, Papercut)
        (ref "a1" 4)
        "slow"
    ]
  where
    pull :: Integer -> Text
    pull n = "https://github.com/Ivy-Apps/kategory/pull/" <> tshow n

reportedGap :: Integer -> ClusterStatus -> Maybe Repo -> ReportedGap
reportedGap n status repo = gapOf n status repo (Harness, Other, Slowdown) (ref "a1" n) "slow"

-- | A gap of run @a1@ at this seq: its status, repo, source, kind and severity, root and text.
gapOf ::
    Integer ->
    ClusterStatus ->
    Maybe Repo ->
    (GapSource, GapKind, Severity) ->
    EventRef ->
    Text ->
    ReportedGap
gapOf n status repo (source, kind, severity) root text =
    ReportedGap
        { ref = ref "a1" n
        , root
        , status
        , repo
        , source
        , kind
        , severity
        , area = "plan"
        , reporterRole = "engineer"
        , text
        }

-- | The status cells a stored row holds, by case; 'Broken' a fixed one with no fix.
data Cells = Open' | Fixed' Text | Linked' Text Integer | Broken

ref :: Text -> Integer -> EventRef
ref run n = EventRef (runId run) (fromInteger n)

stored :: Text -> Integer -> Bool -> Cells -> StoredGap
stored = storedIn Nothing

-- | A stored gap of a run in this repo, as @run_states@ spells it.
storedIn :: Maybe Text -> Text -> Integer -> Bool -> Cells -> StoredGap
storedIn repo run n kept cells =
    StoredGap
        { runId = run
        , id = fromInteger n
        , kept
        , repo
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
