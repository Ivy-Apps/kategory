module Data.Report.GapsSpec (spec) where

import Data.Aeson (object, (.=))
import Data.ByteString qualified as BS
import Data.Projection.Gaps (StatusCells (..), statusCells)
import Data.Report.Gaps (
    Format (..),
    ReportedGap (..),
    StoredGap (..),
    ofRepo,
    printed,
    reported,
 )
import Data.Report.Gaps qualified as Stored (StoredGap (..))
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import State.Golden (golden)
import State.Run.EventGen (oneLine, runId, uri)
import State.Run.Gap (
    Closure (..),
    GapKind (..),
    GapSource (..),
    Severity (..),
    gapKindText,
    gapSourceText,
    severityText,
 )
import State.Run.GapCluster (ClusterStatus (..), rootStatus)
import State.Run.Id (EventRef (..))
import State.Show (jsonText, tshow)
import State.Step.Artifact (Repo (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "Data.Report.Gaps.reported" $ do
        it "gives a gap linked to a root the store lacks its own root, open" $
            roots [stored "a1" 3 True (Linked' "gone" 9)]
                `shouldBe` Right [(ref "a1" 3, ref "a1" 3, RootOpen)]

        it "resolves a kept gap's root among the gaps the filter leaves out" $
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

    describe "Data.Report.Gaps.ofRepo" $ do
        it "keeps the gaps of the repo's runs, its owner and name in any case" $
            map
                (.ref)
                (ofRepo (Repo "ivy-apps" "KATEGORY") [inRepo 1 kategory, inRepo 2 other])
                `shouldBe` [ref "a1" 1]

        it "keeps no gap of a run with no repo" $
            ofRepo kategory [reportedGap 1 RootOpen Nothing] `shouldBe` []

    describe "Data.Report.Gaps.printed"
        $ it
            "prints the JSON gaps-report.v1.schema.json states: each status its cluster's, a root its own root"
        $ do
            expected <- BS.readFile "test/golden/report/gaps-report.json"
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
    kategory = Repo "Ivy-Apps" "kategory"
    other = Repo "o" "n"
    inRepo n repo = reportedGap n RootOpen (Just repo)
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
