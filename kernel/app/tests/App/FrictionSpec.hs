-- | The friction report's text, from the rows the store reads for it.
module App.FrictionSpec (spec) where

import App.Friction (
    HookOnly (..),
    Signal (..),
    SignalGroup (..),
    friction,
    windowStart,
 )
import Data.Char (isControl)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Facts.Gaps.Api (
    Closure (Fixed),
    ClusterStatus (..),
    Gap (..),
    ReportedGap (..),
 )
import Facts.Gaps.Testlib.GapGen (bareGap)
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Testlib.Store.Fixtures (rowsUnder)
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (runId, uri)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "state report friction, from the store's rows" $ do
    it "ranks the signals by runs hit, then the open gap clusters" $
        friction
            since
            (Just (HookOnly 601 "2026-12-25T13:23:40.000Z"))
            [ group "refused" (Just "no_edge") 6 19 (Just "no edge\nfrom plan")
            , group "stop" (Just "closed") 4 4 (Just "it is done")
            , group "stuck" Nothing 6 19 (Just "which one?")
            , group "handback_refused" (Just "why") 9 16 (Just "the run is at no step")
            , group "spawn_refused" (Just "draining") 6 20 (Just "draining")
            , group "stop" (Just "blocked") 2 2 (Just "no options")
            ]
            [ gapOf (ref "r2" 3) (ref "r1" 3) RootOpen "again"
            , gapOf (ref "r3" 4) (ref "r3" 4) RootOpen "slow \x202E build"
            , gapOf (ref "r4" 5) (ref "r1" 3) RootOpen "and again"
            , gapOf
                (ref "r5" 6)
                (ref "r5" 6)
                (RootClosed (Fixed (uri "https://x.test/1")))
                "done"
            ]
            `shouldBe` Text.unlines
                [ "601 requests with no listener row, newest at 2026-12-25T13:23:40.000Z"
                , ""
                , "Top 20 since 2026-12-25T00:00:00.000Z, by runs hit. A refusal may be correct."
                , "runs\ttimes\tlast_seen\tsignal\tcode\tdetail"
                , "9\t16\t" <> seen <> "\thandback_refused\twhy\tthe run is at no step"
                , "6\t20\t" <> seen <> "\tspawn_refused\tdraining\t\\N"
                , "6\t19\t" <> seen <> "\trefused\tno_edge\tno edge from plan"
                , "6\t19\t" <> seen <> "\tstuck\t\\N\twhich one?"
                , ""
                , "Not ranked, as they block nobody: stop 6"
                , ""
                , "Top 20 open gap clusters since 2026-12-25T00:00:00.000Z, by runs hit"
                , "runs\tgaps\troot\tseverity\ttext"
                , "2\t2\tr1:3\tslowdown\tagain"
                , "1\t1\tr3:4\tslowdown\tslow build"
                , ""
                , "The cases of the first line: state sql \"SELECT run_id, seq, time, detail FROM v_signals WHERE signal = 'handback_refused' AND code IS 'why' AND time >= '2026-12-25T00:00:00.000Z' ORDER BY time DESC, run_id, seq DESC\""
                ]

    it "prints no unranked line and no query when there is nothing to name" $
        friction since Nothing [] []
            `shouldBe` Text.unlines
                [ "0 requests with no listener row"
                , ""
                , "Top 20 since 2026-12-25T00:00:00.000Z, by runs hit. A refusal may be correct."
                , "runs\ttimes\tlast_seen\tsignal\tcode\tdetail"
                , ""
                , "Top 20 open gap clusters since 2026-12-25T00:00:00.000Z, by runs hit"
                , "runs\tgaps\troot\tseverity\ttext"
                ]

    it "shows a cluster by its root's own text when the window keeps the root" $
        clusterRows
            ( friction
                since
                Nothing
                []
                [ gapOf (ref "r1" 3) (ref "r2" 3) RootOpen "the copy"
                , gapOf (ref "r2" 3) (ref "r2" 3) RootOpen "the root"
                ]
            )
            `shouldBe` [["2", "2", "r2:3", "slowdown", "the root"]]

    it "starts the window 3 days before now, or at the time given" $
        (windowStart now Nothing, windowStart now (Just now)) `shouldBe` (since, now)

    describe "for any rows" $ do
        it "prints the same text whatever order they come in" . hedgehog $ do
            groups <- forAll genGroups
            gaps <- forAll (genGaps 100)
            groups' <- forAll (Gen.shuffle groups)
            gaps' <- forAll (Gen.shuffle gaps)
            friction since Nothing groups' gaps' === friction since Nothing groups gaps

        it "ranks every signal but stop, voided and overridden, up to 20" . hedgehog $ do
            groups <- forAll genGroups
            let rankable = length (filter ((`notElem` unranked) . (.signal.text)) groups)
            cover 5 "more than 20" (rankable > 20)
            length (ranking (friction since Nothing groups [])) === min 20 rankable

        it "shows at most 20 clusters, and counts the rest" . hedgehog $ do
            gaps <- forAll (genGaps 100)
            let clusters = Set.size (Set.fromList [gap.root | gap <- gaps, gap.status == RootOpen])
                rows = clusterRows (friction since Nothing [] gaps)
                more = [[tshow (clusters - 20) <> " more"] | clusters > 20]
            cover 5 "more than 20" (clusters > 20)
            length rows === min 20 clusters + length more
            drop 20 rows === more

        it "holds each open gap in exactly one cluster" . hedgehog $ do
            -- At most 20 gaps, so every cluster is shown.
            gaps <- forAll (genGaps 20)
            sum
                [ read (Text.unpack (row !! 1))
                | row <- clusterRows (friction since Nothing [] gaps)
                ]
                === length (filter ((== RootOpen) . (.status)) gaps)

        it "prints no control character, and no detail or gap text over 120 characters"
            . hedgehog
            $ do
                text <- forAll (friction since Nothing <$> genGroups <*> genGaps 100)
                assert (not (Text.any (\c -> isControl c && c `notElem` ['\t', '\n']) text))
                let details = last <$> ranking text <> clusterRows text
                annotateShow details
                -- COPY text doubles a backslash.
                assert (all ((<= 120) . Text.length . Text.replace "\\\\" "\\") details)

        it "prints no detail of a signal it does not list, nor selects it" . hedgehog $ do
            signal <-
                forAll
                    (Gen.element ["spawn_refused", "tool_denied", "permission_denied", "a_new_one"])
            code <- forAll (Gen.maybe (Gen.element codes))
            let text = friction since Nothing [group signal code 1 1 (Just "SECRET")] []
            assert (not ("SECRET" `Text.isInfixOf` text))
            assert ("SELECT run_id, seq, time FROM v_signals" `Text.isInfixOf` text)
  where
    ranking = rowsUnder "runs\ttimes"
    clusterRows = rowsUnder "runs\tgaps"
    now = UTCTime (fromGregorian 2026 12 28) 0
    codes = ["why", "it's"]
    unranked = ["stop", "voided", "overridden"]

-- | Groups as the store gives them: one per signal and code.
genGroups :: Gen [SignalGroup]
genGroups =
    map groupOf . Map.toList
        <$> Gen.map (Range.linear 0 60) ((,) <$> genKey <*> genCounts)
  where
    genKey =
        (,)
            <$> Gen.element signals
            <*> Gen.maybe (Gen.element ["a", "b", "c", "d", "e", "f", "g", "it's"])
    genCounts =
        (,,)
            <$> Gen.integral (Range.linear 1 3)
            <*> Gen.integral (Range.linear 1 3)
            <*> Gen.maybe (Gen.choice [genText, Gen.text (Range.linear 100 200) Gen.unicode])
    groupOf ((signal, code), (runs, times, detail)) = group signal code runs times detail
    signals =
        [ "refused"
        , "handback_refused"
        , "spawn_refused"
        , "agent_error"
        , "extend"
        , "stuck"
        , "stop"
        , "voided"
        , "overridden"
        , "a_new_one"
        ]

-- | At most this many gaps, each once, whose cluster has one status, and whose root may be left out.
genGaps :: Int -> Gen [ReportedGap]
genGaps atMost = do
    refs <- Set.toList <$> Gen.set (Range.linear 0 atMost) genRef
    statuses <-
        Gen.map
            (Range.linear 1 100)
            ((,) <$> genRef <*> Gen.frequency [(3, pure RootOpen), (1, pure closed)])
    traverse (reportedIn (Map.toList statuses)) refs
  where
    genRef =
        ref
            <$> Gen.element ["r1", "r2", "r3", "r4"]
            <*> Gen.integral (Range.linear 1 40)
    closed = RootClosed (Fixed (uri "https://x.test/1"))
    reportedIn statuses at = do
        (root, status) <- Gen.element statuses
        gapOf at root status
            <$> Gen.choice [genText, Gen.text (Range.linear 100 200) Gen.unicode]

group ::
    Text -> Maybe Text -> Int -> Int -> Maybe Text -> SignalGroup
group signal code runs times detail =
    SignalGroup
        { signal = Signal signal
        , code
        , runs = fromIntegral runs
        , times = fromIntegral times
        , lastSeen = seen
        , detail
        }

seen :: Text
seen = "2026-12-26T10:00:00.000Z"

since :: UTCTime
since = UTCTime (fromGregorian 2026 12 25) 0

ref :: Text -> Int -> EventRef
ref run at = EventRef (runId run) (fromIntegral at)

-- | An open or closed cluster's gap, at the severity of 'bareGap'.
gapOf :: EventRef -> EventRef -> ClusterStatus -> Text -> ReportedGap
gapOf at root status text =
    ReportedGap
        { ref = at
        , root
        , status
        , repo = Nothing
        , source = bare.source
        , kind = bare.kind
        , severity = bare.severity
        , area = "plan"
        , reporterRole = "engineer"
        , text
        }
  where
    bare = bareGap "slow"
