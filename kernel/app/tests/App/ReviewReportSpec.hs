-- | How a report states each finding: its baseline state, severity and where it shows.
module App.ReviewReportSpec (spec) where

import App.ReviewReport (
    BaselineState (..),
    DroppedWeighed (..),
    Format (..),
    KeptWeighed (..),
    Latest (..),
    Level (..),
    Outcome (..),
    Reported (..),
    ReviewReport (..),
    Shown (..),
    level,
    printed,
    progressOf,
    reported,
    runFacts,
    verificationName,
 )
import App.ReviewReport qualified as Report
import App.Testlib.ReviewReport.Fixtures (reviewFacts)
import Data.Aeson ((.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    Model (..),
    Response (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    Usage (..),
    noTokens,
 )
import Engine.Testlib.SpanGen (genUsage)
import Facts.Review.Api (
    Capped (..),
    Category (..),
    Confidence (..),
    Coverage (..),
    Decision (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Dropped (..),
    Evidence (..),
    Exposure (..),
    Finding (..),
    FixVerdict (..),
    GroupStanding (..),
    Hunk (..),
    Lane (..),
    Location (..),
    Marker (..),
    PartInline (..),
    Placement (..),
    PostPlan (..),
    Posting (..),
    Progress (..),
    Proof (..),
    ReviewView (..),
    ReviewerId (..),
    RunFacts (..),
    Severity (..),
    ShardRef (..),
    Shortfall (..),
    Slot (..),
    Spender (..),
    Spent (..),
    Stage (..),
    Stated (..),
    Tokens (..),
    Treatment (..),
    Unchecked (..),
    Unverdicted (..),
    VerdictReason (..),
    Verification (..),
    atLine,
    bodyText,
    capSourceName,
    categoryCaseText,
    confidenceText,
    cweIdFrom,
    decodePostPlan,
    dropReasonCaseText,
    oneLine,
    parseMarker,
    partInline,
    partSummary,
    spanning,
    statedName,
 )
import Facts.Review.Testlib.FindingGen (
    genFinishedShortfall,
    genSeverity,
    genStage,
 )
import Facts.Review.Testlib.Fixtures (
    bareRun,
    findingAt,
    findingId,
    known,
    line,
    path,
    prUrl,
    rid,
    round',
    text,
 )
import Hedgehog (annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Event (Event (..))
import Run.Testlib.LogLines (logOf)
import Shared.Show (jsonText)
import Shared.Stored.FlowName (ReviewedFlow (..))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (SpanId (..), parseRunId)
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.StepArtifact (parseSha)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Golden (golden)
import Shared.Testlib.Spelled (shardId)
import Shared.Testlib.TaskFixtures (sha)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.ReviewReport" $ do
    describe "reported" $ do
        it
            "states a new kept finding new, at its kept severity, where the review posts it"
            $ map
                (reportedAt hunks Map.empty)
                [ (findingAt "2.blockers.1" inHunk Minor, Kept Major Other)
                , (findingAt "2.blockers.2" outsideHunk Minor, Kept Major Other)
                , (findingAt "2.blockers.3" (InFile (path "src/a.ts")) Minor, Kept Major Other)
                , (findingAt "2.blockers.4" (InFile (path "src/b.ts")) Minor, Kept Major Other)
                ]
                `shouldBe` [ Reported
                                New
                                Major
                                inHunk
                                (Posted Other (Posts (Inline (path "src/a.ts") (oneLine (line 4)))) KeptUnweighed)
                           , Reported
                                New
                                Major
                                outsideHunk
                                (Posted Other (Posts (Inline (path "src/a.ts") (oneLine (line 4)))) KeptUnweighed)
                           , Reported
                                New
                                Major
                                (InFile (path "src/a.ts"))
                                (Posted Other (Posts (FileLevel (path "src/a.ts"))) KeptUnweighed)
                           , Reported
                                New
                                Major
                                (InFile (path "src/b.ts"))
                                (Posted Other (Posts Summary) KeptUnweighed)
                           ]

        it
            "names a file-level finding's placement file_level"
            $ placementsOf
                (finished [findingAt "2.blockers.1" (InFile (path "src/a.ts")) Major])
                `shouldBe` Just [Just (Aeson.String "file_level")]

        it "names a finding its verifier disproved placement disproved" $ do
            let disproved = findingAt "2.blockers.1" inHunk Major
            placementsOf
                (finished [disproved])
                    { verifications =
                        Map.singleton
                            disproved.id
                            (Disproven (VerdictReason (text "It holds.")) evidence)
                    }
                `shouldBe` Just [Just (Aeson.String "disproved")]

        it "names a minor finding its verifier could not prove placement unproven" $ do
            let unproven = findingAt "2.blockers.1" inHunk Minor
            placementsOf
                (finished [unproven])
                    { verifications =
                        Map.singleton unproven.id (Unproven (VerdictReason (text "No trace found.")))
                    }
                `shouldBe` Just [Just (Aeson.String "unproven")]

        it "names a pr-review Major no verifier settled placement unsettled" $
            placementsOf
                (finished [findingAt "2.blockers.1" inHunk Major]) {flow = PrReview}
                `shouldBe` Just [Just (Aeson.String "unsettled")]

        it "locates a Proven finding at its evidence's line, its fingerprint unchanged" $ do
            let raised = findingAt "2.blockers.1" outsideHunk Major
                proven = Map.singleton raised.id provenMajor
                resultIn view = do
                    [result] <- resultsOf view
                    (,)
                        <$> KeyMap.lookup "locations" result
                        <*> KeyMap.lookup "partialFingerprints" result
                unverified = resultIn (finished [raised])
                verified = resultIn (finished [raised]) {verifications = proven}
            fmap fst verified
                `shouldBe` Just
                    ( Aeson.toJSON
                        [ Aeson.object
                            [ "physicalLocation"
                                .= Aeson.object
                                    [ "artifactLocation" .= Aeson.object ["uri" .= ("src/a.ts" :: Text)]
                                    , "region" .= Aeson.object ["startLine" .= (4 :: Int), "endLine" .= (4 :: Int)]
                                    ]
                            ]
                        ]
                    )
            unverified `shouldSatisfy` isJust
            fmap snd verified `shouldBe` fmap snd unverified

        it
            "states a finding with an oversized why inline: the text cap keeps its comment within the limit"
            $ ( reportedAt
                    hunks
                    Map.empty
                    ( (findingAt "2.blockers.1" inHunk Minor)
                        { why = text (Text.replicate 7000 "The counter lives in memory. ")
                        }
                    , Kept Major Other
                    )
              ).shown
                `shouldBe` Posted Other (Posts (Inline (path "src/a.ts") (oneLine (line 4)))) KeptUnweighed

        it
            "states a range posted over its lines, or on the hunk line nearest its end across hunks"
            $ map
                ( \l ->
                    ( reportedAt
                        wideHunks
                        Map.empty
                        (findingAt "2.blockers.1" l Minor, Kept Major Other)
                    ).shown
                )
                [lines' 3 4, lines' 4 8]
                `shouldBe` [ Posted
                                Other
                                (Posts (Inline (path "src/a.ts") (spanning (line 3) (line 4))))
                                KeptUnweighed
                           , Posted Other (Posts (Inline (path "src/a.ts") (oneLine (line 8)))) KeptUnweighed
                           ]

        it
            "states a kept finding at the severity its verifier proved, as the review shows it"
            $ do
                let raised = findingAt "1.tests.1" inHunk Major
                    reportedProven severity =
                        reportedAt
                            hunks
                            (Map.singleton raised.id (provenAt severity))
                            (raised, Kept Major Other)
                map ((.severity) . reportedProven) [Minor, Major] `shouldBe` [Minor, Major]
                map ((.baseline) . reportedProven) [Minor, Major]
                    `shouldBe` [Updated, Unchanged]

        it "states a new rejected finding new, at its raised severity, suppressed" $
            reportedAt
                hunks
                Map.empty
                (findingAt "2.blockers.1" inHunk Minor, Dropped outsideDiff)
                `shouldBe` Reported New Minor inHunk (Suppressed outsideDiff DroppedUnweighed)

        it
            "states an earlier kept finding unchanged at its posted severity, else updated"
            $ map
                (reportedAt hunks Map.empty)
                [ (findingAt "1.tests.1" inHunk Major, Kept Major Other)
                , (findingAt "1.tests.2" inHunk Major, Kept Blocker Other)
                ]
                `shouldBe` [ Reported Unchanged Major inHunk (Posted Other (Posts Summary) KeptUnweighed)
                           , Reported Updated Blocker inHunk (Posted Other (Posts Summary) KeptUnweighed)
                           ]

        it "states an earlier fixed finding absent and any other dropped one unchanged" $
            map
                (reportedAt hunks Map.empty . (findingAt "1.tests.1" inHunk Major,))
                [Dropped Fixed, Dropped Refuted, Dropped outsideDiff]
                `shouldBe` [ Reported Absent Major inHunk (Suppressed Fixed DroppedUnweighed)
                           , Reported Unchanged Major inHunk (Suppressed Refuted DroppedUnweighed)
                           , Reported Unchanged Major inHunk (Suppressed outsideDiff DroppedUnweighed)
                           ]

    describe "a finding's SARIF result" $ do
        it
            "justifies a drop by the lead's note, else its dispute, else its reason's label"
            $ map
                (justificationOf . Dropped)
                [ Discarded
                    ( Discard
                        (Disputed (text "per process by design"))
                        (Just (text "the handler is unchanged"))
                    )
                , Discarded (Discard (Disputed (text "per process by design")) Nothing)
                , Discarded (Discard (FalsePositive (path "src/a.ts") (line 3)) Nothing)
                , Fixed
                ]
                `shouldBe` map
                    (Just . Aeson.String)
                    ["the handler is unchanged", "per process by design", "False positive", "Fixed"]

        it
            "states a kept finding's why wherever the review shows it, and none for a dropped one"
            $ do
                let raised n location = (findingAt ("2.blockers." <> n) location Major) {why = text ("why " <> n)}
                    shown = raised "1" inHunk
                    repeated = raised "2" (InFile (path "src/a.ts"))
                    offDiff = raised "3" (InFile (path "src/b.ts"))
                    disproved = raised "4" inHunk
                    dropped = raised "5" inHunk
                    keptAll = [shown, repeated, offDiff, disproved]
                    view =
                        (finished [])
                            { flow = PrReview
                            , findings =
                                [(finding, Kept Major Other) | finding <- keptAll]
                                    <> [(dropped, Dropped outsideDiff)]
                            , verifications =
                                Map.insert disproved.id (Disproven (VerdictReason (text "It holds.")) evidence) $
                                    Map.fromList [(finding.id, provenMajor) | finding <- keptAll]
                            }

                propertyOf "placement" view
                    `shouldBe` Just
                        ( map
                            (fmap Aeson.String)
                            [Just "inline", Just "file_level", Just "summary", Just "disproved", Nothing]
                        )
                propertyOf "why" view
                    `shouldBe` Just
                        ( map
                            (fmap Aeson.String)
                            [Just "why 1", Just "why 2", Just "why 3", Just "why 4", Nothing]
                        )

        it
            "states a kept finding's category and its data as properties, its CWE as a taxon"
            $ map
                (decisionFacts . Kept Major)
                [ Security Confirmed (cweIdFrom 79)
                , Rule (path ".claude/rules/haskell.md")
                , Requirement (rid "R2")
                ]
                `shouldBe` [ Just
                                ( Aeson.object
                                    [ "category" .= ("security" :: Text)
                                    , "confidence" .= ("confirmed" :: Text)
                                    , "taxa"
                                        .= [ Aeson.object
                                                [ "id" .= ("79" :: Text)
                                                , "toolComponent" .= Aeson.object ["name" .= ("CWE" :: Text)]
                                                ]
                                           ]
                                    ]
                                )
                           , Just
                                ( Aeson.object
                                    [ "category" .= ("rule" :: Text)
                                    , "rulePath" .= (".claude/rules/haskell.md" :: Text)
                                    ]
                                )
                           , Just
                                ( Aeson.object
                                    ["category" .= ("requirement" :: Text), "requirement" .= ("R2" :: Text)]
                                )
                           ]

        it "states a drop's reason and its evidence as properties" $
            map
                (decisionFacts . Dropped)
                [ Discarded (Discard (Duplicate (findingId "2.blockers.2")) Nothing)
                , Discarded (Discard (FalsePositive (path "src/a.ts") (line 3)) Nothing)
                , Refuted
                ]
                `shouldBe` [ Just
                                ( Aeson.object
                                    [ "discardReason" .= ("duplicate" :: Text)
                                    , "duplicateOf" .= ("2.blockers.2" :: Text)
                                    ]
                                )
                           , Just
                                ( Aeson.object
                                    [ "discardReason" .= ("false_positive" :: Text)
                                    , "evidence"
                                        .= Aeson.object
                                            [ "artifactLocation" .= Aeson.object ["uri" .= ("src/a.ts" :: Text)]
                                            , "region" .= Aeson.object ["startLine" .= (3 :: Int), "endLine" .= (3 :: Int)]
                                            ]
                                    ]
                                )
                           , Just (Aeson.object ["discardReason" .= ("refuted" :: Text)])
                           ]

        it
            "states how a pr-review weighed each finding: its level by the clamped severity, the reported one and the cap beside it"
            $ weighedFacts (weighable PrReview)
                `shouldBe` Just
                    [ Aeson.object
                        [ "level" .= ("warning" :: Text)
                        , "severity" .= ("minor" :: Text)
                        , "reportedSeverity" .= ("blocker" :: Text)
                        , "cappedBy" .= ("exposure" :: Text)
                        , "exposure" .= ("unstated" :: Text)
                        , "verification" .= ("proven" :: Text)
                        ]
                    , Aeson.object
                        [ "level" .= ("error" :: Text)
                        , "severity" .= ("blocker" :: Text)
                        , "reportedSeverity" .= ("blocker" :: Text)
                        , "exposure" .= ("stored" :: Text)
                        , "verification" .= ("proven" :: Text)
                        ]
                    , Aeson.object
                        [ "level" .= ("error" :: Text)
                        , "severity" .= ("major" :: Text)
                        , "exposure" .= ("exposed" :: Text)
                        , "verification" .= ("not_checked" :: Text)
                        ]
                    , Aeson.object
                        [ "level" .= ("error" :: Text)
                        , "severity" .= ("major" :: Text)
                        , "exposure" .= ("exposed" :: Text)
                        , "verification" .= ("pending" :: Text)
                        ]
                    , Aeson.object
                        [ "level" .= ("error" :: Text)
                        , "severity" .= ("major" :: Text)
                        , "exposure" .= ("published" :: Text)
                        ]
                    ]

        it "states none of it of an engineer's child review's finding" $
            weighedFacts (weighable Review)
                `shouldBe` Just
                    [ Aeson.object ["level" .= ("error" :: Text), "severity" .= (severity :: Text)]
                    | severity <- ["blocker", "blocker", "major", "major", "major"]
                    ]

    describe "the schema's closed lists"
        $ it
            "are the kernel's wire names of each category, confidence, drop reason, exposure, cap and verification"
        $ golden
            "report/sarif-enums.json"
            ( jsonText
                ( Aeson.object
                    [ "category" .= map categoryCaseText [minBound .. maxBound]
                    , "confidence" .= map confidenceText [minBound .. maxBound]
                    , "discardReason" .= map dropReasonCaseText [minBound .. maxBound]
                    , "exposure"
                        .= map statedName (map Stated [minBound .. maxBound] <> [Unstated])
                    , "cappedBy" .= map capSourceName [minBound .. maxBound]
                    , "verification"
                        .= map
                            verificationName
                            [ Counts Major Uncapped evidence ProvenConfirmed
                            , Collapsed (DroppedUnproven Major)
                            , Collapsed (DroppedDisproven Major)
                            , Collapsed (DroppedUnsettled Major AwaitingVerdict)
                            , Collapsed (DroppedUnsettled Major (NoVerdict VerifierGaveNone))
                            ]
                    ]
                )
                <> "\n"
            )

    describe "level"
        $ it
            "is an error for a blocker or major, a warning for a minor and a note for a nit"
        $ map level [Blocker, Major, Minor, Nit] `shouldBe` [Error, Error, Warning, Note]

    describe "runFacts" $ do
        it
            "states each reviewer spawn with the model it named, the wall time and the reviewers' tokens"
            $ factsOf
                [ (0, (counts 1200 80) {cacheReadTokens = Just 1000})
                , (1, (counts 300 20) {cacheReadTokens = Just 200})
                , (2, (counts 500 0) {cacheReadTokens = Just 0})
                , (3, noTokens)
                ]
                ( spawned reviewer "Reviewer: G1" (Just "claude-opus-4-5")
                    :| [ spawned reviewer "Reviewer: tests@api" (Just "claude-sonnet-4-5")
                       , spawned reviewer "Reviewer: tests@ui" Nothing
                       , spawned (AgentRole "implementer") "Reviewer: G2" Nothing
                       , ended 0
                       , ended 1
                       , ended 2
                       , ended 3
                       ]
                )
                `shouldBe` RunFacts
                    { spent =
                        Map.singleton
                            Reviewers
                            Spent
                                { models =
                                    Just (text "claude-opus-4-5")
                                        :| [Just (text "claude-sonnet-4-5"), Nothing]
                                , tokens = Just Tokens {input = 2000, cached = Just 1200, output = 100}
                                }
                    , wallTime = 7
                    }

        it "counts each spawn by spender, a retried reviewer slot twice" $
            modelsIn
                ( factsOf
                    []
                    ( spawned reviewer "Reviewer: G1" Nothing
                        :| [ spawned reviewer "Reviewer: G1" (Just "claude-opus-4-5")
                           , skepticSpawned
                           , spawned (AgentRole "verifier") "Verifier: 1" (Just "claude-haiku-4-5")
                           , spawned (AgentRole "implementer") "Build the cache" Nothing
                           ]
                    )
                )
                `shouldBe` Map.fromList
                    [ (Reviewers, [Nothing, Just (text "claude-opus-4-5")])
                    , (Skeptic, [Nothing])
                    , (Verifiers, [Just (text "claude-haiku-4-5")])
                    ]

        it "counts a resumed reviewer as one spawn, its tokens over both spans" $
            factsOf
                [(0, counts 1200 80), (2, counts 300 20)]
                ( spawned reviewer "Reviewer: G1" (Just "claude-opus-4-5")
                    :| [ ended 0
                       , continued 0 "Reviewer: G1" (Just "claude-opus-4-5")
                       , ended 2
                       ]
                )
                `shouldBe` RunFacts
                    { spent =
                        Map.singleton
                            Reviewers
                            Spent
                                { models = Just (text "claude-opus-4-5") :| []
                                , tokens = Just (Tokens 1500 Nothing 100)
                                }
                    , wallTime = 3
                    }

        it "law: a continuation adds its tokens and no spawn nor model" . hedgehog $ do
            usages <- forAll (Gen.list (Range.linear 1 8) genUsage)
            usage <- forAll genUsage
            let (events, spanTotals) = reviewersFrom 0 usages
                at = fromIntegral (length events)
                factsWith extra =
                    runFacts
                        (spanTotals <> totals [(at, usage)])
                        (logOf (NonEmpty.fromList (events <> extra)))
                before = factsWith []
                after = factsWith [continued 0 "Reviewer: G1" Nothing]
                -- The usage's tokens, as a lone spawn spends them.
                alone =
                    tokensIn (factsOf [(0, usage)] (spawned reviewer "Reviewer: G1" Nothing :| []))
            modelsIn after === modelsIn before
            Map.lookup Reviewers (tokensIn after)
                === Map.lookup Reviewers (tokensIn before) <> Map.lookup Reviewers alone

        it "states the skeptic's and the verifiers' tokens beside the reviewers'" $
            tokensIn
                ( factsOf
                    [(0, counts 1200 80), (1, counts 300 20), (2, counts 500 10), (3, counts 100 5)]
                    ( spawned reviewer "Reviewer: G1" Nothing
                        :| [ skepticSpawned
                           , spawned (AgentRole "verifier") "Verifier: 1" Nothing
                           , spawned (AgentRole "verifier") "Verifier: 2" Nothing
                           ]
                    )
                )
                `shouldBe` Map.fromList
                    [ (Reviewers, Tokens 1200 Nothing 80)
                    , (Skeptic, Tokens 300 Nothing 20)
                    , (Verifiers, Tokens 600 Nothing 15)
                    ]

        it
            "states no cached part of the reviewers' input when one reviewer span reported none"
            $ tokensIn
                ( factsOf
                    [(0, (counts 1200 80) {cacheReadTokens = Just 1000}), (1, counts 300 20)]
                    ( spawned reviewer "Reviewer: G1" Nothing
                        :| [spawned reviewer "Reviewer: G2" Nothing]
                    )
                )
                `shouldBe` Map.singleton Reviewers Tokens {input = 1500, cached = Nothing, output = 100}

        it "sums the reviewers' tokens over the spans with both counts known alone" $
            tokensIn
                ( factsOf
                    [(0, counts 1200 80), (1, noTokens {inputTokens = Just 300})]
                    ( spawned reviewer "Reviewer: G1" Nothing
                        :| [ spawned reviewer "Reviewer: G2" Nothing
                           , spawned reviewer "Reviewer: G3" Nothing
                           ]
                    )
                )
                `shouldBe` Map.singleton Reviewers (Tokens 1200 Nothing 80)

        it "takes a span's tokens from its totals, never from what its end reported" $
            tokensIn
                ( factsOf
                    [(0, counts 1200 80)]
                    (spawned reviewer "Reviewer: G1" Nothing :| [endedWith (counts 5 5) 0])
                )
                `shouldBe` Map.singleton Reviewers (Tokens 1200 Nothing 80)

        it "states no tokens when no reviewer, skeptic nor verifier ran" $
            tokensIn
                ( factsOf
                    [(0, counts 1 1)]
                    (spawned (AgentRole "implementer") "build" Nothing :| [ended 0])
                )
                `shouldBe` Map.empty

        it "law: the tokens of two runs of spans are the tokens of each, added"
            . hedgehog
            $ do
                xs <- forAll (Gen.list (Range.linear 1 8) genUsage)
                ys <- forAll (Gen.list (Range.linear 1 8) genUsage)
                tokensOver
                    (reviewersFrom 0 xs <> reviewersFrom (fromIntegral (2 * length xs)) ys)
                    === Map.unionWith
                        (<>)
                        (tokensOver (reviewersFrom 0 xs))
                        (tokensOver (reviewersFrom 0 ys))

        it "changes no total for a span with no count known" . hedgehog $ do
            usages <- forAll (Gen.list (Range.linear 1 8) genUsage)
            let spans = reviewersFrom 0 usages
                silent = fromIntegral (2 * length usages)
            tokensOver
                ( spans
                    <> ( [spawned reviewer "Reviewer: G9" Nothing, ended silent]
                       , totals [(silent, noTokens)]
                       )
                )
                === tokensOver spans

    describe "printed" $
        it "writes an inline comment's startLine only when it spans more than its line" $ do
            let view =
                    finished
                        [ findingAt "2.blockers.1" (lines' 3 4) Major
                        , findingAt "2.blockers.2" (lines' 4 8) Major
                        ]
                json = printed (Json sha) (reportOf view) {outcome = Finished wideHunks view}
            json
                `shouldSatisfy` Text.isInfixOf "\"line\":4,\"path\":\"src/a.ts\",\"startLine\":3}"
            json `shouldSatisfy` Text.isInfixOf "\"line\":8,\"path\":\"src/a.ts\"}"

    describe "postPlan" $ do
        it
            "gives the poster nothing of a pr-review's finding outside the diff, which the report lists"
            $ do
                let kept = findingAt "2.blockers.1" inHunk Major
                    dropped = findingAt "2.blockers.2" outsideHunk Major
                    reportWith findings =
                        reportOf
                            (finished []) {flow = PrReview, findings = (kept, Kept Major Other) : findings}
                    report = reportWith [(dropped, Dropped outsideDiff)]
                    read' = decodePostPlan . encodeUtf8 . printed (Json fullSha)
                read' report `shouldBe` read' (reportWith [])
                printed (Json fullSha) report
                    `shouldSatisfy` \json ->
                        all
                            (`Text.isInfixOf` json)
                            ["\"findingId\":\"2.blockers.2\"", "\"discardReason\":\"outside_diff\""]
                printed PlainText report `shouldSatisfy` Text.isInfixOf "1 kept, 1 dropped"
        it
            "plans an unfinished run's verifier-proven finding inline, its verdict incomplete"
            $ do
                let found = findingAt "2.blockers.1" inHunk Major
                    plan =
                        stoppedPlan
                            (finished [found]) {verifications = Map.singleton found.id provenMajor}
                    opening :| _ = bodyText . partSummary <$> plan.parts
                plan.progress `shouldBe` InProgress VerifiedStage
                opening `shouldSatisfy` Text.isInfixOf "ncomplete"
                [(c.path, c.lines) | c <- foldMap partInline plan.parts]
                    `shouldBe` [(path "src/a.ts", oneLine (line 4))]
        it
            "plans a verifier-proven finding inline in part 1 when the line comments spill past one review"
            $ do
                let
                    -- Posted on its evidence's line 4, after 40 findings on line 3.
                    found = findingAt "2.blockers.41" inHunk Major
                    plan =
                        Report.postPlan
                            sha
                            ( reportOf
                                (finished (forty Minor <> [found]))
                                    { verifications = Map.singleton found.id provenMajor
                                    }
                            )
                    part1 :| more = plan.parts
                more `shouldSatisfy` (not . null)
                map (.lines) (partInline part1) `shouldSatisfy` elem (oneLine (line 4))
        it
            "plans an unfinished run's proven Blocker, Major and Minor inline first, in part 1, ahead of every other kept finding"
            $ do
                let
                    -- Listed last, the Minor first, so only the plan's order puts them ahead.
                    proven =
                        [ (findingAt "2.blockers.41" inHunk Minor, Minor)
                        , (findingAt "2.blockers.42" inHunk Major, Major)
                        , (findingAt "2.blockers.43" inHunk Blocker, Blocker)
                        ]
                    plan =
                        stoppedPlan
                            (finished (forty Major <> map fst proven))
                                { verifications =
                                    Map.fromList [(f.id, provenAt severity) | (f, severity) <- proven]
                                }
                    idsOf part =
                        [ fid
                        | c <- partInline part
                        , Just (FindingMarker fid _ _) <- [parseMarker (bodyText c.body)]
                        ]
                    part1 :| more = plan.parts
                plan.progress `shouldBe` InProgress VerifiedStage
                more `shouldSatisfy` (not . null)
                take 3 (idsOf part1)
                    `shouldBe` map findingId ["2.blockers.43", "2.blockers.42", "2.blockers.41"]
        it
            "plans a finished run's review complete, with a judged verdict and no shortfall"
            $ do
                let plan =
                        Report.postPlan
                            sha
                            (reportOf (finished [findingAt "2.blockers.1" inHunk Major]))
                    opening :| _ = bodyText . partSummary <$> plan.parts
                plan.progress `shouldBe` Complete
                opening `shouldSatisfy` Text.isInfixOf "Changes needed"
                opening `shouldSatisfy` (not . Text.isInfixOf "ncomplete")
                map (.path) (foldMap partInline plan.parts) `shouldBe` [path "src/a.ts"]

    describe "the JSON"
        $ it
            "law: every report it prints, finished or not, decodes as the plan it posts"
            . hedgehog
        $ do
            shortfalls' <- forAll (Gen.list (Range.linear 0 3) genFinishedShortfall)
            kept <- forAll (Gen.list (Range.linear 0 3) genSeverity)
            stage <- forAll (Gen.maybe genStage)
            let view =
                    ( finished
                        [ findingAt ("2.blockers." <> tshow k) inHunk s
                        | (k, s) <- zip [1 :: Int ..] kept
                        ]
                    )
                        { shortfalls = shortfalls'
                        }
                report =
                    (reportOf view)
                        { outcome =
                            maybe
                                (Finished hunks view)
                                (\at -> Unfinished Report.Going (Latest at hunks view))
                                stage
                        }
            cover 10 "unfinished" (isJust stage)
            decodePostPlan (encodeUtf8 (printed (Json fullSha) report))
                === Right (Report.postPlan fullSha report)

    describe "progressOf" $
        it "is complete once the run finished, else at the stage it reached" $ do
            progressOf (Finished hunks (finished [])) `shouldBe` Complete
            [ progressOf (Unfinished unfinished (Latest stage hunks (finished [])))
              | unfinished <- [Report.Going, Report.Stopped]
              , stage <- [UntriagedStage, TriagedStage, VerifiedStage]
              ]
                `shouldBe` concat
                    ( replicate
                        2
                        [InProgress UntriagedStage, InProgress TriagedStage, InProgress VerifiedStage]
                    )

    describe "the verdict" $ do
        it
            "states each shortfall by its kind, a slot's with its reviewer and shard"
            $ viewFacts
                ( (finished [])
                    { filesRead = Coverage {read = 1, total = 4}
                    , shortfalls =
                        [ NoPlan
                        , NoDiff
                        , SlotFailed (Slot (LaneId BlockersLane) (Planned (shardId "api")))
                        , SlotUnsettled (Slot (GroupId 2) WholeDiff)
                        , LowCoverage (Coverage {read = 1, total = 4})
                        ]
                    }
                )
                `shouldBe` Just
                    ( Aeson.object
                        [ "verdict" .= ("incomplete" :: Text)
                        , "shortfalls"
                            .= [ Aeson.object ["kind" .= ("no_plan" :: Text)]
                               , Aeson.object ["kind" .= ("no_diff" :: Text)]
                               , Aeson.object
                                    [ "kind" .= ("slot_failed" :: Text)
                                    , "reviewer" .= ("blockers" :: Text)
                                    , "shard" .= ("api" :: Text)
                                    ]
                               , Aeson.object
                                    [ "kind" .= ("slot_unsettled" :: Text)
                                    , "reviewer" .= ("G2" :: Text)
                                    , "shard" .= Aeson.Null
                                    ]
                               , Aeson.object ["kind" .= ("low_coverage" :: Text)]
                               ]
                        ]
                    )

        it "states a pr-review's unverified Blocker or Major as unsettled, naming each" $
            viewFacts
                ( ( finished
                        [ (findingAt "2.blockers.1" inHunk Major) {exposure = Stated Exposed}
                        , (findingAt "2.blockers.2" inHunk Minor) {exposure = Stated Exposed}
                        ]
                  )
                    { flow = PrReview
                    }
                )
                `shouldBe` Just
                    ( Aeson.object
                        [ "verdict" .= ("incomplete" :: Text)
                        , "shortfalls"
                            .= [ Aeson.object
                                    [ "kind" .= ("unsettled" :: Text)
                                    , "findings" .= ["2.blockers.1" :: Text]
                                    ]
                               ]
                        ]
                    )

        it "law: the verdict is incomplete exactly when a shortfall is stated"
            . hedgehog
            $ do
                shortfalls' <- forAll (Gen.list (Range.linear 0 3) genFinishedShortfall)
                kept <- forAll (Gen.list (Range.linear 0 3) genSeverity)
                cover 10 "short" (not (null shortfalls'))
                cover 10 "judged" (null shortfalls')
                let facts =
                        viewFacts
                            (finished [findingAt "2.blockers.1" inHunk s | s <- kept])
                                { shortfalls = shortfalls'
                                }
                annotateShow facts
                ( do
                        Aeson.Object o <- facts
                        Aeson.String verdict <- KeyMap.lookup "verdict" o
                        Aeson.Array stated <- KeyMap.lookup "shortfalls" o
                        pure (verdict == "incomplete", length stated)
                    )
                    === Just (not (null shortfalls'), length shortfalls')
  where
    -- The verdict and shortfalls the report's JSON states of this view.
    viewFacts = reviewFacts . reportOf
    -- The SARIF result the report states of one finding of this round, so decided.
    resultOf decision = do
        [result] <-
            resultsOf
                (finished []) {findings = [(findingAt "2.blockers.1" inHunk Minor, decision)]}
        pure result
    -- Each finding's SARIF result, as the report's JSON states it.
    resultsOf view = do
        Aeson.Object json <- Aeson.decodeStrictText (printed (Json sha) (reportOf view))
        Aeson.Array results <- KeyMap.lookup "findings" json
        traverse objectOf (toList results)
    propertiesOf result = objectOf =<< KeyMap.lookup "properties" result
    objectOf value = do
        Aeson.Object fields <- pure value
        pure fields
    justificationOf decision = do
        result <- resultOf decision
        Aeson.Array suppressions <- KeyMap.lookup "suppressions" result
        [Aeson.Object suppression] <- pure (toList suppressions)
        KeyMap.lookup "justification" suppression
    -- The properties the decision adds, beside the result's taxa, if any.
    decisionFacts decision = do
        result <- resultOf decision
        properties <- propertiesOf result
        pure . Aeson.Object $
            KeyMap.filterWithKey
                ( \key _ -> key `notElem` ["findingId", "severity", "reviewer", "placement", "why"]
                )
                properties
                <> KeyMap.filterWithKey (\key _ -> key == "taxa") result
    -- Of each finding's result, its level and the properties that state its weighing.
    weighedFacts view = traverse weighing =<< resultsOf view
    weighing result = do
        level' <- KeyMap.lookup "level" result
        properties <- propertiesOf result
        pure . Aeson.Object . KeyMap.insert "level" level' $
            KeyMap.filterWithKey
                ( \key _ ->
                    key
                        `elem` ["severity", "reportedSeverity", "cappedBy", "exposure", "verification"]
                )
                properties
    -- Of this round, in a view of this flow: two Blockers proven, one with no
    -- exposure stated; a Major no verifier ran on, one still pending; and a
    -- Major the lead dropped.
    weighable flow' =
        let raised n exposure severity =
                (findingAt ("2.blockers." <> n) inHunk severity) {exposure}
            unstated = raised "1" Unstated Blocker
            stored = raised "2" (Stated Stored) Blocker
            unchecked = raised "3" (Stated Exposed) Major
            pending = raised "4" (Stated Exposed) Major
            dropped = raised "5" (Stated Published) Major
         in (finished [])
                { flow = flow'
                , findings =
                    [ (unstated, Kept Blocker Other)
                    , (stored, Kept Blocker Other)
                    , (unchecked, Kept Major Other)
                    , (pending, Kept Major Other)
                    , (dropped, Dropped outsideDiff)
                    ]
                , verifications =
                    Map.fromList [(unstated.id, provenAt Blocker), (stored.id, provenAt Blocker)]
                , standings = Map.singleton unchecked.id GroupPastCap
                }
    reviewer = AgentRole "reviewer"
    spawned role brief model = OfEngine (SpanStarted (spanStart role brief model Fresh))
    -- The pre-mortem's skeptic joins the researchers' fan, as the flow's table lists it.
    skepticSpawned =
        let start = spanStart (AgentRole "skeptic") "Risk: the cache" Nothing Fresh
         in OfEngine (SpanStarted start {family = AgentRole "researcher"})
    -- A reviewer resumed in place, continuing the span at this seq.
    continued span' brief model =
        OfEngine
            (SpanStarted (spanStart reviewer brief model (Continues (SpanId span'))))
    spanStart role brief model =
        SpanStart
            role
            role
            (Harness "claude-code")
            brief
            Nothing
            ((`Model` Nothing) <$> model)
            Nothing
            NoRepo
    ended = endedWith noTokens
    -- The span's end, reporting these tokens.
    endedWith usage span' =
        OfEngine
            ( SpanEnded
                (SpanId span')
                (WithHandback (Told ReadyWord) "READY")
                (Response usage Nothing)
                Nothing
            )
    counts input output = noTokens {inputTokens = Just input, outputTokens = Just output}
    -- Each span's tokens, as the store derives them, by the span's seq.
    totals = Map.mapKeys SpanId . Map.fromList
    -- The facts of a run with these events and each span's tokens, by its seq.
    factsOf spanTokens = runFacts (totals spanTokens) . logOf
    -- One reviewer span per usage, each ended, its spawn the log's event at
    -- seq first and on; and the usage as that span's tokens.
    reviewersFrom first usages =
        ( [ spawned reviewer ("Reviewer: G" <> tshow n) Nothing | n <- [1 .. length usages]
          ]
            <> [ended (first + n) | (n, _) <- zip [0 ..] usages]
        , totals (zip [first ..] usages)
        )
    tokensOver (events, spanTotals) = tokensIn (runFacts spanTotals (logOf (NonEmpty.fromList events)))
    tokensIn = Map.mapMaybe (.tokens) . (.spent)
    modelsIn = fmap (toList . (.models)) . (.spent)
    placementsOf = propertyOf "placement"
    -- Each finding's property under this key, as the report states it.
    propertyOf key view =
        traverse (fmap (KeyMap.lookup key) . propertiesOf) =<< resultsOf view
    -- Round 2's report of this view, on the one hunk.
    reportOf view =
        ReviewReport
            { run = known (parseRunId "00010203")
            , pr = prUrl
            , round = round' 2
            , outcome = Finished hunks view
            }
    -- The plan of a run that stopped with this view verified.
    stoppedPlan view =
        Report.postPlan
            sha
            (reportOf view)
                { outcome = Unfinished Report.Stopped (Latest VerifiedStage hunks view)
                }
    -- Findings 1 to 40 of the round, all on line 3.
    forty severity =
        [ findingAt
            ("2.blockers." <> tshow k)
            (atLine (path "src/a.ts") (line 3))
            severity
        | k <- [1 .. 40 :: Int]
        ]
    hunks = Map.fromList [(path "src/a.ts", [Hunk {start = 3, count = 2}])]
    provenMajor = provenAt Major
    provenAt severity = Proven severity evidence Nothing FixKept
    evidence = Evidence (path "src/a.ts") (line 4) (Quote (text "x"))
    -- A head the decoder takes: 'sha' is too short for 'parseSha'.
    fullSha = known (parseSha (Text.replicate 40 "a"))
    wideHunks =
        Map.fromList
            [(path "src/a.ts", [Hunk {start = 3, count = 2}, Hunk {start = 7, count = 2}])]
    outsideDiff = Discarded (Discard OutsideDiff Nothing)
    inHunk = atLine (path "src/a.ts") (line 4)
    outsideHunk = atLine (path "src/a.ts") (line 9)
    lines' from to = AtLines (path "src/a.ts") (spanning (line from) (line to))
    -- 'reported' in round 2's view of no other finding, with these verdicts.
    reportedAt hunks' verdicts = reported hunks' (finished []) {verifications = verdicts}
    finished findings =
        ReviewView
            { flow = Review
            , round = round' 2
            , pr = prUrl
            , headSha = Nothing
            , fuel = Balanced
            , ran = bareRun
            , assessment = Nothing
            , findings = [(f, Kept f.severity Other) | f <- findings]
            , discardedConcerns = []
            , requirements = Map.empty
            , checked = Map.empty
            , uncovered = Map.empty
            , toCover = Set.empty
            , skipped = []
            , filesRead = Coverage {read = 1, total = 1}
            , shortfalls = []
            , verifications = Map.empty
            , standings = Map.empty
            , testMarks = Map.empty
            }
