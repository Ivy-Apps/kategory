-- | How a report states each finding: its baseline state, severity and where it shows.
module State.Review.ReportSpec (spec) where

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
import Hedgehog (annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Fuel (Fuel (..))
import State.FlowName (ReviewedFlow (..))
import State.Golden (golden)
import State.Review.Clamp (Capped (..), capSourceName)
import State.Review.Finding (
    Category (..),
    Confidence (..),
    Coverage (..),
    Decision (..),
    Discard (..),
    DiscardReason (..),
    DropReason (..),
    Exposure (..),
    Finding (..),
    Location (..),
    Marker (..),
    Progress (..),
    Severity (..),
    Shortfall (..),
    Stage (..),
    Stated (..),
    atLine,
    categoryCaseText,
    confidenceText,
    cweIdFrom,
    dropReasonCaseText,
    oneLine,
    parseMarker,
    spanning,
    statedName,
 )
import State.Review.FindingGen (genFinishedShortfall, genSeverity, genStage)
import State.Review.Fixtures (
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
import State.Review.Post (
    PartInline (..),
    PostPlan (..),
    bodyText,
    decodePostPlan,
    partInline,
    partSummary,
 )
import State.Review.Render (
    Hunk (..),
    Placement (..),
    Posting (..),
    ReviewView (..),
    RunFacts (..),
    Spender (..),
    Spent (..),
    Tokens (..),
 )
import State.Review.Report (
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
import State.Review.Report qualified as Report
import State.Review.Report.Fixtures (reviewFacts)
import State.Review.Reviewer (Lane (..), ReviewerId (..))
import State.Review.Slot (ShardRef (..), Slot (..))
import State.Review.Verification (
    Dropped (..),
    Evidence (..),
    FixVerdict (..),
    GroupStanding (..),
    Proof (..),
    Quote (..),
    Reason (..),
    Treatment (..),
    Unchecked (..),
    Unverdicted (..),
    Verification (..),
 )
import State.Run.Event (
    AgentRole (..),
    Checkout (..),
    Event (..),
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
import State.Run.EventGen (genUsage, logOf, shardId)
import State.Run.Id (SpanId (..), parseRunId)
import State.Run.RunGen (sha)
import State.Show (jsonText, tshow)
import State.Step.Artifact (parseSha)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Report" $ do
    describe "reported" $ do
        it
            "states a new kept finding new, at its kept severity, where the review posts it"
            $ map
                (reportedAt hunks (round' 2) Map.empty Map.empty)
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
                            ( Disproven
                                (Reason (text "It holds."))
                                (Evidence (path "src/a.ts") (line 4) (Quote (text "x")))
                            )
                    }
                `shouldBe` Just [Just (Aeson.String "disproved")]

        it "names a minor finding its verifier could not prove placement unproven" $ do
            let unproven = findingAt "2.blockers.1" inHunk Minor
            placementsOf
                (finished [unproven])
                    { verifications =
                        Map.singleton unproven.id (Unproven (Reason (text "No trace found.")))
                    }
                `shouldBe` Just [Just (Aeson.String "unproven")]

        it "names a pr-review Major no verifier settled placement unsettled" $
            placementsOf
                (finished [findingAt "2.blockers.1" inHunk Major]) {flow = PrReview}
                `shouldBe` Just [Just (Aeson.String "unsettled")]

        it "locates a Proven finding at its evidence's line, its fingerprint unchanged" $ do
            let raised = findingAt "2.blockers.1" outsideHunk Major
                proven =
                    Map.singleton
                        raised.id
                        ( Proven
                            Major
                            (Evidence (path "src/a.ts") (line 4) (Quote (text "x")))
                            Nothing
                            FixKept
                        )
                resultIn view = do
                    Aeson.Object json <- Aeson.decodeStrictText (printed (Json sha) (reportOf view))
                    Aeson.Array findings <- KeyMap.lookup "findings" json
                    [Aeson.Object result] <- pure (toList findings)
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
                    (round' 2)
                    Map.empty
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
                        (round' 2)
                        Map.empty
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
                    proven severity =
                        Map.singleton
                            raised.id
                            ( Proven
                                severity
                                (Evidence (path "src/a.ts") (line 4) (Quote (text "x")))
                                Nothing
                                FixKept
                            )
                map
                    ( \severity ->
                        ( reportedAt
                            hunks
                            (round' 2)
                            (proven severity)
                            Map.empty
                            (raised, Kept Major Other)
                        ).severity
                    )
                    [Minor, Major]
                    `shouldBe` [Minor, Major]
                map
                    ( \severity ->
                        ( reportedAt
                            hunks
                            (round' 2)
                            (proven severity)
                            Map.empty
                            (raised, Kept Major Other)
                        ).baseline
                    )
                    [Minor, Major]
                    `shouldBe` [Updated, Unchanged]

        it "states a new rejected finding new, at its raised severity, suppressed" $
            reportedAt
                hunks
                (round' 2)
                Map.empty
                Map.empty
                (findingAt "2.blockers.1" inHunk Minor, Dropped outsideDiff)
                `shouldBe` Reported New Minor inHunk (Suppressed outsideDiff DroppedUnweighed)

        it
            "states an earlier kept finding unchanged at its posted severity, else updated"
            $ map
                (reportedAt hunks (round' 2) Map.empty Map.empty)
                [ (findingAt "1.tests.1" inHunk Major, Kept Major Other)
                , (findingAt "1.tests.2" inHunk Major, Kept Blocker Other)
                ]
                `shouldBe` [ Reported Unchanged Major inHunk (Posted Other (Posts Summary) KeptUnweighed)
                           , Reported Updated Blocker inHunk (Posted Other (Posts Summary) KeptUnweighed)
                           ]

        it "states an earlier fixed finding absent and any other dropped one unchanged" $
            map
                ( \decision ->
                    reportedAt
                        hunks
                        (round' 2)
                        Map.empty
                        Map.empty
                        (findingAt "1.tests.1" inHunk Major, decision)
                )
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
                            [ Counts
                                Major
                                Uncapped
                                (Evidence (path "src/a.ts") (line 4) (Quote (text "x")))
                                ProvenConfirmed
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
            $ runFacts
                ( totals
                    [ (0, (counts 1200 80) {cacheReadTokens = Just 1000})
                    , (1, (counts 300 20) {cacheReadTokens = Just 200})
                    , (2, (counts 500 0) {cacheReadTokens = Just 0})
                    , (3, noTokens)
                    ]
                )
                ( logOf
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
                ( runFacts
                    Map.empty
                    ( logOf
                        ( spawned reviewer "Reviewer: G1" Nothing
                            :| [ spawned reviewer "Reviewer: G1" (Just "claude-opus-4-5")
                               , skepticSpawned
                               , spawned (AgentRole "verifier") "Verifier: 1" (Just "claude-haiku-4-5")
                               , spawned (AgentRole "implementer") "Build the cache" Nothing
                               ]
                        )
                    )
                )
                `shouldBe` Map.fromList
                    [ (Reviewers, [Nothing, Just (text "claude-opus-4-5")])
                    , (Skeptic, [Nothing])
                    , (Verifiers, [Just (text "claude-haiku-4-5")])
                    ]

        it "counts a resumed reviewer as one spawn, its tokens over both spans" $
            runFacts
                (totals [(0, counts 1200 80), (2, counts 300 20)])
                ( logOf
                    ( spawned reviewer "Reviewer: G1" (Just "claude-opus-4-5")
                        :| [ ended 0
                           , continued 0 "Reviewer: G1" (Just "claude-opus-4-5")
                           , ended 2
                           ]
                    )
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
                factsOf extra =
                    runFacts
                        (spanTotals <> totals [(at, usage)])
                        (logOf (NonEmpty.fromList (events <> extra)))
                before = factsOf []
                after = factsOf [continued 0 "Reviewer: G1" Nothing]
                -- The usage's tokens, as a lone spawn spends them.
                alone =
                    tokensIn
                        ( runFacts
                            (totals [(0, usage)])
                            (logOf (spawned reviewer "Reviewer: G1" Nothing :| []))
                        )
            modelsIn after === modelsIn before
            Map.lookup Reviewers (tokensIn after)
                === Map.lookup Reviewers (tokensIn before) <> Map.lookup Reviewers alone

        it "states the skeptic's and the verifiers' tokens beside the reviewers'" $
            tokensIn
                ( runFacts
                    ( totals
                        [(0, counts 1200 80), (1, counts 300 20), (2, counts 500 10), (3, counts 100 5)]
                    )
                    ( logOf
                        ( spawned reviewer "Reviewer: G1" Nothing
                            :| [ skepticSpawned
                               , spawned (AgentRole "verifier") "Verifier: 1" Nothing
                               , spawned (AgentRole "verifier") "Verifier: 2" Nothing
                               ]
                        )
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
                ( runFacts
                    (totals [(0, (counts 1200 80) {cacheReadTokens = Just 1000}), (1, counts 300 20)])
                    ( logOf
                        ( spawned reviewer "Reviewer: G1" Nothing
                            :| [spawned reviewer "Reviewer: G2" Nothing]
                        )
                    )
                )
                `shouldBe` Map.singleton Reviewers Tokens {input = 1500, cached = Nothing, output = 100}

        it "sums the reviewers' tokens over the spans with both counts known alone" $
            tokensIn
                ( runFacts
                    (totals [(0, counts 1200 80), (1, noTokens {inputTokens = Just 300})])
                    ( logOf
                        ( spawned reviewer "Reviewer: G1" Nothing
                            :| [ spawned reviewer "Reviewer: G2" Nothing
                               , spawned reviewer "Reviewer: G3" Nothing
                               ]
                        )
                    )
                )
                `shouldBe` Map.singleton Reviewers (Tokens 1200 Nothing 80)

        it "takes a span's tokens from its totals, never from what its end reported" $
            tokensIn
                ( runFacts
                    (totals [(0, counts 1200 80)])
                    ( logOf
                        ( spawned reviewer "Reviewer: G1" Nothing
                            :| [ SpanEnded
                                    (SpanId 0)
                                    (WithHandback (Told ReadyWord) "READY")
                                    (Response (counts 5 5) Nothing)
                                    Nothing
                               ]
                        )
                    )
                )
                `shouldBe` Map.singleton Reviewers (Tokens 1200 Nothing 80)

        it "states no tokens when no reviewer, skeptic nor verifier ran" $
            tokensIn
                ( runFacts
                    (totals [(0, counts 1 1)])
                    (logOf (spawned (AgentRole "implementer") "build" Nothing :| [ended 0]))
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
            let json =
                    printed
                        (Json sha)
                        ReviewReport
                            { run = known (parseRunId "00010203")
                            , pr = prUrl
                            , round = round' 2
                            , outcome =
                                Finished
                                    wideHunks
                                    ( finished
                                        [ findingAt "2.blockers.1" (lines' 3 4) Major
                                        , findingAt "2.blockers.2" (lines' 4 8) Major
                                        ]
                                    )
                            }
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
                    view = (finished [found]) {verifications = Map.singleton found.id provenMajor}
                    plan =
                        Report.postPlan
                            sha
                            (reportOf view)
                                { outcome = Unfinished Report.Stopped (Latest Verified hunks view)
                                }
                    opening :| _ = bodyText . partSummary <$> plan.parts
                plan.progress `shouldBe` InProgress Verified
                opening `shouldSatisfy` Text.isInfixOf "ncomplete"
                [(c.path, c.lines) | part <- toList plan.parts, c <- partInline part]
                    `shouldBe` [(path "src/a.ts", oneLine (line 4))]
        it
            "plans a verifier-proven finding inline in part 1 when the line comments spill past one review"
            $ do
                let others =
                        [ findingAt
                            ("2.blockers." <> tshow k)
                            (atLine (path "src/a.ts") (line 3))
                            Minor
                        | k <- [1 .. 40 :: Int]
                        ]
                    -- Posted on its evidence's line 4, after 40 findings on line 3.
                    found = findingAt "2.blockers.41" inHunk Major
                    plan =
                        Report.postPlan
                            sha
                            ( reportOf
                                (finished (others <> [found]))
                                    { verifications = Map.singleton found.id provenMajor
                                    }
                            )
                    part1 :| more = plan.parts
                more `shouldSatisfy` (not . null)
                map (.lines) (partInline part1) `shouldSatisfy` elem (oneLine (line 4))
        it
            "plans an unfinished run's proven Blocker, Major and Minor inline first, in part 1, ahead of every other kept finding"
            $ do
                let others =
                        [ findingAt ("2.blockers." <> tshow k) (atLine (path "src/a.ts") (line 3)) Major
                        | k <- [1 .. 40 :: Int]
                        ]
                    -- Listed last, the Minor first, so only the plan's order puts them ahead.
                    proven =
                        [ (findingAt "2.blockers.41" inHunk Minor, Minor)
                        , (findingAt "2.blockers.42" inHunk Major, Major)
                        , (findingAt "2.blockers.43" inHunk Blocker, Blocker)
                        ]
                    view =
                        (finished (others <> map fst proven))
                            { verifications =
                                Map.fromList [(f.id, provenAt severity) | (f, severity) <- proven]
                            }
                    plan =
                        Report.postPlan
                            sha
                            (reportOf view)
                                { outcome = Unfinished Report.Stopped (Latest Verified hunks view)
                                }
                    idsOf part =
                        [ fid
                        | c <- partInline part
                        , Just (FindingMarker fid _ _) <- [parseMarker (bodyText c.body)]
                        ]
                    part1 :| more = plan.parts
                plan.progress `shouldBe` InProgress Verified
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
                [c.path | part <- toList plan.parts, c <- partInline part]
                    `shouldBe` [path "src/a.ts"]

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
              , stage <- [Untriaged, Triaged, Verified]
              ]
                `shouldBe` concat
                    (replicate 2 [InProgress Untriaged, InProgress Triaged, InProgress Verified])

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
        Aeson.Object json <-
            Aeson.decodeStrictText
                ( printed
                    (Json sha)
                    ( reportOf
                        (finished []) {findings = [(findingAt "2.blockers.1" inHunk Minor, decision)]}
                    )
                )
        Aeson.Array results <- KeyMap.lookup "findings" json
        [Aeson.Object result] <- pure (toList results)
        pure result
    justificationOf decision = do
        result <- resultOf decision
        Aeson.Array suppressions <- KeyMap.lookup "suppressions" result
        [Aeson.Object suppression] <- pure (toList suppressions)
        KeyMap.lookup "justification" suppression
    -- The properties the decision adds, beside the result's taxa, if any.
    decisionFacts decision = do
        result <- resultOf decision
        Aeson.Object properties <- KeyMap.lookup "properties" result
        pure
            ( Aeson.Object
                ( KeyMap.filterWithKey
                    (\key _ -> key `notElem` ["findingId", "severity", "reviewer", "placement"])
                    properties
                    <> KeyMap.filterWithKey (\key _ -> key == "taxa") result
                )
            )
    -- Of each finding's result, its level and the properties that state its weighing.
    weighedFacts view = do
        Aeson.Object json <- Aeson.decodeStrictText (printed (Json sha) (reportOf view))
        Aeson.Array results <- KeyMap.lookup "findings" json
        traverse
            ( \result -> do
                Aeson.Object fields <- pure result
                level' <- KeyMap.lookup "level" fields
                Aeson.Object properties <- KeyMap.lookup "properties" fields
                pure
                    ( Aeson.Object
                        ( KeyMap.insert
                            "level"
                            level'
                            ( KeyMap.filterWithKey
                                ( \key _ ->
                                    key
                                        `elem` [ "severity"
                                               , "reportedSeverity"
                                               , "cappedBy"
                                               , "exposure"
                                               , "verification"
                                               ]
                                )
                                properties
                            )
                        )
                    )
            )
            (toList results)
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
                , standings = Map.singleton unchecked.id PastCap
                }
    reviewer = AgentRole "reviewer"
    spawned role brief model = SpanStarted (spanStart role brief model Fresh)
    -- The pre-mortem's skeptic joins the researchers' fan, as the flow's table lists it.
    skepticSpawned =
        let start = spanStart (AgentRole "skeptic") "Risk: the cache" Nothing Fresh
         in SpanStarted start {family = AgentRole "researcher"}
    -- A reviewer resumed in place, continuing the span at this seq.
    continued span' brief model =
        SpanStarted (spanStart reviewer brief model (Continues (SpanId span')))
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
    ended span' =
        SpanEnded
            (SpanId span')
            (WithHandback (Told ReadyWord) "READY")
            (Response noTokens Nothing)
            Nothing
    counts input output = noTokens {inputTokens = Just input, outputTokens = Just output}
    -- Each span's tokens, as the store derives them, by the span's seq.
    totals = Map.mapKeys SpanId . Map.fromList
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
    -- Each finding's placement as the report states it.
    placementsOf view = do
        Aeson.Object json <- Aeson.decodeStrictText (printed (Json sha) (reportOf view))
        Aeson.Array findings <- KeyMap.lookup "findings" json
        traverse
            ( \finding -> do
                Aeson.Object fields <- pure finding
                Aeson.Object properties <- KeyMap.lookup "properties" fields
                pure (KeyMap.lookup "placement" properties)
            )
            (toList findings)
    -- Round 2's report of this view, on the one hunk.
    reportOf view =
        ReviewReport
            { run = known (parseRunId "00010203")
            , pr = prUrl
            , round = round' 2
            , outcome = Finished hunks view
            }
    hunks = Map.fromList [(path "src/a.ts", [Hunk {start = 3, count = 2}])]
    provenMajor = provenAt Major
    provenAt severity =
        Proven
            severity
            (Evidence (path "src/a.ts") (line 4) (Quote (text "x")))
            Nothing
            FixKept
    -- A head the decoder takes: 'sha' is too short for 'parseSha'.
    fullSha = known (parseSha (Text.replicate 40 "a"))
    wideHunks =
        Map.fromList
            [(path "src/a.ts", [Hunk {start = 3, count = 2}, Hunk {start = 7, count = 2}])]
    outsideDiff = Discarded (Discard OutsideDiff Nothing)
    inHunk = atLine (path "src/a.ts") (line 4)
    outsideHunk = atLine (path "src/a.ts") (line 9)
    lines' from to = AtLines (path "src/a.ts") (spanning (line from) (line to))
    -- 'reported' in a view of no other finding at this round, verdicts and standings.
    reportedAt hunks' current verdicts standings =
        reported
            hunks'
            (finished []) {round = current, verifications = verdicts, standings}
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
