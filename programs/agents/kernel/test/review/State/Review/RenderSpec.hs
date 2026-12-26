-- | The posted review: where each finding goes, what reviewer text cannot do, how a body fits, and the shapes.
module State.Review.RenderSpec (spec) where

import Control.Monad (guard)
import Data.Char (isAlpha, isAlphaNum, isAscii, isDigit, isHexDigit)
import Data.Foldable (for_, toList)
import Data.List (sort)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Ord (Down (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, annotate, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Network.URI (unEscapeString)
import Numeric (readDec, readHex)
import Numeric.Natural (Natural)
import State.Category.Fuel (Fuel (..))
import State.FlowName (ReviewedFlow (..))
import State.Golden (golden)
import State.Requirement.Id (RequirementId)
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
    FindingId (..),
    Line,
    Lines,
    Location (..),
    Marker (..),
    MergeVerdict (..),
    Path,
    Round,
    Severity (..),
    Shortfall (..),
    Stage (..),
    Stated (..),
    Verdict (..),
    atLine,
    categoryCase,
    categoryConfidence,
    enoughCoverage,
    lineNumber,
    linesEnd,
    linesStart,
    linesText,
    locationText,
    oneLine,
    parseMarker,
    parsePath,
    pathText,
    readLines,
    renderMarker,
    roundNumber,
    spanning,
    titleKey,
 )
import State.Review.FindingGen (
    genCategory,
    genDecision,
    genDiscard,
    genFinding,
    genFindingUpTo,
    genReviewText,
    genReviewTextUpTo,
    genReviewerId,
    genRound,
    genSeverity,
    genShortfall,
    genStage,
    genVerification,
 )
import State.Review.Fixtures (
    findingId,
    line,
    no,
    path,
    prUrl,
    quoted,
    reason,
    rid,
    round',
    text,
 )
import State.Review.Handback (Concern (..))
import State.Review.Noise (AttrState (..))
import State.Review.Post (bodyBytes, bodyLimit, commentsPerReview)
import State.Review.Render (
    Comment (..),
    FileComment (..),
    Fold (..),
    Hunk (..),
    Hunks,
    InlineComment (..),
    Item (..),
    Kept (..),
    Part (..),
    Place (..),
    Placement (..),
    PostedBullet (PostedBullet),
    Posting (..),
    Priority (..),
    ReviewPart (..),
    ReviewView (..),
    RunFacts (..),
    Spender (..),
    Spent (..),
    Tokens (..),
    anchored,
    codeSpan,
    fitParts,
    keptFinding,
    markdownText,
    parseBullets,
    parseHeader,
    parseInline,
    partsText,
    permalink,
    place,
    placement,
    reviewParts,
    verdictOf,
 )
import State.Review.Render qualified as Posted (PostedBullet (..))
import State.Review.Reviewer (Lane (..), ReviewerId (..), reviewerIdText)
import State.Review.Skip (Filter (..), Skip (..))
import State.Review.Slot (ShardRef (..), Slot (..))
import State.Review.TestCode (TestMarks (..))
import State.Review.Verification (
    Evidence,
    FixVerdict (..),
    GroupStanding (PastCap, Settled),
    Reach (..),
    Verification (..),
 )
import State.Run.Id (seamsShard)
import State.Step.Artifact (
    Judgement (..),
    NonBlank,
    Sha (..),
    Url (..),
    nonBlankText,
 )
import Test.Hspec (
    Spec,
    describe,
    it,
    shouldBe,
    shouldNotSatisfy,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "State.Review.Render" $ do
    describe "place" $ do
        it "law: lines are inside exactly when they share one with a hunk of their file" $
            hedgehog $ do
                fileHunks <- forAll genHoldingHunks
                lines' <- forAll genNearLines
                let shares =
                        any
                            (\n -> lineNumber (linesStart lines') <= n && n <= lineNumber (linesEnd lines'))
                            (hunkLines fileHunks)
                cover 10 "inside" shares
                cover 10 "outside" (not shares)
                place (Map.fromList [(limiter, fileHunks)]) (AtLines limiter lines')
                    === (if shares then Inside else Outside)

        it "law: a file with lines in the diff, cited with no line, is outside" $
            hedgehog $ do
                fileHunks <- forAll genHoldingHunks
                place (Map.fromList [(limiter, fileHunks)]) (InFile limiter) === Outside

        it "law: a file not in the diff is outside, with or without a line" $
            hedgehog $ do
                fileHunks <- forAll (Gen.choice [genHoldingHunks, genLinelessHunks])
                location <- forAll (genPlaceIn apiTest)
                place (Map.fromList [(limiter, fileHunks)]) location === Outside

        it
            "law: a file whose hunks hold no line, as deleted, binary or -diff, is inside, with or without a line"
            $ hedgehog
            $ do
                fileHunks <- forAll genLinelessHunks
                location <- forAll (genPlaceIn limiter)
                place (Map.fromList [(limiter, fileHunks)]) location === Inside

    describe "placement" $ do
        it
            "posts a finding of this round on a line inside a hunk inline, and bullets it"
            $ do
                let review = rendered limiterHunks (viewOf [(resets, Kept Major Other)])
                map (\c -> (c.path, c.lines)) review.inline
                    `shouldBe` [(limiter, oneLine (line 42))]
                [fid | FindingMarker fid _ _ <- markersIn review.summary] `shouldBe` [resets.id]

        it
            "posts a finding on a line outside every hunk on the hunk line nearest it, its own line in its marker"
            $ do
                let review =
                        rendered
                            limiterHunks
                            (viewOf [(resets {location = atLine limiter (line 12)}, Kept Major Other)])
                map (\c -> (c.path, c.lines)) review.inline
                    `shouldBe` [(limiter, oneLine (line 30))]
                map (markdownText . (.body)) review.inline
                    `shouldSatisfy` all (Text.isInfixOf "<!-- review-location: src/limiter.ts:12 -->")

        it "posts a finding halfway between two hunks on the earlier hunk's line" $
            anchored
                (Map.fromList [(limiter, [Hunk 10 2, Hunk 15 2])])
                (round' 2)
                resets {location = atLine limiter (line 13)}
                `shouldBe` Inline limiter (oneLine (line 11))

        it "posts a range inside one hunk as one comment over its lines" $ do
            let review =
                    rendered
                        limiterHunks
                        (viewOf [(resets {location = limiterAt 40 44}, Kept Major Other)])
            map (\c -> (c.path, c.lines)) review.inline
                `shouldBe` [(limiter, spanning (line 40) (line 44))]
            map (markdownText . (.body)) review.inline
                `shouldSatisfy` all (Text.isInfixOf "<!-- review-location: src/limiter.ts:40-44 -->")

        it "posts a range across two hunks on its last line, the range in its marker" $ do
            let hunks = Map.fromList [(limiter, [Hunk 30 5, Hunk 40 10])]
                review =
                    rendered
                        hunks
                        (viewOf [(resets {location = limiterAt 32 44}, Kept Major Other)])
            map (\c -> (c.path, c.lines)) review.inline
                `shouldBe` [(limiter, oneLine (line 44))]
            map (markdownText . (.body)) review.inline
                `shouldSatisfy` all (Text.isInfixOf "<!-- review-location: src/limiter.ts:32-44 -->")

        it
            "posts a range whose last line is outside every hunk on the hunk line nearest that line"
            $ do
                let review =
                        rendered
                            limiterHunks
                            (viewOf [(resets {location = limiterAt 44 52}, Kept Major Other)])
                map (\c -> (c.path, c.lines)) review.inline
                    `shouldBe` [(limiter, oneLine (line 49))]
                map (markdownText . (.body)) review.inline
                    `shouldSatisfy` all (Text.isInfixOf "<!-- review-location: src/limiter.ts:44-52 -->")

        it
            "posts a finding beside a deletion-only hunk on its file"
            $ do
                let hunks = Map.fromList [(limiter, [Hunk 42 0])]
                    review = rendered hunks (viewOf [(resets, Kept Major Other)])
                anchored hunks (round' 2) resets `shouldBe` FileLevel limiter
                review.inline `shouldBe` []
                map (.path) review.fileLevel `shouldBe` [limiter]

        it "posts a finding on a whole file on its file, its bullet naming the file" $ do
            let review =
                    rendered
                        limiterHunks
                        (viewOf [(resets {location = InFile limiter}, Kept Major Other)])
            anchored limiterHunks (round' 2) resets {location = InFile limiter}
                `shouldBe` FileLevel limiter
            map (.path) review.fileLevel `shouldBe` [limiter]
            review.inline `shouldBe` []
            summaryOf review
                `shouldSatisfy` Text.isInfixOf "<!-- review-location: src/limiter.ts -->"

        it "lists a finding on a file the diff does not touch in the summary alone" $
            anchored (Map.fromList [(apiTest, [Hunk 1 40])]) (round' 2) resets
                `shouldBe` Summary

        it "lists an earlier finding raised again in the summary alone, as still open" $ do
            let review =
                    rendered
                        limiterHunks
                        (viewOf [(resets {id = findingId "1.regressions.1"}, Kept Major Other)])
            review.inline `shouldBe` []
            summaryOf review `shouldSatisfy` Text.isInfixOf ") · Still open\n"

        it "lists a discarded finding with its reason, and no marker to read back" $ do
            let disputed = Disputed (text "the limit is per process by design")
                review =
                    rendered
                        limiterHunks
                        (viewOf [(resets, Dropped (Discarded (Discard disputed Nothing)))])
            review.inline `shouldBe` []
            markersIn review.summary `shouldBe` []
            summaryOf review
                `shouldSatisfy` Text.isInfixOf
                    "<details><summary>Outside the diff · Discarded (1)</summary>\n\n- **Disputed**: The limit resets when the server restarts. `src/limiter.ts:42`: the limit is per process by design\n\n</details>"

        it
            "shows every blocking finding first, five not blocking, and collapses the rest"
            $ do
                let review =
                        rendered
                            Map.empty
                            (viewOf ((resets, Kept Major Other) : map (minorAt . (60 +)) [1 .. 7]))
                    visible = Text.lines (fst (Text.breakOn "<details>" (summaryOf review)))
                    notBlocking =
                        Text.lines (snd (Text.breakOn "### Not blocking (7)" (summaryOf review)))
                take 1 (filter (Text.isPrefixOf "- ") visible)
                    `shouldBe` ["- 🟠 Major · 💬 Other"]
                filter
                    (Text.isPrefixOf "- ")
                    (takeWhile (not . Text.isPrefixOf "<details>") notBlocking)
                    `shouldSatisfy` ((== 5) . length)
                summaryOf review
                    `shouldSatisfy` Text.isInfixOf "<summary>2 more findings</summary>"

        it "orders the summary: blocking, unverified, coverage, overflow, then the rest" $ do
            let blocker = (resets, Kept Major (Bug Potential))
                unproven = (resets {id = findingId "2.regressions.2"}, Kept Blocker Other)
                droppedMinor = (resets {id = findingId "2.regressions.3"}, Kept Minor Other)
                view =
                    (viewOf [blocker, unproven, droppedMinor, minorAt 64, nit 42])
                        { verifications =
                            Map.fromList
                                [ (findingId "2.regressions.2", Unproven (reason "No path shown."))
                                , (findingId "2.regressions.3", Unproven (reason "No path shown."))
                                ]
                        , toCover = Set.fromList [limiter, docs, apiTest, path "big.lock"]
                        , checked = Map.singleton (LaneId TestsLane) (Set.singleton limiter)
                        , skipped =
                            [ (path "big.lock", Filtered Generated)
                            , (apiTest, Deferred (text "next round"))
                            ]
                        , requirements = Map.singleton (rid "R1") (Met, Nothing)
                        }
                summary = summaryOf (rendered Map.empty view)
                headings =
                    [ "### Blocking (1)"
                    , "### Unverified, not blocking (1)"
                    , "<summary>Files not read (1)</summary>"
                    , "<summary>Skipped noise files (1)</summary>"
                    , "<summary>Dropped by the verifier (1)</summary>"
                    , "<summary>Deferred files (1)</summary>"
                    , "### Not blocking (1)"
                    , "<summary>What this PR does</summary>"
                    , "<summary>Requirements (1)</summary>"
                    , "<summary>Why this verdict</summary>"
                    , "<summary>Nits (1)</summary>"
                    , "<summary>How this review ran</summary>"
                    ]
                at heading = Text.length (fst (Text.breakOn heading summary))
            filter (not . (`Text.isInfixOf` summary)) headings `shouldBe` []
            map at headings `shouldBe` sort (map at headings)

        it "lists a nit in the collapsed Nits alone, and still posts it inline" $ do
            let review = rendered limiterHunks (viewOf [nit 42])
                visible = fst (Text.breakOn "<details>" (summaryOf review))
            length review.inline `shouldBe` 1
            visible `shouldNotSatisfy` Text.isInfixOf "review:F"
            visible
                `shouldSatisfy` Text.isInfixOf "**0 findings** · 1 nit · read 2 of 2 files"
            summaryOf review `shouldSatisfy` Text.isInfixOf "<summary>Nits (1)</summary>"

        it "lists a bug before a design finding of the same severity" $ do
            let design = (resets, Kept Major Design)
                bug = (resets {id = findingId "2.regressions.2"}, Kept Major (Bug Potential))
                listed review = [fid | FindingMarker fid _ _ <- markersIn review.summary]
            listed (rendered Map.empty (viewOf [design, bug]))
                `shouldBe` [findingId "2.regressions.2", findingId "2.regressions.1"]

        it
            "law: the summary lists each kept finding once, worst first, bugs before style within a severity"
            . hedgehog
            $ do
                calls <-
                    forAll (Gen.list (Range.linear 0 12) ((,) <$> genSeverity <*> genCategory))
                let findings =
                        [ ( resets {id = FindingId (round' 2) (LaneId BlockersLane) (no k)}
                          , Kept severity category
                          )
                        | (k, (severity, category)) <- zip [1 ..] calls
                        ]
                    rankOf = Map.fromList [(f.id, (Down s, categoryCase c)) | (f, Kept s c) <- findings]
                    listed =
                        [ fid
                        | FindingMarker fid _ _ <-
                            markersIn (rendered Map.empty (viewOf findings)).summary
                        ]
                    ranks = mapMaybe (`Map.lookup` rankOf) listed
                length listed === length findings
                Set.fromList listed === Map.keysSet rankOf
                ranks === sort ranks

        it
            "lists each file a lane left unread though another read it, and those out of the plan apart"
            $ do
                let view =
                        (viewOf [])
                            { uncovered = Map.singleton (LaneId BlockersLane) (Set.fromList [limiter, docs])
                            , toCover = Set.fromList [limiter, docs]
                            , checked = Map.singleton (LaneId TestsLane) (Set.singleton limiter)
                            , skipped =
                                [ (path "package-lock.json", Filtered Generated)
                                , (apiTest, Deferred (text "next round"))
                                ]
                            }
                    summary = summaryOf (rendered Map.empty view)
                summary
                    `shouldSatisfy` Text.isInfixOf
                        "<details><summary>Files not read (2)</summary>\n\n- `docs/guide.md`\n\n- `src/limiter.ts`\n\n</details>"
                summary
                    `shouldSatisfy` Text.isInfixOf
                        "<details><summary>Skipped noise files (1)</summary>\n\n- `package-lock.json` (generated)\n\n</details>"
                summary
                    `shouldSatisfy` Text.isInfixOf
                        ( "<details><summary>Deferred files (1)</summary>\n\n- `"
                            <> pathText apiTest
                            <> "` (next round)\n\n</details>"
                        )

        it "lists each file the counts leave unread, though no reviewer was assigned it" $ do
            let view =
                    (viewOf [])
                        { filesRead = Coverage {read = 2, total = 4}
                        , toCover = Set.fromList [limiter, apiTest, docs, path "src/store.ts"]
                        , uncovered = Map.empty
                        }
            summaryOf (rendered Map.empty view)
                `shouldSatisfy` Text.isInfixOf
                    "<details><summary>Files not read (2)</summary>\n\n- `docs/guide.md`\n\n- `src/store.ts`\n\n</details>"

    describe "summary" $ do
        it
            "opens with the verdict, one impact sentence, the reviewed commit and the counts"
            $ Text.unlines
                (take 7 (Text.lines (summaryOf (rendered limiterHunks changesNeededView))))
                `shouldBe` "## 🟠 Changes needed\n\n1 major finding should be fixed before merge, and 1 requirement is not met.\n\nReviewed commit [9f8e7d6](https://github.com/o/r/commit/9f8e7d6c5b4a39281706f5e4d3c2b1a098765432)\n\n**2 findings** · 1 nit · read 9 of 10 files\n"

        it "names no commit before gather logged one" $
            summaryOf (rendered Map.empty (viewOf []) {headSha = Nothing})
                `shouldNotSatisfy` Text.isInfixOf "Reviewed commit"

        it "names no commit of a PR outside GitHub, whose repo it cannot link" $
            summaryOf
                ( rendered
                    Map.empty
                    (viewOf []) {pr = Url "https://gitlab.com/o/r/-/merge_requests/1"}
                )
                `shouldNotSatisfy` Text.isInfixOf "Reviewed commit"

        it
            "lists each requirement's verdict as an emoji and its word, collapsed, with the reviewers' reason"
            $ do
                let view =
                        (viewOf [])
                            { requirements =
                                Map.fromList
                                    [ (rid "R1", (Met, Just (text "Each client gets its own limit.")))
                                    , (rid "R2", (NotMet, Nothing))
                                    , (rid "R3", (Unverified, Just (text "No test reaches it.")))
                                    ]
                            }
                summaryOf (rendered Map.empty view)
                    `shouldSatisfy` Text.isInfixOf
                        "<details><summary>Requirements (3)</summary>\n\n- ✅ Met · R1: Each client gets its own limit.\n\n- ❌ Not met · R2\n\n- ❔ Unverified · R3: No test reaches it.\n\n</details>"

        it "needs changes for a requirement Not met, with only a Minor kept" $ do
            let view =
                    (viewOf [(resets, Kept Minor Other)])
                        { requirements =
                            Map.fromList [(rid "R1", (NotMet, Just (text "The limit resets.")))]
                        }
            summaryOf (rendered Map.empty view)
                `shouldSatisfy` Text.isPrefixOf "## 🟠 Changes needed\n\n1 requirement is not met.\n\n"

        it "says a review that falls short is incomplete, never that it found nothing" $ do
            let summary = summaryOf (rendered Map.empty (viewOf []) {shortfalls = [NoPlan]})
            ( Text.isPrefixOf "## ❓ Review incomplete" summary
                , Text.isInfixOf "Nothing to change" summary
                )
                `shouldBe` (True, False)

        it "never reads Mergeable while the review falls short" $ hedgehog $ do
            (current, hunks, findings) <- forAll genReview
            missed <-
                forAll ((:) <$> genShortfall <*> Gen.list (Range.linear 0 3) genShortfall)
            let summary = (rendered hunks (viewWith current findings) {shortfalls = missed}).summary
            assert (Text.isPrefixOf "## ❓ Review incomplete\n" summary)
            assert (not (Text.isInfixOf "Mergeable" summary))

        it
            "gives no verdict while the run is not terminal, naming the stage it stopped at"
            $ hedgehog
            $ do
                (current, _, findings) <- forAll genReview
                (stage, missed) <-
                    forAll ((,) <$> genStage <*> Gen.list (Range.linear 0 3) genShortfall)
                case verdictOf (viewWith current findings) {shortfalls = NotTerminal stage : missed} of
                    Incomplete shortfalls -> assert (NotTerminal stage `elem` shortfalls)
                    Judged verdict -> annotate (show verdict) >> failure

    describe "proof before blocking" $ do
        it "never blocks on a finding the verifier left Unproven or Disproven" $ hedgehog $ do
            (current, _, findings) <- forAll genReview
            verdicts <-
                forAll
                    ( traverse
                        (const (Gen.element [Unproven (reason "No path shown."), disproven]))
                        (Map.fromList [(finding.id, ()) | (finding, _) <- findings])
                    )
            verdictOf (viewWith current findings) {verifications = verdicts}
                === Judged Mergeable

        it "blocks on a Proven finding at the verifier's severity, not triage's" $
            map
                (\(triaged, proven) -> verdictOf (provenAt triaged proven))
                [(Minor, Blocker), (Blocker, Major), (Blocker, Nit)]
                `shouldBe` [Judged DontMerge, Judged ChangesNeeded, Judged Mergeable]

        it
            "labels an Unproven major's comment unverified above its impact, never in its header"
            $ do
                let view =
                        (viewOf [(resets, Kept Major Other)])
                            { verifications = Map.singleton resets.id (Unproven (reason "No path shown."))
                            }
                    bodies = map (markdownText . (.body)) (rendered limiterHunks view).inline
                map (take 3 . Text.splitOn "\n\n") bodies
                    `shouldBe` [
                                   [ "🟠 Major · 💬 Other"
                                   , "**The limit resets when the server restarts.**"
                                   , "*Unverified: the verifier could not prove it, so it does not block.*\nThe counter lives in memory."
                                   ]
                               ]

        it
            "quotes a Proven finding's evidence in a code span above its impact, and reads it back"
            $ do
                let view =
                        (provenAt Major Major)
                            { verifications =
                                Map.singleton
                                    resets.id
                                    (Proven Major (quoted "src/limiter.ts" 42 "a `tick` <!-- x") Nothing FixKept)
                            }
                    bodies = map (markdownText . (.body)) (rendered limiterHunks view).inline
                map (take 1 . drop 2 . Text.splitOn "\n\n") bodies
                    `shouldBe` [
                                   [ "**Evidence:** ``a `tick` <\x200B!-- x``\nThe counter lives in memory."
                                   ]
                               ]
                map (fmap ((.why) . fst) . parseInline) bodies `shouldBe` [Just resets.why]

        it
            "labels a finding no verifier checked not verified once the review is verified alone"
            $ map
                ( \standings ->
                    any
                        (Text.isInfixOf "*Not verified: " . markdownText . (.body))
                        (rendered limiterHunks (viewOf [(resets, Kept Major Other)]) {standings}).inline
                )
                [Map.empty, Map.singleton resets.id Settled]
                `shouldBe` [False, True]

        it
            "says whether a verifier ran but gave no verdict or none ran, and reads either back"
            $ do
                let bodies standing =
                        map
                            (markdownText . (.body))
                            ( rendered
                                limiterHunks
                                (viewOf [(resets, Kept Major Other)])
                                    { standings = Map.singleton resets.id standing
                                    }
                            ).inline
                    labels = map (foldMap (take 1 . Text.lines . (!! 2) . Text.splitOn "\n\n") . bodies)
                labels [Settled, PastCap]
                    `shouldBe` [ ["*Not verified: a verifier ran but gave no verdict.*"]
                               , ["*Not verified: no verifier checked it.*"]
                               ]
                map (map (fmap ((.why) . fst) . parseInline) . bodies) [Settled, PastCap]
                    `shouldBe` [[Just resets.why], [Just resets.why]]

        it "blocks on a finding no verifier checked, at triage's severity" $
            verdictOf (viewOf [(resets, Kept Blocker Other)]) `shouldBe` Judged DontMerge

        it "counts a Proven finding at the verifier's severity in the impact line" $
            summaryOf (rendered limiterHunks (provenAt Minor Major))
                `shouldSatisfy` Text.isInfixOf "1 major finding should be fixed before merge."

        it "posts a Proven finding on its evidence's line" $
            map
                (\c -> (c.path, c.lines))
                ( rendered
                    limiterHunks
                    (provenAt Major Major)
                        { findings = [(resets {location = atLine limiter (line 12)}, Kept Major Other)]
                        }
                ).inline
                `shouldBe` [(limiter, oneLine (line 42))]

        it "reads Mergeable with a few files unread, and lists them" $ do
            let view =
                    (viewOf [])
                        { filesRead = Coverage {read = 47, total = 50}
                        , uncovered =
                            Map.singleton (LaneId TestsLane) (Set.fromList [docs, apiTest, limiter])
                        , toCover = Set.fromList [docs, apiTest, limiter]
                        , checked = Map.empty
                        }
                summary = summaryOf (rendered Map.empty view)
            summary `shouldSatisfy` Text.isPrefixOf "## ✅ Mergeable\n"
            summary `shouldSatisfy` Text.isInfixOf "read 47 of 50 files"
            summary `shouldSatisfy` Text.isInfixOf "<summary>Files not read (3)</summary>"

        it "omits every section with nothing to show" $ do
            let summary =
                    summaryOf (rendered Map.empty (viewWith (round' 1) []) {assessment = Nothing})
            map
                (`Text.isInfixOf` summary)
                [ "more finding"
                , "What this PR does"
                , "Requirements"
                , "Files not read"
                , "Discarded"
                , "Nits"
                , "Since last review"
                ]
                `shouldBe` replicate 7 False

        it
            "tells how the review ran: round, fuel, wall time, subagents by spender and model, files read, this round's funnel and each spender's tokens"
            $ summaryOf
                ( rendered
                    Map.empty
                    (viewOf funnelFindings)
                        { verifications = funnelVerdicts
                        , discardedConcerns = [(Concern ("A note" :| []), Discard OutsideDiff Nothing)]
                        }
                )
                `shouldSatisfy` Text.isInfixOf
                    "<details><summary>How this review ran</summary>\n\nRound 2 · Fuel Max · 12m 34s\n\n8 subagents: 5 reviewers · 1 skeptic · 2 verifiers\n\nModels: 3 on claude-opus-4-5 · 4 on claude-sonnet-4-5 · 1 on the default model\n\nRead 2 of 2 files\n\nThis round: 5 raised → 3 kept → 1 proven · 1 disproven · 1 unchecked\n\nSubagent tokens:\n- 5 reviewers: 182K in (82% cached) · 9.3K out\n- 1 skeptic: 30K in · 1.2K out\n- 2 verifiers: 52K in (77% cached) · 2.1K out\n\n</details>"

        it "shows no funnel before the lead triaged" $
            summaryOf
                ( rendered
                    Map.empty
                    (viewOf funnelFindings) {shortfalls = [NotTerminal Untriaged]}
                )
                `shouldNotSatisfy` Text.isInfixOf "This round:"

        it "ends the funnel at kept when this round kept no finding" $
            summaryOf (rendered Map.empty (viewOf []))
                `shouldSatisfy` Text.isInfixOf "\n\nThis round: 0 raised → 0 kept\n\n"

        it "shows no cached share past the input, nor of no input" $
            for_ [Tokens 100 (Just 101) 5, Tokens 0 (Just 0) 5] $ \tokens ->
                summaryOf
                    ( rendered
                        Map.empty
                        (ranWith (tokensOnly (Map.singleton Reviewers tokens)))
                    )
                    `shouldNotSatisfy` Text.isInfixOf "cached"

        it "states the wall time in whole seconds, from the first unit not zero" $
            for_ [(0, "0s"), (59.9, "59s"), (3600, "1h 0m 0s"), (3725, "1h 2m 5s")] $ \(time, spelled) ->
                summaryOf (rendered Map.empty (ranWith (\facts -> facts {wallTime = time})))
                    `shouldSatisfy` Text.isInfixOf ("Fuel Max · " <> spelled <> "\n")

        it "omits the tokens when no spender's are known" $
            summaryOf
                (rendered Map.empty (ranWith (tokensOnly Map.empty)))
                `shouldNotSatisfy` Text.isInfixOf "tokens"

        it "omits one spender's tokens alone when its are not known" $ do
            let summary =
                    summaryOf
                        ( rendered
                            Map.empty
                            ( ranWith
                                ( \facts ->
                                    facts
                                        { spent = Map.adjust (\spent -> spent {tokens = Nothing}) Skeptic facts.spent
                                        }
                                )
                            )
                        )
            summary `shouldNotSatisfy` Text.isInfixOf "- 1 skeptic:"
            summary `shouldSatisfy` Text.isInfixOf "- 2 verifiers:"

        it "omits the cached share of the reviewers' input when it is not known" $
            summaryOf
                ( rendered
                    Map.empty
                    ( ranWith
                        (tokensOnly (Map.singleton Reviewers (Tokens 182400 Nothing 9310)))
                    )
                )
                `shouldSatisfy` Text.isInfixOf "- 5 reviewers: 182K in · 9.3K out\n"

        it "names a spawn's model as given, the default for none, and counts each spawn" $
            summaryOf
                ( rendered
                    Map.empty
                    ( ranWith
                        ( \facts ->
                            facts {spent = Map.singleton Verifiers (Spent (Nothing :| [Nothing]) Nothing)}
                        )
                    )
                )
                `shouldSatisfy` Text.isInfixOf
                    "\n\n2 subagents: 2 verifiers\n\nModels: 2 on the default model\n\n"

        it "states no subagent and no model when the run spawned none" $
            summaryOf (rendered Map.empty (ranWith (\facts -> facts {spent = Map.empty})))
                `shouldSatisfy` Text.isInfixOf "\n\n0 subagents\n\nRead 2 of 2 files\n\n"

        it
            "tells new, still open, fixed and refuted findings apart since the last review"
            $ summaryOf (rendered limiterHunks changesNeededView)
                `shouldSatisfy` Text.isInfixOf
                    "<details><summary>Since last review</summary>\n\n- New: 2\n\n- Still open: 1\n\n- Fixed: 1\n\n- Refuted: 1\n\n</details>"

        it "shows no lane, group, shard nor run id outside its markers" $
            for_ [changesNeededView, incompleteView, dontMergeView] $ \view -> do
                let visible = map visibleText (bodiesOf (rendered limiterHunks view))
                    ids =
                        map reviewerIdText ([LaneId l | l <- [minBound .. maxBound]] <> [GroupId 1])
                            <> ["8f3c2a1e", "shard"]
                filter (\body -> any (`Text.isInfixOf` body) ids) visible `shouldBe` []

        it
            "lists the concerns the lead discarded, each note collapsed, each item in a fence no backtick run inside closes"
            $ do
                let concern = Concern ("Unread: a ````` b" :| ["two\nlines"])
                    review =
                        rendered
                            Map.empty
                            (viewOf []) {discardedConcerns = [(concern, Discard OutsideDiff Nothing)]}
                summaryOf review
                    `shouldSatisfy` Text.isInfixOf
                        "- **Outside the diff**: a reviewer's note the review could not read\n\n  <details><summary>The note</summary>\n\n  ``````\n  Unread: a ````` b\n  ``````\n\n  ```\n  two\n  lines\n  ```\n\n  </details>"

        it
            "ends a concern's line at a lone CR or a CRLF, as Markdown does, inside its fence"
            $ do
                let concern = Concern ("a\rb" :| ["c\r\nd"])
                    review =
                        rendered
                            Map.empty
                            (viewOf []) {discardedConcerns = [(concern, Discard OutsideDiff Nothing)]}
                summaryOf review
                    `shouldSatisfy` Text.isInfixOf "\n  ```\n  a\n  b\n  ```\n\n  ```\n  c\n  d\n  ```"

    describe "the header" $ do
        it "shows the severity, the category and its confidence" $
            map
                (Text.takeWhile (/= '\n') . markdownText . (.body))
                (rendered limiterHunks (viewOf [(resets, Kept Major (Bug Confirmed))])).inline
                `shouldBe` ["🟠 Major · 🐛 Bug · Confirmed"]

        it "shows no confidence for a category that has none" $
            parseHeader "⚪ Nit · 📐 Design"
                `shouldBe` Just (Nit, categoryCase Design, Nothing)

        it "reads back the severity, category and confidence each comment shows" $ hedgehog $ do
            (current, hunks, findings) <- forAll genReview
            let review = rendered hunks (viewWith current findings)
                kept = Map.fromList [(f.id, (s, c)) | (f, Kept s c) <- findings]
            for_ review.inline $ \c -> do
                let body = markdownText c.body
                case (parseMarker body, parseHeader (Text.takeWhile (/= '\n') body)) of
                    (Just (FindingMarker fid _ _), Just read') ->
                        Just read'
                            === fmap
                                (\(s, cat) -> (s, categoryCase cat, categoryConfidence cat))
                                (Map.lookup fid kept)
                    _ -> failure

    describe "reviewer text" $ do
        it "cannot close a collapsed block nor open or close a comment" $ do
            let hostile = resets {title = text "Ends </DETAILS> <details> and <!-- hides -->"}
                summary = summaryOf (rendered Map.empty (viewOf [(hostile, Kept Major Other)]))
            summary
                `shouldSatisfy` Text.isInfixOf "Ends &lt;/DETAILS> &lt;details> and &lt;!-- hides --&gt;"

        it "cannot open a code fence on a line of its own" $
            inlineWhy "```ts" `shouldSatisfy` elem "\\```ts"

        it "cannot open an HTML block on a line of its own" $
            inlineWhy "<div>" `shouldSatisfy` elem "\\<div>"

        it "pings no one it names, in a title or a why" $ do
            let named = resets {title = text "Ask @alice first.", why = text "As @bob said."}
                review = rendered limiterHunks (viewOf [(named, Kept Major Other)])
                bodies = bodiesOf review
            filter (\body -> any (`Text.isInfixOf` body) ["@alice", "@bob"]) bodies
                `shouldBe` []
            filter (Text.isInfixOf "@\x200B\&alice") bodies
                `shouldSatisfy` ((== 2) . length)

        it "pings no one after a backslash, as a character reference or fullwidth" $
            inlineWhy "Ask \\@alice, &#64;bob, &commat;carol and ＠dave."
                `shouldSatisfy` elem
                    "Ask \\@\x200B\&alice, &\x200B\&#64;bob, &\x200B\&commat;carol and ＠\x200B\&dave."

        it "pings no one a model's name holds, nor opens a comment" $ do
            let summary =
                    summaryOf
                        ( rendered
                            Map.empty
                            ( ranWith $ \ran ->
                                ran
                                    { spent =
                                        Map.singleton Reviewers (Spent (Just (text "@alice <!-- x") :| []) Nothing)
                                    }
                            )
                        )
            summary `shouldSatisfy` Text.isInfixOf "1 on @\x200B\&alice &lt;!-- x"

        it
            "reads back text that starts with an escaped block opener, or holds an escape's result"
            $ do
                let escaped =
                        resets
                            { title = text "&lt;details> --&gt; @\x200B\&u &amp;"
                            , why = text "\\<div> opens. \\```ts too."
                            , fix = text "\\\\~~~ and &#64;u."
                            }
                fmap fst (parseInline (inlineBodyOf escaped)) `shouldBe` Just escaped

        it
            "fences a code span one backtick past the longest run, padded where a backtick or space edges it"
            $ map
                codeSpan
                ["src/a.ts", "a ``b`` c", "`x`", " a ", "   ", "<!-- review:F1 -->"]
                `shouldBe` [ "`src/a.ts`"
                           , "```a ``b`` c```"
                           , "`` `x` ``"
                           , "`  a  `"
                           , "`   `"
                           , "`<\x200B!-- review:F1 -->`"
                           ]

        it
            "law: a code span shows its one line of text as written, but for zero-width spaces, and spells no marker"
            $ hedgehog
            $ do
                quote <-
                    forAll
                        ( Text.concat
                            <$> Gen.list
                                (Range.linear 1 8)
                                (Gen.element ["`", "``", "```", " ", "<!--", "-->", "<", "@", "&", "a", "\\"])
                        )
                let posted = codeSpan quote
                    visible = Text.filter (/= '\x200B')
                cover 5 "the text starts or ends with a backtick" $
                    any
                        (\edge -> edge quote == Just '`')
                        [fmap fst . Text.uncons, fmap snd . Text.unsnoc]
                cover 5 "the text holds a comment opener" ("<!--" `Text.isInfixOf` quote)
                annotate (Text.unpack posted)
                fmap visible (codeSpanContent posted) === Just (visible quote)
                assert (not ("<!--" `Text.isInfixOf` posted))

        it "spaces a mention in a code span too, where the space shows not" $
            inlineWhy "Call `@alice` now." `shouldSatisfy` elem "Call `@\x200B\&alice` now."

        it "pings no one in a URL, which GitHub may not link" $
            inlineWhy "See http://@octocat and https://x.io/@bob now."
                `shouldSatisfy` elem "See http://@\x200B\&octocat and https://x.io/@\x200B\&bob now."

        it "keeps a bracket in a title inside its link, and reads it back" $ do
            let bracketed = resets {id = findingId "1.regressions.1", title = text "Index a[0] first."}
                summary = (rendered Map.empty (viewOf [(bracketed, Kept Major Other)])).summary
            summary
                `shouldSatisfy` Text.isInfixOf
                    "  [Index a\\[0\\] first.](https://github.com/o/r/pull/1/files#diff-"
            map (fmap (.title)) (parseBullets summary)
                `shouldBe` [Right (text "Index a[0] first.")]

        it "percent-encodes a path whose --> would close its location marker" $ do
            let arrow = path "src/a-->b.ts"
                review =
                    rendered
                        Map.empty
                        (viewOf [(resets {location = atLine arrow (line 3)}, Kept Major Other)])
            summaryOf review
                `shouldSatisfy` Text.isInfixOf "<!-- review-location: src/a--%3Eb.ts:3 -->"
            map (fmap (.location)) (parseBullets review.summary)
                `shouldBe` [Right (atLine arrow (line 3))]

        it "law: no rendered body holds a live mention, whatever a model wrote where" $
            hedgehog $ do
                (hunks, view) <- forAll genHostileView
                for_ (bodiesOf (rendered hunks view)) $ \body -> do
                    annotate (Text.unpack body)
                    liveMentions body === []

    describe "fitting" $ do
        it "loses no bullet of an oversized review: each spills into a later part once" $ do
            let parts = reviewParts Map.empty (viewOf manyMinors)
                bodies = map (markdownText . (.body)) (toList parts)
            length parts `shouldSatisfy` (> 1)
            [fid | body <- bodies, FindingMarker fid _ _ <- markersIn body]
                `shouldBe` [f.id | (f, _) <- manyMinors]
            for_ bodies $ \body -> do
                bodyBytes body `shouldSatisfy` (<= bodyLimit)
                balanced body `shouldBe` True

        it
            "lists every bullet past commentsPerReview inline comments, a whole-file one too"
            $ do
                let onLine k =
                        ( resets {id = FindingId (round' 2) (LaneId TestsLane) (no k)}
                        , Kept Major Other
                        )
                    onFile =
                        ( resets
                            { id = FindingId (round' 2) (LaneId TestsLane) (no 99)
                            , location = InFile limiter
                            }
                        , Kept Minor Other
                        )
                    findings = map onLine [1 .. fromIntegral commentsPerReview + 1] <> [onFile]
                    review = rendered limiterHunks (viewOf findings)
                length review.inline `shouldSatisfy` (> commentsPerReview)
                sort [fid | FindingMarker fid _ _ <- markersIn review.summary]
                    `shouldBe` sort [f.id | (f, _) <- findings]

        it
            "caps an oversized evidence quote, so its comment and part post within the limit"
            $ do
                let long = Text.replicate 7000 "minified();"
                    view =
                        (provenAt Major Major)
                            { verifications =
                                Map.singleton
                                    resets.id
                                    (Proven Major (quoted "src/limiter.ts" 42 long) Nothing FixKept)
                            }
                    review = rendered limiterHunks view
                    bodies = map (markdownText . (.body)) review.inline
                length bodies `shouldBe` 1
                bodyBytes review.summary `shouldSatisfy` (<= bodyLimit)
                for_ bodies $ \body -> do
                    bodyBytes body `shouldSatisfy` (<= bodyLimit)
                    body `shouldSatisfy` Text.isInfixOf "... (truncated, "

        it
            "caps an oversized why, so its comment posts within the limit, saying what it cut"
            $ do
                let long = resets {why = text (Text.replicate 7000 "The counter lives in memory. ")}
                    review = rendered limiterHunks (viewOf [(long, Kept Major Other)])
                    bodies = map (markdownText . (.body)) review.inline
                length bodies `shouldBe` 1
                for_ bodies $ \body -> do
                    bodyBytes body `shouldSatisfy` (<= bodyLimit)
                    body `shouldSatisfy` Text.isInfixOf "... (truncated, "
                [fid | FindingMarker fid _ _ <- markersIn review.summary] `shouldBe` [resets.id]

        it "law: every body and part fits and leaves no block, comment nor fence open" $ hedgehog $ do
            view <- forAll genBigView
            let parts = reviewParts limiterHunks view
                bodies =
                    [ markdownText body
                    | part <- toList parts
                    , body <- part.body : map (.body) part.inline <> map (.body) part.fileLevel
                    ]
            cover 20 "spilled into 2+ parts" (length parts > 1)
            cover 5 "a text was truncated" (any (Text.isInfixOf "(truncated, ") bodies)
            for_ bodies $ \body -> do
                assert (bodyBytes body <= bodyLimit)
                assert (balanced body)
            for_ parts $ \part -> assert (length part.inline <= commentsPerReview)

        it "law: no loss - the parts post each bullet once and each inline comment once" $ hedgehog $ do
            view <- forAll genBigView
            let parts = toList (reviewParts limiterHunks view)
                marked =
                    [ fid | part <- parts, FindingMarker fid _ _ <- markersIn (markdownText part.body)
                    ]
                posted = [f.id | (f, Kept _ _) <- view.findings]
                commented =
                    [ fid
                    | part <- parts
                    , c <- part.inline
                    , Just (FindingMarker fid _ _) <- [parseMarker (markdownText c.body)]
                    ]
                onLines =
                    [ f.id
                    | (f, Kept _ _) <- view.findings
                    , Inline _ _ <- [anchored limiterHunks view.round f]
                    ]
                onFiles = [c.path | part <- parts, c <- part.fileLevel]
                onWholeFiles =
                    [ path'
                    | (f, Kept _ _) <- view.findings
                    , FileLevel path' <- [anchored limiterHunks view.round f]
                    ]
            cover 10 "a comment on a whole file" (not (null onFiles))
            sort marked === sort posted
            length commented === length (foldMap (.inline) parts)
            sort commented === sort onLines
            sort onFiles === sort onWholeFiles

        it "law: parts within the limit come back as one, unchanged" $ hedgehog $ do
            -- At most 6 sections of 2 items of 2 comments: always within commentsPerReview.
            parts <-
                forAll (genPartsWith genShortText (Range.linear 0 2) (Range.linear 0 2))
            fitParts (bodyBytes (partsText parts)) parts === parts :| []

        it
            "law: spilling loses no item, keeps its order and section, and every fixed part in part 1"
            $ hedgehog
            $ do
                parts <- forAll genParts
                limit <- forAll (genLimit parts)
                let first :| later = fitParts limit parts
                    sectionsOf part = [(fold, items) | Section fold items <- part]
                    byPosition ps = map (foldMap snd) (List.transpose (map sectionsOf ps))
                cover 10 "spilled into 2+ parts" (not (null later))
                [t | Stays t <- first] === [t | Stays t <- parts]
                for_ later $ \part -> do
                    take 1 part === [Stays "Continued review."]
                    map fst (sectionsOf part) === map fst (sectionsOf parts)
                byPosition (first : later) === map snd (sectionsOf parts)

        it
            "law: each part fits, an item too big alone cut to fit, saying so; the next item never fit the part before"
            $ hedgehog
            $ do
                parts <-
                    forAll (genPartsWith genLongText (Range.linear 0 30) (Range.linear 0 12))
                limit <- forAll (genLimit parts)
                let fitted = toList (fitParts limit parts)
                    fits part =
                        bodyBytes (partsText part) <= limit
                            && length (foldMap (.comments) (itemsOf part)) <= commentsPerReview
                    sectionItems = [length items | Section _ items <- parts]
                cover 5 "an item too big for a part alone" $
                    any ((> limit) . bodyBytes . (.text)) (itemsOf parts)
                cover 5 "a section split across parts" $
                    any (\n -> n > 0 && n < sum sectionItems) [length (itemsOf p) | p <- fitted]
                        && length fitted > 1
                for_ fitted $ \part -> assert (fits part)
                length (itemsOf (concat fitted)) === length (itemsOf parts)
                foldMap (.comments) (itemsOf (concat fitted))
                    === foldMap (.comments) (itemsOf parts)
                for_ (zip (foldMap fillOrder fitted) (fillOrder parts)) $ \(posted, given) ->
                    case Text.breakOn "... (truncated, " posted.text of
                        (_, "") -> posted.text === given.text
                        (kept, _) -> assert (kept `Text.isPrefixOf` given.text)
                for_ (zip fitted (drop 1 fitted)) $ \(before, after) ->
                    case firstItem after of
                        Just (at, item) -> assert (not (fits (addAt at item before)))
                        Nothing -> failure

        it "law: a proven item never lands in a later part than another item" $
            hedgehog $ do
                parts <- forAll genParts
                limit <- forAll (genLimit parts)
                let fitted = toList (fitParts limit parts)
                    partsOf priority =
                        [ n
                        | (n, part) <- zip [1 :: Int ..] fitted
                        , item <- itemsOf part
                        , item.priority == priority
                        ]
                cover 10 "a proven item and another in 2+ parts" $
                    length fitted > 1
                        && not (null (partsOf ProvenFinding))
                        && not (null (partsOf InSummaryOrder))
                for_ (partsOf ProvenFinding) $ \proven ->
                    for_ (partsOf InSummaryOrder) $ \other -> assert (proven <= other)

        it "cuts an item too big for any part after its marker line, which stays whole" $ do
            let marker = renderMarker (FindingMarker resets.id (round' 2) Unstated)
                long = Text.replicate 400 "detail "
                item =
                    Item
                        { text = "- bullet\n  " <> marker <> "\n\n" <> long
                        , comments = []
                        , priority = InSummaryOrder
                        }
                cut = case fitParts 1000 [Section (Open "Findings") [item]] of
                    [Section (Open _) [posted]] :| [] -> posted.text
                    other -> error ("one part of one item, not " <> show other)
            cut `shouldSatisfy` Text.isPrefixOf ("- bullet\n  " <> marker <> "\n\ndetail ")
            cut `shouldSatisfy` Text.isSuffixOf " bytes)"
            bodyBytes cut `shouldSatisfy` (<= 1000)

    describe "properties" $ do
        it
            "counts this round's findings in the funnel, its buckets summing to the kept ones"
            $ hedgehog
            $ do
                (current, hunks, findings) <- forAll genReview
                checked <- forAll (Gen.subsequence [f.id | (f, _) <- findings])
                verdicts <-
                    forAll (traverse (\fid -> (fid,) <$> Gen.element anyVerdict) checked)
                let review =
                        rendered
                            hunks
                            (viewWith current findings) {verifications = Map.fromList verdicts}
                    thisRound = [decision | (f, decision) <- findings, f.id.round == current]
                    keptNow = length [() | Kept _ _ <- thisRound]
                annotate (Text.unpack review.summary)
                case funnelCounts review.summary of
                    Just (raised, kept, buckets) -> do
                        (raised, kept) === (length thisRound, keptNow)
                        sum buckets === keptNow
                    Nothing -> failure

        it "states as many subagents as the run spawned, by spender and by model" $
            hedgehog $ do
                spans <-
                    forAll
                        ( Gen.list
                            (Range.linear 0 12)
                            ( (,)
                                <$> Gen.element [Reviewers, Skeptic, Verifiers]
                                <*> Gen.element [Nothing, Just (text "claude-opus-4-5"), Just (text "a b")]
                            )
                        )
                let summary =
                        summaryOf
                            ( rendered
                                Map.empty
                                ( ranWith
                                    ( \facts ->
                                        facts
                                            { spent =
                                                Map.fromListWith (flip (<>)) [(s, Spent (m :| []) Nothing) | (s, m) <- spans]
                                            }
                                    )
                                )
                            )
                    lines' = Text.lines summary
                    subagents = [l | l <- lines', " subagent" `Text.isInfixOf` l]
                    models = [rest | l <- lines', Just rest <- [Text.stripPrefix "Models: " l]]
                annotate (Text.unpack summary)
                case subagents of
                    [l] -> do
                        let (printed, bySpender) = Text.breakOn ": " l
                        countOf printed === Just (length spans)
                        fmap sum (traverse countOf (dotted (Text.drop 2 bySpender)))
                            === Just (length spans)
                    _ -> failure
                fmap sum (traverse countOf (foldMap dotted models)) === Just (length spans)

        it
            "merges what one spender spent twice: the models append, the known tokens add up, and the cached ones only when each known side has them"
            . hedgehog
            $ do
                one <- forAll genSpent
                other <- forAll genSpent
                third <- forAll genSpent
                let both = one <> other
                    known = toList . (.tokens)
                    knownOfEach = known one <> known other
                    cachedSum = fmap sum . traverse (.cached)
                cover 10 "tokens on both sides" (length knownOfEach == 2)
                cover 10 "tokens on one side" (length knownOfEach == 1)
                cover
                    5
                    "cached tokens on both sides"
                    (length (mapMaybe (.cached) knownOfEach) == 2)
                both.models === one.models <> other.models
                null (known both) === null knownOfEach
                sum (map (.input) (known both)) === sum (map (.input) knownOfEach)
                sum (map (.output) (known both)) === sum (map (.output) knownOfEach)
                cachedSum (known both) === cachedSum knownOfEach
                both <> third === one <> (other <> third)

        it
            "shows a cached share exactly when the cached input is known and within the input"
            $ hedgehog
            $ do
                input <- forAll (Gen.integral (Range.exponential 0 10_000_000))
                cached <-
                    forAll
                        ( Gen.maybe
                            ( Gen.frequency
                                [ (3, Gen.integral (Range.linear 0 input))
                                , (1, Gen.integral (Range.linear (input + 1) (input * 2 + 1)))
                                ]
                            )
                        )
                let summary =
                        summaryOf
                            ( rendered
                                Map.empty
                                ( ranWith
                                    (tokensOnly (Map.singleton Reviewers (Tokens input cached 7)))
                                )
                            )
                Text.isInfixOf "% cached" summary
                    === any (\c -> input > 0 && c <= input) cached

        it
            "bullets each kept finding once, and posts it inline exactly when it is on lines of this round's file that has a hunk line"
            $ hedgehog
            $ do
                (current, hunks, findings) <- forAll genReview
                let review = rendered hunks (viewWith current findings)
                    inlineIds =
                        [ fid
                        | Just (FindingMarker fid _ _) <-
                            map (parseMarker . markdownText . (.body)) review.inline
                        ]
                    summaryIds = [fid | FindingMarker fid _ _ <- markersIn review.summary]
                    kept = [f | (f, Kept _ _) <- findings]
                    onHunkLines f = case f.location of
                        AtLines file _ ->
                            f.id.round == current
                                && not (null (hunkLines (Map.findWithDefault [] file hunks)))
                        InFile _ -> False
                annotate (Text.unpack review.summary)
                Set.fromList inlineIds === Set.fromList [f.id | f <- kept, onHunkLines f]
                Set.fromList summaryIds === Set.fromList [f.id | f <- kept]
                length summaryIds === length kept

        it
            "law: spans each inline comment over its finding's lines when one hunk holds them, else on the hunk line nearest its end, the earlier on a tie"
            $ hedgehog
            $ do
                (current, hunks, findings) <- forAll genReview
                let review = rendered hunks (viewWith current findings)
                    locations = Map.fromList [(f.id, f.location) | (f, Kept _ _) <- findings]
                    holds h l = h.start <= lineNumber l && lineNumber l < h.start + h.count
                    holdsAll fileHunks lines' =
                        any (\h -> holds h (linesStart lines') && holds h (linesEnd lines')) fileHunks
                    placed =
                        [ (c, file, lines')
                        | c <- review.inline
                        , Just (FindingMarker fid _ _) <- [parseMarker (markdownText c.body)]
                        , Just (AtLines file lines') <- [Map.lookup fid locations]
                        ]
                cover 5 "a comment on its finding's own lines" $
                    any (\(c, _, lines') -> c.lines == lines') placed
                cover 5 "a comment moved to the nearest hunk line" $
                    any (\(c, _, lines') -> c.lines /= lines') placed
                length placed === length review.inline
                for_ placed $ \(c, file, lines') -> do
                    annotate (Text.unpack (markdownText c.body))
                    let fileHunks = Map.findWithDefault [] file hunks
                        end = lineNumber (linesEnd lines')
                        distance n = if n >= end then n - end else end - n
                        at = lineNumber (linesEnd c.lines)
                    c.path === file
                    assert (holdsAll fileHunks c.lines)
                    if holdsAll fileHunks lines'
                        then c.lines === lines'
                        else do
                            c.lines === oneLine (linesEnd c.lines)
                            assert (all (\n -> (distance n, n) >= (distance at, at)) (hunkLines fileHunks))

        it "reads back each shown finding's own marker, whatever the reviewer wrote" $
            hedgehog $ do
                (current, hunks, findings) <- forAll genReview
                let review = rendered hunks (viewWith current findings)
                    markers =
                        map (parseMarker . markdownText . (.body)) review.inline
                            <> map (parseMarker . markdownText . (.body)) review.fileLevel
                            <> map Just (markersIn review.summary)
                    -- Marker has no Ord (Sha has none): its text, one to one with it, orders the set.
                    texts = Set.fromList . map (fmap renderMarker)
                texts markers
                    === texts [Just (FindingMarker f.id current f.exposure) | (f, Kept _ _) <- findings]

        modifyMaxSuccess (const 300)
            $ it
                "law: reads each inline comment back into its finding at the kept severity, labelled or not"
            $ hedgehog
            $ do
                (current, hunks, findings) <- forAll genReview
                let ids = [finding.id | (finding, _) <- findings]
                unproven <- forAll (Gen.subsequence ids)
                settled <- forAll (Gen.frequency [(1, Gen.subsequence ids), (1, pure ids)])
                let review =
                        rendered
                            hunks
                            (viewWith current findings)
                                { verifications =
                                    Map.fromList [(fid, Unproven (reason "No path shown.")) | fid <- unproven]
                                , standings = Map.fromList [(fid, Settled) | fid <- settled]
                                }
                    labelled label = any (Text.isInfixOf label . markdownText . (.body)) review.inline
                -- Each label shows in about 4% of reviews, so 300 tests see each about 12 times.
                cover 2 "an unverified label" (labelled "*Unverified: ")
                cover 2 "a not verified label" (labelled "*Not verified: ")
                for_ review.inline $ \c -> do
                    annotate (Text.unpack (markdownText c.body))
                    case parseInline (markdownText c.body) of
                        Just (finding, posted) -> do
                            posted === current
                            Just finding === Map.lookup finding.id (keptAt findings)
                        Nothing -> failure

        it
            "law: reads each bullet of the summary back into what it shows of its finding"
            $ hedgehog
            $ do
                (current, hunks, findings) <- forAll genReview
                let summary = (rendered hunks (viewWith current findings)).summary
                    bullets = parseBullets summary
                annotate (Text.unpack summary)
                length bullets === length [() | FindingMarker {} <- markersIn summary]
                length bullets === length (keptAt findings)
                for_ bullets $ \case
                    Right posted ->
                        Just posted
                            === (shown current <$> Map.lookup posted.id (keptAt findings))
                    Left raw -> do
                        annotate (Text.unpack raw)
                        failure

        it "reads a bullet an older renderer posted as not read" $
            parseBullets
                "- **Minor** - No test covers the 429 reply. `src/api.test.ts`\n  <!-- review:F1.tests.1 round:1 -->"
                `shouldBe` [ Left
                                "- **Minor** - No test covers the 429 reply. `src/api.test.ts`\n  <!-- review:F1.tests.1 round:1 -->"
                           ]

    describe "a pr-review" $ do
        it "posts only its Proven findings inline" $
            map (.path) (rendered limiterHunks prReviewView).inline
                `shouldBe` [limiter, limiter, apiTest]
        it
            "shows a finding its verifier proved off the diff at its reviewer's line, the evidence quoted with its place"
            $ let title = "The rename breaks the caller."
                  changed = atLine limiter (line 40)
                  broken = exposedAt "1.regressions.9" changed title
                  review =
                    rendered
                        limiterHunks
                        (viewWith (round' 1) [(broken, Kept Blocker (Bug Confirmed))])
                            { flow = PrReview
                            , verifications =
                                Map.singleton
                                    broken.id
                                    ( Proven
                                        Blocker
                                        (quoted "src/caller.ts" 7 "limit(user)")
                                        (Just (Reach (changed :| [])))
                                        FixKept
                                    )
                            }
                  bodies = map (markdownText . (.body)) review.inline
               in ( [(c.path, linesText c.lines) | c <- review.inline]
                  , map (Text.isInfixOf "**Evidence:** `limit(user)` at `src/caller.ts:7`") bodies
                  , map (fmap ((.location) . fst) . parseInline) bodies
                  , [ ("/files#diff-" `Text.isInfixOf` l, "R40)" `Text.isInfixOf` l)
                    | l <- Text.lines review.summary
                    , title `Text.isInfixOf` l
                    ]
                  , "caller.ts" `Text.isInfixOf` review.summary
                  )
                    `shouldBe` ([(limiter, "40")], [True], [Just changed], [(True, True)], False)
        it
            "law: posts the same review as if no finding or concern outside the diff was raised"
            . hedgehog
            $ do
                (hunks, drawn) <- forAll genHostileView
                let view = drawn {flow = PrReview}
                    outside = Discard OutsideDiff <$> Gen.maybe genReviewText
                    raise k =
                        (,)
                            <$> genFinding
                                (FindingId view.round <$> genReviewerId <*> pure (no k))
                                (atLine <$> genHostilePath <*> genAnyLine)
                            <*> (Dropped . Discarded <$> outside)
                findings <- forAll (traverse raise [101 .. 103])
                concerns <-
                    forAll
                        ( Gen.list
                            (Range.linear 0 2)
                            ((,) . Concern . pure . nonBlankText <$> genReviewText <*> outside)
                        )
                asFile
                    ( rendered
                        hunks
                        view
                            { findings = findings <> view.findings
                            , discardedConcerns = concerns <> view.discardedConcerns
                            }
                    )
                    === asFile (rendered hunks view)
        it
            "still lists its other discards, and an earlier round's finding it discarded since"
            $ let discardedAs why = Dropped (Discarded (Discard why Nothing))
                  summary =
                    ( rendered
                        limiterHunks
                        ( viewOf
                            [ (fst (minorAt 31), discardedAs (Disputed (text "it is by design")))
                            , (fst (minorAt 32), discardedAs OutsideDiff)
                            , (resets {id = findingId "1.regressions.1"}, discardedAs OutsideDiff)
                            ]
                        )
                            { flow = PrReview
                            }
                    ).summary
               in map
                    (`Text.isInfixOf` summary)
                    [ "<summary>Discarded (1)</summary>\n\n- **Disputed**: The limit resets"
                    , "src/limiter.ts:32"
                    , "- Discarded: 1"
                    , "This round: 1 raised → 0 kept"
                    ]
                    `shouldBe` [True, False, True, True]
        it "keeps a requirement's Not met reason beside a finding outside the diff" $
            let view =
                    (viewOf [(resets, Dropped (Discarded (Discard OutsideDiff Nothing)))])
                        { flow = PrReview
                        , requirements =
                            Map.singleton (rid "R1") (NotMet, Just (text "The limit resets."))
                        }
             in summaryOf (rendered limiterHunks view)
                    `shouldSatisfy` Text.isInfixOf "Not met · R1: The limit resets."
        it
            "posts a Proven Potential finding as Confirmed, with the lines its assumption holds at, and reads it back"
            $ let bodies = map (markdownText . (.body)) (rendered limiterHunks prReviewView).inline
               in [ ( Text.takeWhile (/= '\n') body
                    , "**Assumption holds at:** `src/limiter.ts:31` → `src/limiter.ts:38`"
                        `Text.isInfixOf` body
                    , fmap ((.id) . fst) (parseInline body)
                    )
                  | body <- bodies
                  , "A missing key shares one bucket." `Text.isInfixOf` body
                  ]
                    `shouldBe` [("🟡 Minor · 🐛 Bug · Confirmed", True, Just (findingId "1.regressions.4"))]
        it
            "says a Proven Potential finding's why is Confirmed, not Potential, and reads its why back"
            $ let bodies = map (markdownText . (.body)) (rendered limiterHunks prReviewView).inline
               in [ ( "Confirmed: a request with no key" `Text.isInfixOf` body
                    , "Potential" `Text.isInfixOf` body
                    , fmap ((.why) . fst) (parseInline body)
                    )
                  | body <- bodies
                  , "A missing key shares one bucket." `Text.isInfixOf` body
                  ]
                    `shouldBe` [(True, False, Just provenPotential.why)]
        it "keeps a Confirmed finding's why as its reviewer wrote it" $
            inlineWhy "Potential: the count resets."
                `shouldSatisfy` elem "Potential: the count resets."
        it
            "keeps a Proven Potential finding with no reach, as an older kernel recorded, Potential and out of the inline comments"
            $ let unreached =
                    ( exposedAt
                        "1.regressions.9"
                        (atLine limiter (line 46))
                        "A stale key outlives its bucket."
                    )
                        { severity = Major
                        }
                  view =
                    prReviewView
                        { findings = prReviewView.findings <> [(unreached, Kept Major (Bug Potential))]
                        , verifications =
                            prReviewView.verifications
                                <> Map.singleton
                                    unreached.id
                                    (Proven Major (quoted "src/limiter.ts" 47 "userId") Nothing FixKept)
                        }
                  kept = keptFinding view unreached Major (Bug Potential)
                  bodies = map (markdownText . (.body)) (rendered limiterHunks view).inline
               in ( kept.category
                  , kept.finding.location
                  , any ("A stale key outlives its bucket." `Text.isInfixOf`) bodies
                  )
                    `shouldBe` (Bug Potential, atLine limiter (line 46), False)
        it
            "posts a Proven Minor internal data-model finding and a Proven house-rule finding inline"
            $ let modeling =
                    ( exposedAt
                        "1.data-model.1"
                        (atLine limiter (line 46))
                        "The user id is a bare String."
                    )
                        { severity = Minor
                        , exposure = Stated Internal
                        }
                  houseRule =
                    ( exposedAt
                        "1.house-rules.1"
                        (atLine limiter (line 48))
                        "An early return guards a sum type."
                    )
                        { severity = Minor
                        }
                  proven at = Proven Minor (quoted "src/limiter.ts" at "userId") Nothing FixKept
                  view =
                    prReviewView
                        { findings =
                            prReviewView.findings
                                <> [ (modeling, Kept Minor (DataIntegrity Confirmed))
                                   , (houseRule, Kept Minor (Rule (path "engineering")))
                                   ]
                        , verifications =
                            prReviewView.verifications
                                <> Map.fromList [(modeling.id, proven 46), (houseRule.id, proven 48)]
                        }
                  bodies = map (markdownText . (.body)) (rendered limiterHunks view).inline
               in map
                    (\title -> any (Text.isInfixOf title) bodies)
                    ["The user id is a bare String.", "An early return guards a sum type."]
                    `shouldBe` [True, True]
        it
            "lists its Unproven, Disproven and unchecked findings collapsed, never as bullets"
            $ let summary = (rendered limiterHunks prReviewView).summary
                  -- Shown once, and that once is its collapsed line.
                  shownOnceAs (label, title) =
                    ( Text.count title summary
                    , Text.isInfixOf ("**" <> label <> "**: " <> title) summary
                    )
               in map
                    shownOnceAs
                    [ ("Unproven", "The window never slides.")
                    , ("Disproven", "The limit is read twice.")
                    , ("Not verified", "Bursts pass the limit.")
                    ]
                    `shouldBe` replicate 3 (1, True)
        it "caps a Proven Security Blocker whose every location is test code at Minor" $
            map (verdictOf . testSecretView) [Review, PrReview]
                `shouldBe` [Judged DontMerge, Judged Mergeable]
        it "counts a Proven Blocker at the verifier's severity, not triage's Major" $
            verdictOf
                ( provenBlockerView
                    { findings =
                        [ (finding, Kept Major category)
                        | (finding, Kept _ category) <- provenBlockerView.findings
                        ]
                    }
                )
                `shouldBe` Judged DontMerge
        it
            "caps a Proven Blocker at Minor once the diff's marks make its file test code"
            $ map
                (\marks -> verdictOf provenBlockerView {testMarks = marks})
                [Map.empty, Map.singleton limiter TestMarks {testAttr = Set, testSpans = []}]
                `shouldBe` [Judged DontMerge, Judged Mergeable]
        it "caps no Proven Blocker in a test file whose evidence is production code" $
            verdictOf
                (testSecretView PrReview)
                    { verifications =
                        Map.singleton
                            testSecret.id
                            ( Proven
                                Blocker
                                (quoted "src/limiter.ts" 36 "free")
                                (Just (Reach (atLine apiTest (line 10) :| [])))
                                FixKept
                            )
                    }
                `shouldBe` Judged DontMerge
        it "gives no verdict while a Blocker or Major went unverified, naming it" $
            verdictOf prReviewView
                `shouldBe` Incomplete (UnsettledFindings (findingId "1.regressions.3" :| []) :| [])
        it
            "lists an unverified finding under its own heading, apart from the verifier's drops"
            $ let summary = (rendered limiterHunks prReviewView).summary
               in map
                    (`Text.isInfixOf` summary)
                    [ "<summary>Dropped by the verifier (3)</summary>"
                    , "<summary>Not verified, not counted (1)</summary>"
                    ]
                    `shouldBe` [True, True]
        it "judges with an unverified finding its caps leave a Minor" $
            verdictOf unsettledMajorView
                `shouldBe` Judged Mergeable
        it
            "never lets a requirement not met alone change the verdict, as a child review does"
            $ map
                (\flow -> verdictOf ((viewOf []) {flow, requirements = notMet}))
                [Review, PrReview]
                `shouldBe` [Judged ChangesNeeded, Judged Mergeable]
        it "law: adding or raising a finding never moves the verdict toward mergeable"
            . hedgehog
            $ do
                (current, _, drawn) <- forAll genReview
                flow <- forAll (Gen.element [Review, PrReview])
                let ids = [finding.id | (finding, _) <- drawn]
                verified <- forAll (Gen.subsequence ids)
                verifications <- forAll (traverse (\fid -> (fid,) <$> genVerification) verified)
                settled <- forAll (Gen.subsequence ids)
                -- Half the runs plant an unverified exposed Major: the drawn
                -- findings rarely reach the cover label below, as an
                -- unstated exposure caps a finding to a Minor. A random
                -- index keeps 'added', which drops the last finding, from
                -- always dropping the plant.
                findings <-
                    forAll $
                        Gen.bool >>= \case
                            False -> pure drawn
                            True -> do
                                plant <-
                                    identify
                                        current
                                        ( fromIntegral (length drawn) + 1
                                        , (resets {exposure = Stated Exposed}, Kept Major Design)
                                        )
                                at <- Gen.int (Range.linear 0 (length drawn))
                                pure (let (front, back) = splitAt at drawn in front <> [plant] <> back)
                let view kept =
                        (viewWith current kept)
                            { flow
                            , verifications = Map.fromList verifications
                            , standings = Map.fromList [(fid, Settled) | fid <- settled]
                            }
                    keptAt' = [k | (k, (_, Kept _ _)) <- zip [0 :: Int ..] findings]
                raised <-
                    forAll
                        (if null keptAt' then pure Nothing else Just <$> Gen.element keptAt')
                higher <- forAll genSeverity
                let added = (view (List.init findings), view findings)
                    raise k (finding, Kept severity category)
                        | Just k == raised = (finding, Kept (max severity higher) category)
                    raise _ other = other
                    lifted = (view findings, view (zipWith raise [0 ..] findings))
                cover
                    5
                    "incomplete by an unsettled finding"
                    (unsettledIn (verdictOf (view findings)))
                for_ ([added | not (null findings)] <> [lifted]) $ \(before, after) ->
                    assert (verdictOf after `noLaxerThan` verdictOf before)

    describe "grouping in a pr-review" $ do
        it
            "links a file at a commit, its path encoded, its lines as GitHub anchors them"
            $ map
                (permalink (Url "https://github.com/o/r") headOf)
                [ InFile (path "docs/\252#1.md")
                , atLine limiter (line 3)
                , limiterAt 3 5
                ]
                `shouldBe` [ "https://github.com/o/r/blob/" <> sha <> "/docs/%C3%BC%231.md?plain=1"
                           , "https://github.com/o/r/blob/" <> sha <> "/src/limiter.ts?plain=1#L3"
                           , "https://github.com/o/r/blob/" <> sha <> "/src/limiter.ts?plain=1#L3-L5"
                           ]
        it "law: a permalink reads back as its location" $ hedgehog $ do
            location <-
                forAll
                    ( Gen.choice
                        [ InFile <$> genHostilePath
                        , AtLines <$> genHostilePath <*> (spanning <$> genAnyLine <*> genAnyLine)
                        ]
                    )
            let link = permalink (Url "https://github.com/o/r") headOf location
                (encoded, fragment) =
                    Text.breakOn
                        "?plain=1"
                        (Text.drop (Text.length ("https://github.com/o/r/blob/" <> sha <> "/")) link)
                lines' = Text.replace "-L" "-" (Text.drop (Text.length "?plain=1#L") fragment)
                file = parsePath (Text.pack (unEscapeString (Text.unpack encoded)))
            -- Not 'readLocation': a file named @x#L1@ spells the same as line 1 of @x@
            -- there, while a link's path and lines are apart.
            ( if Text.null lines'
                    then InFile <$> file
                    else AtLines <$> file <*> readLines lines'
                )
                === Just location
        it "law: posts the same comments whatever the findings' order" $ hedgehog $ do
            (hunks, view) <- forAll genRepeats
            shuffled <- forAll (Gen.shuffle view.findings)
            commentsIn (rendered hunks view {findings = shuffled})
                === commentsIn (rendered hunks view)
        it "law: keeps every place, listed or counted, all listed up to 20" $ hedgehog $ do
            (hunks, view) <- forAll genRepeats
            let places = map (placesIn . snd) (commentsIn (rendered hunks view))
                posted = [codeSpan (locationText kept.finding.location) | kept <- postedIn hunks view]
                listed = foldMap fst places
            cover 20 "a group of two or more" (any ((> 1) . length . fst) places)
            cover 3 "a group past 20 places" (any ((> 0) . snd) places)
            sum [length shownPlaces + more | (shownPlaces, more) <- places]
                === length posted
            if all ((== 0) . snd) places
                then sort listed === sort posted
                else assert (all (`elem` posted) listed)
        it "law: posts one comment per category and title, read back as its anchor" $
            hedgehog $ do
                (hunks, view) <- forAll genRepeats
                let comments = commentsIn (rendered hunks view)
                    keys =
                        [ (kind, titleKey finding.title)
                        | (_, body) <- comments
                        , Just (finding, _) <- [parseInline body]
                        , Just (_, kind, _) <- [parseHeader (Text.takeWhile (/= '\n') body)]
                        ]
                length keys === length comments
                Set.size (Set.fromList keys) === length keys
        it "law: a finding alone in its key posts the comment it would with no repeat" $
            hedgehog $ do
                (hunks, view) <- forAll genRepeats
                let singles =
                        [ (finding.id, body)
                        | (_, body) <- commentsIn (rendered hunks view)
                        , not ("**Found in " `Text.isInfixOf` body)
                        , Just (finding, _) <- [parseInline body]
                        ]
                    apart fid =
                        view
                            { findings =
                                [ if f.id == fid
                                    then (f, d)
                                    else (f {title = text (nonBlankText f.title <> " zq" <> Text.pack (show k))}, d)
                                | (k, (f, d)) <- zip [1 :: Int ..] view.findings
                                ]
                            }
                for_ singles $ \(fid, body) ->
                    assert (body `elem` map snd (commentsIn (rendered hunks (apart fid))))
        it "law: every comment fits the body limit, whatever the titles and paths" $
            hedgehog $ do
                (hunks, view) <- forAll genRepeats
                for_ (commentsIn (rendered hunks view)) $ \(_, body) ->
                    assert (bodyBytes body <= bodyLimit)
        -- Each place line holds its path twice, so 20 of these paths pass the body limit.
        it "lists no more places than fit, a long path's group within the body limit" $ do
            let long k = path (Text.replicate 800 "d/" <> "f" <> Text.pack (show k) <> ".ts")
                comments = commentsIn (placesReview long 30)
            map (bodyBytes . snd) comments `shouldSatisfy` all (<= bodyLimit)
            map (length . fst . placesIn . snd) comments `shouldSatisfy` \case
                [listed] -> listed > 0 && listed < 20
                _ -> False
        it "lists all of a group's 20 places" $
            map (placesIn . snd) (commentsIn (placesReview short 20))
                `shouldBe` [(map placeText [1 .. 20], 0)]
        it "lists 20 of a group's 21 places and counts the one more" $ do
            let bodies = map snd (commentsIn (placesReview short 21))
            map placesIn bodies `shouldBe` [(map placeText [1 .. 20], 1)]
            bodies
                `shouldSatisfy` all ("\n- and 1 more place, listed in the summary" `Text.isInfixOf`)

    describe "golden" $ do
        it "renders a pr-review's repeats as one comment listing both places" $
            goldenReview "review/pr-review-grouped.md" groupedHunks groupedView
        it "renders a clean review" $
            goldenReview "review/clean.md" Map.empty cleanView
        it "renders a review whose verdict is Changes needed" $
            goldenReview "review/changes-needed.md" limiterHunks changesNeededView
        it "renders a review whose verdict is Don't merge" $
            goldenReview "review/dont-merge.md" limiterHunks dontMergeView
        it "renders a review that falls short of a verdict" $
            goldenReview "review/incomplete.md" limiterHunks incompleteView
        it "renders a pr-review: the Proven findings inline, the rest only collapsed" $
            goldenReview "review/pr-review.md" limiterHunks prReviewView
        it
            "explains each pr-review verdict by the rule that gave it, then what the others need"
            $ golden "review/pr-review-why.md"
            $ Text.unlines
                [ Text.takeWhile (/= '\n') summary
                    <> "\n\n"
                    <> Text.strip (whySection summary)
                    <> "\n"
                | view <-
                    [ provenBlockerView
                    , provenMajorView
                    , provenBlockerView {findings = []}
                    , prReviewView
                    ]
                , let summary = (rendered limiterHunks view).summary
                ]
        it
            "pins only views the log builds: LowCoverage exactly when too few files were read"
            $ for_ [cleanView, changesNeededView, dontMergeView, incompleteView]
            $ \view ->
                [coverage | LowCoverage coverage <- view.shortfalls]
                    `shouldBe` [view.filesRead | not (enoughCoverage view.filesRead)]
  where
    goldenReview file hunks view = golden file (asFile (rendered hunks view))

{- | The review as the PR shows it: the bodies of all its 'reviewParts', in
order, and their comments. A view small enough posts one part.
-}
data Rendered = Rendered
    {summary :: Text, inline :: [InlineComment], fileLevel :: [FileComment]}

rendered :: Hunks -> ReviewView -> Rendered
rendered hunks view =
    Rendered
        { summary = Text.intercalate "\n\n" (map (markdownText . (.body)) parts)
        , inline = foldMap (.inline) parts
        , fileLevel = foldMap (.fileLevel) parts
        }
  where
    parts = toList (reviewParts hunks view)

{- | The summary, then each comment after an HTML comment naming its place,
as one file @vale-house@ lints.
-}
asFile :: Rendered -> Text
asFile review =
    Text.intercalate
        "\n"
        (summaryOf review : map onLines review.inline <> map onFile review.fileLevel)
  where
    onLines c =
        "\n<!-- inline comment on "
            <> pathText c.path
            <> ":"
            <> linesText c.lines
            <> " -->\n\n"
            <> markdownText c.body
    onFile c =
        "\n<!-- file comment on "
            <> pathText c.path
            <> " -->\n\n"
            <> markdownText c.body

summaryOf :: Rendered -> Text
summaryOf review = review.summary <> "\n"

-- | The body of a summary's collapsed "Why this verdict", or empty when it has none.
whySection :: Text -> Text
whySection =
    fst
        . Text.breakOn "</details>"
        . Text.drop (Text.length opening)
        . snd
        . Text.breakOn opening
  where
    opening = "<summary>Why this verdict</summary>"

-- | The summary and every comment's body.
bodiesOf :: Rendered -> [Text]
bodiesOf review =
    review.summary
        : map (markdownText . (.body)) review.inline
            <> map (markdownText . (.body)) review.fileLevel

-- | Each marker on a line of its own in a body.
markersIn :: Text -> [Marker]
markersIn = mapMaybe (parseMarker . Text.strip) . Text.lines

-- | The kept findings by id, each at the severity the lead kept it at.
keptAt ::
    [(Finding FindingId, Decision)] -> Map.Map FindingId (Finding FindingId)
keptAt findings = Map.fromList [(f.id, f {severity}) | (f, Kept severity _) <- findings]

-- | All a summary bullet of the round given shows of a finding.
shown :: Round -> Finding FindingId -> PostedBullet
shown posted f = PostedBullet f.id posted f.severity f.title f.location f.exposure

inlineWhy :: Text -> [Text]
inlineWhy why = Text.lines (inlineBodyOf resets {why = text why})

-- | The inline comment's body a Major on the limiter's hunk posts, or none.
inlineBodyOf :: Finding FindingId -> Text
inlineBodyOf finding = case (rendered limiterHunks (viewOf [(finding, Kept Major Other)])).inline of
    [comment] -> markdownText comment.body
    _ -> ""

-- * Markdown, as GitHub reads it

-- | The text GitHub shows: no HTML comment.
visibleText :: Text -> Text
visibleText body = case Text.breakOn "<!--" body of
    (before, "") -> before
    (before, opened) -> before <> visibleText (Text.drop 3 (snd (Text.breakOn "-->" opened)))

{- | Each line outside a code fence, or none when a fence is left open
(CommonMark 0.31.2 §4.5: a closing fence is at least as long as its opening).
-}
outsideFences :: Text -> Maybe [Text]
outsideFences = go Nothing . Text.lines
  where
    go open = \case
        [] -> maybe (Just []) (const Nothing) open
        l : rest -> case (open, fenceOf (Text.strip l)) of
            (Nothing, Just n) -> go (Just n) rest
            (Nothing, Nothing) -> (l :) <$> go Nothing rest
            (Just n, Just m) | m >= n -> go Nothing rest
            (Just n, _) -> go (Just n) rest
    fenceOf l
        | Text.length l >= 3 && Text.all (== '`') l = Just (Text.length l)
        | otherwise = Nothing

-- | A line without its code spans and backslash escapes (CommonMark 0.31.2 §2.4, §6.1).
withoutCode :: Text -> Text
withoutCode = Text.pack . go . Text.unpack
  where
    go = \case
        [] -> []
        '\\' : c : rest | c `elem` ("!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~" :: String) -> ' ' : go rest
        chars@('`' : _) ->
            let (ticks, rest) = span (== '`') chars
             in maybe (ticks <> go rest) go (closing (length ticks) rest)
        c : rest -> c : go rest
    closing n chars = case break (== '`') chars of
        (_, []) -> Nothing
        (_, rest) ->
            let (ticks, after) = span (== '`') rest
             in if length ticks == n then Just after else closing n after

{- | Each at sign GitHub may link as a mention, with what follows it. It knows
nothing of how the render escapes, and errs towards live: it exempts no code
span, fence nor URL; it decodes every character reference once, as Markdown
does (CommonMark 0.31.2 §2.5); and it skips, after the at sign, whatever may
vanish as GitHub renders: a backslash, emphasis, a bracket or a whole tag. A
name character then makes the mention live.
-}
liveMentions :: Text -> [Text]
liveMentions body =
    [ Text.pack (take 12 at)
    | at@(sign : after) <- List.tails (references (Text.unpack (visibleText body)))
    , sign `elem` ['@', '＠', '﹫']
    , namedAfter after
    ]
  where
    namedAfter = \case
        c : _ | isAscii c && isAlphaNum c -> True
        '<' : rest -> namedAfter rest || namedAfter (drop 1 (dropWhile (/= '>') rest))
        c : rest | c `elem` ("\\*_~`[]()>!/" :: String) -> namedAfter rest
        _ -> False

-- | Each character reference decoded, numeric or named, its @;@ optional.
references :: String -> String
references = \case
    [] -> []
    '&' : '#' : x : rest
        | x `elem` ['x', 'X']
        , (digits@(_ : _), after) <- span isHexDigit rest
        , [(n, "")] <- readHex digits ->
            codePoint n : references (semi after)
    '&' : '#' : rest
        | (digits@(_ : _), after) <- span isDigit rest
        , [(n, "")] <- readDec digits ->
            codePoint n : references (semi after)
    '&' : rest
        | (name@(_ : _), after) <- span isAlpha rest
        , Just c <- lookup name named ->
            c : references (semi after)
    c : rest -> c : references rest
  where
    semi = \case
        ';' : after -> after
        after -> after
    named = [("commat", '@'), ("amp", '&'), ("lt", '<'), ("gt", '>'), ("quot", '"')]
    codePoint :: Integer -> Char
    codePoint n = toEnum (fromInteger (min 0x10FFFF n))

-- | Every fence closed, and every collapsed block and comment outside code closed in order.
balanced :: Text -> Bool
balanced body = case outsideFences body of
    Nothing -> False
    Just lines' -> nests (foldMap (tokens . withoutCode) lines')
  where
    tokens l = case mapMaybe (\t -> (,t) <$> firstAt t l) ["<details>", "</details>", "<!--", "-->"] of
        [] -> []
        found -> let (at, t) = minimum found in t : tokens (Text.drop (at + Text.length t) l)
    firstAt t l = case Text.breakOn t l of
        (_, "") -> Nothing
        (before, _) -> Just (Text.length before)
    nests = go (0 :: Int) False
      where
        go depth inComment = \case
            [] -> depth == 0 && not inComment
            "<!--" : rest -> not inComment && go depth True rest
            "-->" : rest -> inComment && go depth False rest
            _ : rest | inComment -> go depth inComment rest
            "<details>" : rest -> go (depth + 1) False rest
            "</details>" : rest -> depth > 0 && go (depth - 1) False rest
            _ : rest -> go depth inComment rest

-- | Every line the hunks hold, from 1: a hunk of count 0 holds none.
hunkLines :: [Hunk] -> [Natural]
hunkLines fileHunks =
    [n | h <- fileHunks, n <- takeWhile (< h.start + h.count) [max 1 h.start ..]]

{- | A CommonMark code span's content (0.31.2 §6.1), when the text is one
whole span: the opening backtick run, then content with no run of that
length, then the closing run; one space stripped from each side when both
are spaces and the content is not all spaces.
-}
codeSpanContent :: Text -> Maybe Text
codeSpanContent spanText = do
    let (fence, rest) = Text.span (== '`') spanText
    guard (not (Text.null fence) && Text.takeWhileEnd (== '`') rest == fence)
    inner <- Text.stripSuffix fence rest
    guard (not (Text.null inner))
    guard (fence `notElem` filter ("`" `Text.isPrefixOf`) (Text.group inner))
    pure $
        if " " `Text.isPrefixOf` inner
            && " " `Text.isSuffixOf` inner
            && Text.any (/= ' ') inner
            then Text.drop 1 (Text.dropEnd 1 inner)
            else inner

-- | Each comment's place and body, sorted: what a reader sees, whatever the order posted.
commentsIn :: Rendered -> [(Text, Text)]
commentsIn review =
    sort
        ( [ (pathText c.path <> ":" <> linesText c.lines, markdownText c.body)
          | c <- review.inline
          ]
            <> [(pathText c.path, markdownText c.body) | c <- review.fileLevel]
        )

{- | A comment's places: each listed one's link text, and how many more it
counts. A single finding's comment lists its own location alone.
-}
placesIn :: Text -> ([Text], Int)
placesIn body = case filter ("**Found in " `Text.isPrefixOf`) (Text.splitOn "\n\n" body) of
    block : _ ->
        let items = drop 1 (Text.lines block)
         in ( [ Text.drop 3 (fst (Text.breakOn "](" item))
              | item <- items
              , "- [" `Text.isPrefixOf` item
              ]
            , sum
                [ n
                | item <- items
                , Just rest <- [Text.stripPrefix "- and " item]
                , (n, _) : _ <- [reads (Text.unpack rest)]
                ]
            )
    [] ->
        ( maybe
            []
            (\(finding, _) -> [codeSpan (locationText finding.location)])
            (parseInline body)
        , 0
        )

-- | The kept findings that post a comment, inline or on a file.
postedIn :: Hunks -> ReviewView -> [Kept]
postedIn hunks view =
    [ kept
    | (f, Kept severity category) <- view.findings
    , let kept = keptFinding view f severity category
    , Posts placed <- [placement hunks view.round kept]
    , case placed of
        Inline _ _ -> True
        FileLevel _ -> True
        Summary -> False
    ]

-- | The commit 'viewWith' reviews.
headOf :: Sha
sha :: Text
(headOf, sha) = (Sha hex, hex)
  where
    hex = "9f8e7d6c5b4a39281706f5e4d3c2b1a098765432"

genAnyLine :: Gen Line
genAnyLine = line <$> Gen.integral (Range.linear 1 40)

{- | A pr-review whose findings, mostly Proven, reuse two titles in case and
space variants, now and then any title, on a few files: groups of repeats,
now and then one past 20 places, some in the summary alone.
-}
genRepeats :: Gen (Hunks, ReviewView)
genRepeats = do
    current <- round' <$> Gen.integral (Range.linear 1 2)
    paths <- Gen.list (Range.linear 1 3) genHostilePath
    hunks <-
        Map.fromList
            <$> traverse (\p -> (p,) . pure . Hunk 1 <$> Gen.integral (Range.linear 0 40)) paths
    -- Now and then one group past 20: one title and category, all posted.
    past20 <- Gen.frequency [(4, pure False), (1, pure True)]
    raw <-
        if past20
            then
                Gen.list
                    (Range.linear 21 26)
                    (genRepeat ["The limit resets."] [Bug Confirmed] 0 paths)
            else
                Gen.list
                    (Range.linear 0 8)
                    (genRepeat titles [Bug Confirmed, Bug Potential, Design] 1 (docs : paths))
    findings <-
        traverse
            ( \(k, (finding, decision, verification)) -> do
                raised <-
                    if past20
                        then pure current
                        else round' <$> Gen.integral (Range.linear 1 (roundNumber current))
                pure
                    ( (finding {id = FindingId raised (LaneId TestsLane) (no k)}, decision)
                    , verification
                    )
            )
            (zip [1 ..] raw)
    pure
        ( hunks
        , (viewWith current (map fst findings))
            { flow = PrReview
            , verifications = Map.fromList [(f.id, v) | ((f, _), v) <- findings]
            }
        )
  where
    titles = ["The limit resets.", "Bursts pass the limit."]
    -- The weight of any title and of an Unproven verdict, against 5.
    genRepeat bases categories rare places = do
        title <-
            Gen.frequency [(5, Gen.element bases >>= respelled), (rare, genReviewText)]
        category <- Gen.element categories
        triaged <- genSeverity
        at <- Gen.element places
        n <- Gen.integral (Range.linear 1 45)
        verification <-
            Gen.frequency
                [
                    ( 5
                    , (\severity -> Proven severity (quoted (pathText at) n "x") Nothing FixKept)
                        <$> genSeverity
                    )
                , (rare, pure (Unproven (reason "No path shown.")))
                ]
        finding <- genFinding (pure (findingId "1.tests.1")) (pure (atLine at (line n)))
        pure (finding {title}, Kept triaged category, verification)
    respelled raw =
        text
            <$> Gen.element [raw, Text.toUpper raw, "  " <> raw, Text.replace " " "   " raw]

{- | Two Proven Bugs whose titles differ in case and space alone, on a
@__init__@ file and a path with a star: one comment, both places.
-}
groupedView :: ReviewView
groupedView =
    repeatsView
        [ repeatAt (path "src/__init__.py") 3 1 "The limit resets."
        , repeatAt (path "src/a*b.py") 7 2 "the  LIMIT resets."
        ]

groupedHunks :: Hunks
groupedHunks =
    Map.fromList
        [(path "src/__init__.py", [Hunk 1 20]), (path "src/a*b.py", [Hunk 1 20])]

-- | A pr-review of these findings, each Proven a Major on its own line.
repeatsView :: [(Finding FindingId, Decision)] -> ReviewView
repeatsView findings =
    (viewWith (round' 1) findings)
        { flow = PrReview
        , verifications =
            Map.fromList
                [ (f.id, Proven Major (quoted (pathText at) n "x") Nothing FixKept)
                | (f, _) <- findings
                , AtLines at lines' <- [f.location]
                , let n = lineNumber (linesStart lines')
                ]
        }

{- | A pr-review of one title's Major Bugs at line 1 of the first @n@ paths
of @at@, each in the diff: one group of @n@ places.
-}
placesReview :: (Natural -> Path) -> Natural -> Rendered
placesReview at n =
    rendered
        (Map.fromList [(at k, [Hunk 1 5]) | k <- [1 .. n]])
        (repeatsView [repeatAt (at k) 1 k "The limit resets." | k <- [1 .. n]])

-- | A short path, numbered so the paths sort in their numbers' order.
short :: Natural -> Path
short k = path ("src/f" <> Text.justifyRight 2 '0' (Text.pack (show k)) <> ".ts")

-- | The link text 'placesIn' reads for line 1 of a 'short' path.
placeText :: Natural -> Text
placeText k = codeSpan (locationText (atLine (short k) (line 1)))

-- | A Major Bug of this title on a line, numbered @1.tests.k@.
repeatAt :: Path -> Natural -> Natural -> Text -> (Finding FindingId, Decision)
repeatAt at n k title =
    ( resets
        { id = FindingId (round' 1) (LaneId TestsLane) (no k)
        , location = atLine at (line n)
        , title = text title
        , exposure = Stated Exposed
        }
    , Kept Major (Bug Confirmed)
    )

-- * Generators

{- | A round, its hunks over a few files, and findings on lines near them, so
some land inside a hunk and some beside one. Each finding has its own id,
and text and paths that try to break out of where they are posted.
-}
genReview :: Gen (Round, Hunks, [(Finding FindingId, Decision)])
genReview = do
    current <- genRound
    paths <- Gen.list (Range.linear 1 3) genHostilePath
    hunks <-
        Map.fromList
            <$> traverse (\p -> (p,) <$> Gen.list (Range.linear 0 3) genHunk) paths
    raw <-
        Gen.list
            (Range.linear 0 10)
            ((,) <$> genFinding (pure placeholderId) (genNear paths hunks) <*> genDecision)
    findings <- traverse (identify current) (zip [1 ..] raw)
    pure (current, hunks, findings)
  where
    placeholderId = findingId "1.blockers.1"
    genHunk = Hunk <$> Gen.integral (Range.linear 0 30) <*> Gen.integral (Range.linear 0 8)
    genNear paths hunks =
        Gen.choice
            ( [ InFile <$> Gen.element paths
              , atLine <$> Gen.element paths <*> genLine'
              , AtLines <$> Gen.element paths <*> (spanning <$> genLine' <*> genLine')
              ]
                <> [ (\(file, n) -> atLine file (line n)) <$> Gen.element spots
                   | let spots = [(file, n) | (file, fileHunks) <- Map.toList hunks, n <- hunkLines fileHunks]
                   , not (null spots)
                   ]
            )
    genLine' = line <$> Gen.integral (Range.linear 1 40)

-- | A file's hunks, at least one holding a line, as git starts such a hunk at line 1 or later.
genHoldingHunks :: Gen [Hunk]
genHoldingHunks = do
    holding <- genHoldingHunk
    others <-
        Gen.list (Range.linear 0 2) (Gen.choice [genHoldingHunk, genLinelessHunk])
    Gen.shuffle (holding : others)
  where
    genHoldingHunk =
        Hunk <$> Gen.integral (Range.linear 1 30) <*> Gen.integral (Range.linear 1 8)

-- | A file's hunks, none holding a line.
genLinelessHunks :: Gen [Hunk]
genLinelessHunks = Gen.list (Range.linear 0 2) genLinelessHunk

genLinelessHunk :: Gen Hunk
genLinelessHunk = (`Hunk` 0) <$> Gen.integral (Range.linear 0 30)

-- | A line or a range near the lines 'genHoldingHunks' covers.
genNearLines :: Gen Lines
genNearLines = Gen.choice [oneLine <$> genAnyLine, spanning <$> genAnyLine <*> genAnyLine]

genPlaceIn :: Path -> Gen Location
genPlaceIn file = Gen.choice [pure (InFile file), AtLines file <$> genNearLines]

{- | Gives a finding number @k@, raised by a drawn reviewer in a round up to
@current@. Distinct numbers give distinct ids.
-}
identify ::
    Round ->
    (Natural, (Finding FindingId, Decision)) ->
    Gen (Finding FindingId, Decision)
identify current (k, (finding, decision)) = do
    raised <- round' <$> Gen.integral (Range.linear 1 (roundNumber current))
    reviewer <- genReviewerId
    pure (finding {id = FindingId raised reviewer (no k)}, decision)

{- | 'genReview' as a view, with hostile model-written text in every other
place a body shows it: the assessment, a requirement's why, a discard's note
and reason, a concern, a deferral's why and a model's name.
-}
genHostileView :: Gen (Hunks, ReviewView)
genHostileView = do
    (current, hunks, findings) <- genReview
    assessment <- Gen.maybe genReviewText
    why <- Gen.maybe genReviewText
    concerns <- Gen.list (Range.linear 0 3) ((,) <$> genConcern <*> genDiscard)
    deferral <- genReviewText
    models <- Gen.nonEmpty (Range.linear 1 3) (Gen.maybe genReviewText)
    let base = viewWith current findings
    pure
        ( hunks
        , base
            { assessment
            , requirements = Map.singleton (rid "R1") (NotMet, why)
            , discardedConcerns = concerns
            , skipped = [(docs, Deferred deferral)]
            , ran =
                base.ran
                    { spent = Map.singleton Reviewers (Spent models Nothing)
                    }
            }
        )
  where
    genConcern =
        Concern
            <$> ( (:|)
                    <$> item
                    <*> Gen.list (Range.linear 0 2) item
                )
    item =
        Text.intercalate "\n" . map nonBlankText
            <$> Gen.list (Range.linear 1 3) genReviewText

-- | One spender's spawns, their models and tokens known or not.
genSpent :: Gen Spent
genSpent =
    Spent
        <$> Gen.nonEmpty
            (Range.linear 1 3)
            (Gen.maybe (Gen.element [text "opus", text "haiku"]))
        <*> knownOrNot (Tokens <$> count <*> knownOrNot count <*> count)
  where
    -- 'Gen.maybe' gives a 'Nothing' too rarely to cover a side without tokens.
    knownOrNot known = Gen.choice [pure Nothing, Just <$> known]
    count = Gen.integral (Range.linear 0 1000)

-- | A path a reviewer may cite: some parts end a comment, encode a byte or look like an anchor.
genHostilePath :: Gen Path
genHostilePath = do
    parts <-
        Gen.list
            (Range.linear 1 3)
            ( Gen.choice
                [ Gen.text (Range.linear 1 8) Gen.alphaNum
                , Gen.element ["a-->b", "%20", "ü.ts", "x#L1", "@team", "[1]"]
                ]
            )
    maybe
        (error "a hostile path holds no space, colon, backtick nor <")
        pure
        (parsePath (Text.intercalate "/" parts))

-- | A review big enough, often, to cross the body limit.
genBigView :: Gen ReviewView
genBigView = do
    raw <-
        Gen.list
            (Range.constant 0 400)
            ( (,)
                <$> ( genFindingUpTo
                        80
                        (pure (findingId "1.blockers.1"))
                        (Gen.element [atLine limiter (line 42), InFile apiTest])
                        >>= huge
                    )
                <*> genDecision
            )
    concerns <- Gen.list (Range.linear 0 20) ((,) <$> genConcern <*> genDiscard)
    assessment <- Gen.maybe (genReviewTextUpTo 200)
    pure
        ( viewOf
            [ (f {id = FindingId (round' 2) (LaneId TestsLane) (no k)}, d)
            | (k, (f, d)) <- zip [1 ..] raw
            ]
        )
            { assessment
            , discardedConcerns = concerns
            }
  where
    -- Now and then a why past the text cap, so the cap shows.
    huge f =
        Gen.frequency
            [ (19, pure f)
            , (1, pure f {why = text (Text.replicate 400 "The counter lives in memory. ")})
            ]
    genConcern =
        fmap Concern $
            (:|)
                <$> concernItem
                <*> Gen.list (Range.linear 0 3) concernItem
    concernItem =
        Text.intercalate "\n"
            <$> Gen.list
                (Range.linear 1 4)
                ( Gen.choice
                    [ Gen.text (Range.linear 0 80) Gen.unicode
                    , Gen.element ["```", "`````", "</details>", "<!--", "-->"]
                    ]
                )

{- | A limit that holds what stays and leaves room for an empty later part
with one short item: the floor below which no fitting can hold.
-}
genLimit :: [Part] -> Gen Int
genLimit parts =
    (bodyBytes (partsText [p | p@(Stays _) <- parts]) +)
        <$> Gen.int (Range.linear 400 1500)

genParts :: Gen [Part]
genParts = genPartsWith genShortText (Range.linear 0 8) (Range.linear 0 12)

-- | Parts with item texts so generated, so many in each section, so many comments to each item.
genPartsWith :: Gen Text -> Range.Range Int -> Range.Range Int -> Gen [Part]
genPartsWith genItemText itemsPerSection commentsPerItem =
    Gen.list
        (Range.linear 0 6)
        ( Gen.choice
            [ Stays <$> genShortText
            , Section
                <$> Gen.choice [Open <$> genShortText, Collapsed <$> genShortText]
                -- Proven first in a section, as the summary sorts its findings.
                <*> (List.sortOn (.priority) <$> Gen.list itemsPerSection genItem)
            ]
        )
  where
    genItem =
        Item
            <$> genItemText
            <*> Gen.list commentsPerItem (pure aComment)
            <*> Gen.frequency [(1, pure ProvenFinding), (3, pure InSummaryOrder)]
    aComment = case (rendered limiterHunks (viewOf [(resets, Kept Major Other)])).inline of
        comment : _ -> OnLines comment
        [] -> error "genParts: the fixture posts one inline comment"

genShortText :: Gen Text
genShortText = Gen.text (Range.linear 1 40) Gen.unicode

-- | Mostly short, now and then far past any limit 'genLimit' gives.
genLongText :: Gen Text
genLongText =
    Gen.frequency
        [(6, genShortText), (1, Gen.text (Range.linear 100 4000) Gen.alphaNum)]

itemsOf :: [Part] -> [Item]
itemsOf part = concat [items | Section _ items <- part]

-- | The items in the order 'fitParts' places them: proven first, else in order.
fillOrder :: [Part] -> [Item]
fillOrder = List.sortOn (.priority) . itemsOf

{- | The item 'fitParts' placed first in a part, proven before the rest, and
the position of its section among the sections.
-}
firstItem :: [Part] -> Maybe (Int, Item)
firstItem part =
    case List.sortOn
        ((.priority) . snd)
        [ (at, item)
        | (at, items) <- zip [0 ..] [items | Section _ items <- part]
        , item <- take 1 items
        ] of
        found : _ -> Just found
        [] -> Nothing

-- | The part with the item added last to its section at that position.
addAt :: Int -> Item -> [Part] -> [Part]
addAt at item = snd . List.mapAccumL add 0
  where
    add k = \case
        Section fold items -> (k + 1, Section fold (items <> [item | k == at]))
        stays -> (k, stays)

-- * Fixtures

viewOf :: [(Finding FindingId, Decision)] -> ReviewView
viewOf = viewWith (round' 2)

-- | A view of no finding whose run's facts are changed so.
ranWith :: (RunFacts -> RunFacts) -> ReviewView
ranWith change = (viewOf []) {ran = change (viewOf []).ran}

-- | The run's facts with these tokens alone known, each spender's spawns kept.
tokensOnly :: Map Spender Tokens -> RunFacts -> RunFacts
tokensOnly known facts =
    facts
        { spent =
            Map.mapWithKey
                (\spender spent -> spent {tokens = Map.lookup spender known})
                facts.spent
        }

viewWith :: Round -> [(Finding FindingId, Decision)] -> ReviewView
viewWith current findings =
    ReviewView
        { flow = Review
        , round = current
        , pr = prUrl
        , headSha = Just headOf
        , fuel = Max
        , ran =
            RunFacts
                { spent =
                    Map.fromList
                        [
                            ( Reviewers
                            , Spent
                                (opus :| [sonnet, sonnet, opus, Nothing])
                                (Just Tokens {input = 182400, cached = Just 150000, output = 9310})
                            )
                        ,
                            ( Skeptic
                            , Spent
                                (opus :| [])
                                (Just Tokens {input = 30000, cached = Nothing, output = 1200})
                            )
                        ,
                            ( Verifiers
                            , Spent
                                (sonnet :| [sonnet])
                                (Just Tokens {input = 52000, cached = Just 40000, output = 2100})
                            )
                        ]
                , wallTime = 754
                }
        , assessment = Just (text "This PR adds rate limiting to the API.")
        , findings
        , discardedConcerns = []
        , requirements = Map.empty
        , checked =
            Map.fromList
                [ (LaneId lane', Set.fromList [limiter, apiTest])
                | lane' <- [minBound .. maxBound]
                ]
        , uncovered = Map.empty
        , toCover = Set.fromList [limiter, apiTest]
        , skipped = []
        , filesRead = Coverage {read = 2, total = 2}
        , shortfalls = []
        , verifications = Map.empty
        , standings = Map.empty
        , testMarks = Map.empty
        }
  where
    opus = Just (text "claude-opus-4-5")
    sonnet = Just (text "claude-sonnet-4-5")

limiter, apiTest, docs :: Path
limiter = path "src/limiter.ts"
apiTest = path "src/api.test.ts"
docs = path "docs/guide.md"

-- | Lines of the limiter, from one to the other.
limiterAt :: Natural -> Natural -> Location
limiterAt from to = AtLines limiter (spanning (line from) (line to))

limiterHunks :: Hunks
limiterHunks = Map.fromList [(limiter, [Hunk 30 20]), (apiTest, [Hunk 1 40])]

-- | 200 kept minors with long titles: more than one body holds.
manyMinors :: [(Finding FindingId, Decision)]
manyMinors =
    [ ( resets
            { id = FindingId (round' 2) (LaneId TestsLane) (no k)
            , title = text (Text.replicate 50 "The limit resets. ")
            }
      , Kept Minor Other
      )
    | k <- [1 .. 200]
    ]

-- | 'resets' kept at the triaged severity, and Proven at the other, quoting line 42.
provenAt :: Severity -> Severity -> ReviewView
provenAt triaged proven =
    (viewOf [(resets, Kept triaged Other)])
        { verifications =
            Map.singleton
                resets.id
                (Proven proven resetQuote (Just (Reach (atLine limiter (line 42) :| []))) FixKept)
        }

disproven :: Verification
disproven = Disproven (reason "The limit holds across restarts.") resetQuote

-- | One verdict of each case.
anyVerdict :: [Verification]
anyVerdict =
    [ Proven Minor resetQuote Nothing FixKept
    , Unproven (reason "No test shows it.")
    , disproven
    ]

-- | The funnel's counts as the summary prints them: raised, kept and each bucket's; none unless one funnel shows.
funnelCounts :: Text -> Maybe (Int, Int, [Int])
funnelCounts summary =
    case [ rest | l <- Text.lines summary, Just rest <- [Text.stripPrefix "This round: " l]
         ] of
        [funnel] -> case Text.splitOn " → " funnel of
            raised : kept : buckets ->
                (,,)
                    <$> countOf raised
                    <*> countOf kept
                    <*> traverse countOf (foldMap dotted buckets)
            _ -> Nothing
        _ -> Nothing

-- | The items of a @ · @ list, none in an empty one.
dotted :: Text -> [Text]
dotted = filter (not . Text.null) . Text.splitOn " · "

-- | The count a text opens with, as in @3 proven@.
countOf :: Text -> Maybe Int
countOf counted = case Text.words counted of
    word : _ | [(n, "")] <- readDec (Text.unpack word) -> Just n
    _ -> Nothing

resetQuote :: Evidence
resetQuote = quoted "src/limiter.ts" 42 "reset()"

resets :: Finding FindingId
resets =
    Finding
        { id = findingId "2.regressions.1"
        , location = atLine limiter (line 42)
        , severity = Major
        , title = text "The limit resets when the server restarts."
        , why =
            text
                "The counter lives in memory. After a deploy, every client gets a fresh quota."
        , fix = text "Keep the counter in Redis."
        , exposure = Unstated
        }

nit :: Natural -> (Finding FindingId, Decision)
nit k =
    ( Finding
        { id = FindingId (round' 2) (LaneId HouseRulesLane) (no k)
        , location = atLine limiter (line k)
        , severity = Nit
        , title = text "A short name reads better spelled out."
        , why = text "The house rules ask for full words."
        , fix = text "Spell the name out."
        , exposure = Unstated
        }
    , Kept Nit Other
    )

-- | A Minor of this round on the line given.
minorAt :: Natural -> (Finding FindingId, Decision)
minorAt k =
    ( resets
        { id = FindingId (round' 2) (LaneId TestsLane) (no k)
        , location = atLine limiter (line k)
        , severity = Minor
        }
    , Kept Minor Tests
    )

{- | Round 2: three Minors kept, one discarded, and one kept from round 1,
which no funnel of round 2 counts.
-}
funnelFindings :: [(Finding FindingId, Decision)]
funnelFindings =
    [ minorAt 1
    , minorAt 2
    , minorAt 3
    , (fst (minorAt 4), Dropped (Discarded (Discard OutsideDiff Nothing)))
    , (resets {id = findingId "1.regressions.1"}, Kept Major Other)
    ]

-- | The first Minor of 'funnelFindings' proven, the second and round 1's Major disproven, the third unchecked.
funnelVerdicts :: Map.Map FindingId Verification
funnelVerdicts =
    Map.fromList
        [ ((fst (minorAt 1)).id, Proven Minor resetQuote Nothing FixKept)
        , ((fst (minorAt 2)).id, disproven)
        , (findingId "1.regressions.1", disproven)
        ]

-- | Round 3: the earlier findings are fixed, the one new finding is dropped, and one verdict has no reason.
cleanView :: ReviewView
cleanView =
    (viewWith (round' 3) findings)
        { requirements =
            Map.fromList
                [ (rid "R1", (Met, Just (text "Each client gets its own limit.")))
                , (rid "R2", (Met, Nothing))
                ]
        }
  where
    findings =
        [ (resets, Dropped Fixed)
        , (testGap {id = findingId "2.tests.1"}, Dropped Fixed)
        ,
            ( Finding
                { id = findingId "3.blockers.1"
                , location = atLine limiter (line 18)
                , severity = Major
                , title = text "The key may hold a user name."
                , why = text "A user name in a cache key leaks to the logs."
                , fix = text "Hash the key."
                , exposure = Unstated
                }
            , Dropped
                ( Discarded
                    (Discard (Disputed (text "the limit is per process by design")) Nothing)
                )
            )
        ]

{- | Round 2: a Major bug inline, a still open Minor and a Nit off the hunks,
two files out of the plan and a concern discarded.
-}
changesNeededView :: ReviewView
changesNeededView =
    (viewWith (round' 2) findings)
        { assessment =
            Just
                ( text
                    "This PR adds rate limiting to the API. One problem: the limit resets when the server restarts."
                )
        , checked =
            Map.fromList
                [ (LaneId lane', Set.fromList (limiter : apiTest : routes))
                | lane' <- [minBound .. maxBound]
                ]
        , -- A deferred file is out of the plan, not of the files to cover
          -- ('toCover'). Nine of ten read is enough for a verdict.
          toCover = Set.fromList (limiter : apiTest : docs : routes)
        , filesRead = Coverage {read = 9, total = 10}
        , skipped =
            [ (path "package-lock.json", Filtered Generated)
            , (docs, Deferred (text "prose only <!-- no code"))
            ]
        , requirements =
            Map.fromList
                [ (rid "R1", (Met, Just (text "Each client gets its own limit.")))
                , (rid "R2", (NotMet, Just (text "The limit resets on restart.")))
                ]
        , discardedConcerns =
            [
                ( Concern ("Unread under `## Findings`: the limiter is `fine`" :| [])
                , Discard OutsideDiff (Just (text "about the old limiter"))
                )
            ]
        }
  where
    routes = [path ("src/routes/" <> Text.pack (show n) <> ".ts") | n <- [1 .. 7 :: Int]]
    findings =
        [ (resets, Kept Major (Bug Confirmed))
        , (testGap, Kept Minor Tests)
        ,
            ( Finding
                { id = findingId "2.house-rules.1"
                , location = atLine limiter (line 12)
                , severity = Nit
                , title = text "`cnt` reads better as `count`."
                , why = text "The house rules ask for full words."
                , fix = text "Rename `cnt` to `count`."
                , exposure = Unstated
                }
            , Kept Nit Design
            )
        ,
            ( resets {id = findingId "2.blockers.1", severity = Blocker}
            , Dropped (Discarded (Discard (Duplicate (findingId "2.regressions.1")) Nothing))
            )
        , (resets {id = findingId "1.scream.1", location = InFile limiter}, Dropped Fixed)
        ,
            ( resets {id = findingId "1.data-model.1", location = InFile limiter}
            , Dropped Refuted
            )
        ]

{- | Round 1: no plan, a failed lane, an unsettled group and too few files
read, with a Major kept inline.
-}
incompleteView :: ReviewView
incompleteView =
    ( viewWith
        (round' 1)
        [(resets {id = findingId "1.regressions.1"}, Kept Major Other)]
    )
        { assessment =
            Just (text "The limiter resets on restart; the review read too little.")
        , filesRead = Coverage {read = 2, total = 5}
        , uncovered =
            Map.singleton
                (LaneId BlockersLane)
                (Set.fromList [docs, path "src/store.ts", path "src/server.ts"])
        , toCover =
            Set.fromList [limiter, apiTest, docs, path "src/store.ts", path "src/server.ts"]
        , shortfalls =
            [ NoPlan
            , SlotFailed (Slot (LaneId BlockersLane) WholeDiff)
            , SlotFailed (Slot (LaneId BlockersLane) (Planned seamsShard))
            , SlotUnsettled (Slot (GroupId 1) WholeDiff)
            , LowCoverage (Coverage {read = 2, total = 5})
            ]
        }

{- | Round 1 of a pr-review: a Proven Blocker inline, a Proven Security
Blocker in a test file capped at Minor, and an Unproven, a Disproven and an
unchecked Major, each only in the collapsed list.
-}
prReviewView :: ReviewView
prReviewView =
    (viewWith (round' 1) findings)
        { flow = PrReview
        , verifications =
            Map.fromList
                [
                    ( findingId "1.blockers.1"
                    , Proven Blocker (quoted "src/limiter.ts" 36 "free") reach FixKept
                    )
                ,
                    ( findingId "1.blockers.2"
                    , Proven Blocker (quoted "src/api.test.ts" 10 "sk_live") reach FixKept
                    )
                , (findingId "1.regressions.1", Unproven (reason "No caller passes a window."))
                , (findingId "1.regressions.2", disproven)
                ,
                    ( findingId "1.regressions.4"
                    , Proven
                        Minor
                        (quoted "src/limiter.ts" 38 "key ??")
                        (Just (Reach (atLine limiter (line 31) :| [atLine limiter (line 38)])))
                        FixKept
                    )
                , (findingId "1.regressions.5", Unproven (reason "No caller sends a blank id."))
                ]
        , standings = Map.singleton (findingId "1.regressions.3") Settled
        }
  where
    reach = Just (Reach (limiterAt 35 37 :| []))
    findings =
        [
            ( exposedAt
                "1.blockers.1"
                (limiterAt 35 37)
                "The check compares the count with the wrong limit."
            , Kept Blocker (Bug Confirmed)
            )
        , (testSecret, Kept Blocker (Security Confirmed Nothing))
        ,
            ( exposedAt
                "1.regressions.1"
                (atLine limiter (line 40))
                "The window never slides."
            , Kept Major (Bug Potential)
            )
        ,
            ( exposedAt
                "1.regressions.2"
                (atLine limiter (line 42))
                "The limit is read twice."
            , Kept Major (Bug Potential)
            )
        ,
            ( exposedAt "1.regressions.3" (atLine limiter (line 44)) "Bursts pass the limit."
            , Kept Major (Bug Potential)
            )
        ,
            ( provenPotential
            , Kept Minor (Bug Potential)
            )
        ,
            ( exposedAt
                "1.regressions.5"
                (atLine limiter (line 33))
                "A blank id skips the limit."
            , Kept Minor (Bug Potential)
            )
        ]

-- | 'prReviewView' with its Proven Blocker in production code alone: no cap binds.
provenBlockerView :: ReviewView
provenBlockerView = prReviewView {findings = take 1 prReviewView.findings}

-- | A pr-review of 'prReviewView''s window Major alone, Proven a Major in production code: no cap binds.
provenMajorView :: ReviewView
provenMajorView =
    ( viewWith
        (round' 1)
        [
            ( exposedAt window (atLine limiter (line 40)) "The window never slides."
            , Kept Major (Bug Potential)
            )
        ]
    )
        { flow = PrReview
        , verifications =
            Map.singleton
                (findingId window)
                ( Proven
                    Major
                    (quoted "src/limiter.ts" 40 "window")
                    (Just (Reach (atLine limiter (line 40) :| [])))
                    FixKept
                )
        }
  where
    window = "1.regressions.1"

{- | A pr-review of one Major Design finding in production code, its
exposure unstated, that no verifier settled.
-}
unsettledMajorView :: ReviewView
unsettledMajorView =
    ( viewWith
        (round' 1)
        [(resets {id = unsettled, exposure = Unstated}, Kept Major Design)]
    )
        { flow = PrReview
        , standings = Map.singleton unsettled Settled
        }
  where
    unsettled = findingId "1.regressions.1"

-- | One requirement, not met.
notMet :: Map RequirementId (Judgement, Maybe NonBlank)
notMet = Map.singleton (rid "R1") (NotMet, Nothing)

-- | Whether a verdict is missing for an unsettled finding.
unsettledIn :: Verdict -> Bool
unsettledIn = \case
    Incomplete missed -> not (null [() | UnsettledFindings _ <- toList missed])
    Judged _ -> False

{- | Whether a verdict is at least as far from mergeable as another: none at
all is farthest, as no data lets the author merge.
-}
noLaxerThan :: Verdict -> Verdict -> Bool
noLaxerThan after before = case (after, before) of
    (Incomplete _, _) -> True
    (Judged _, Incomplete _) -> False
    (Judged now, Judged was) -> now >= was

-- | A view of 'testSecret' alone, Proven a Blocker, in this flow.
testSecretView :: ReviewedFlow -> ReviewView
testSecretView flow =
    (viewWith (round' 1) [(testSecret, Kept Blocker (Security Confirmed Nothing))])
        { flow
        , verifications =
            Map.singleton
                testSecret.id
                ( Proven
                    Blocker
                    (quoted "src/api.test.ts" 10 "sk_live")
                    (Just (Reach (atLine apiTest (line 10) :| [])))
                    FixKept
                )
        }

-- | A live key in a test file, stated exposed: every location is test code.
testSecret :: Finding FindingId
testSecret =
    exposedAt
        "1.blockers.2"
        (atLine apiTest (line 10))
        "A live API key is committed."

-- | 'prReviewView''s Proven Potential finding, its why opening with its reviewer's proof word.
provenPotential :: Finding FindingId
provenPotential =
    ( exposedAt
        "1.regressions.4"
        (atLine limiter (line 38))
        "A missing key shares one bucket."
    )
        { why =
            text
                "Potential: a request with no key shares the bucket of every keyless request. One client then throttles them all."
        }

-- | 'resets' raised at this id, location and title, stated 'Exposed'.
exposedAt :: Text -> Location -> Text -> Finding FindingId
exposedAt fid location title =
    resets
        { id = findingId fid
        , location
        , severity = Blocker
        , title = text title
        , exposure = Stated Exposed
        }

-- | Round 1: a Blocker inline, and seven findings off the hunks, two collapsed.
dontMergeView :: ReviewView
dontMergeView =
    (viewWith (round' 1) findings)
        { assessment =
            Just
                ( text
                    "This PR adds rate limiting to the API. The limiter lets every request through."
                )
        }
  where
    findings =
        ( Finding
            { id = findingId "1.blockers.1"
            , location = limiterAt 35 37
            , severity = Blocker
            , title = text "The check compares the count with the wrong limit."
            , why =
                text
                    "It reads the limit of the free plan for every client, so paid clients are cut off early."
            , fix = text "Read the limit from the client's plan."
            , exposure = Unstated
            }
        , Kept Blocker (Bug Confirmed)
        )
            : [ ( resets
                    { id = FindingId (round' 1) (LaneId TestsLane) (no k)
                    , location = atLine limiter (line (60 + k))
                    , title = text t
                    }
                , Kept s Tests
                )
              | (k, (s, t)) <-
                    zip
                        [1 ..]
                        [ (Minor, "No test covers the 429 reply.")
                        , (Major, "No test covers a restart.")
                        , (Nit, "The test name repeats the module name.")
                        , (Minor, "No test covers two clients at once.")
                        , (Minor, "No test covers a zero limit.")
                        , (Minor, "No test covers a burst.")
                        , (Nit, "A fixture is unused.")
                        ]
              ]

testGap :: Finding FindingId
testGap =
    Finding
        { id = findingId "1.tests.1"
        , location = InFile apiTest
        , severity = Minor
        , title = text "No test covers the 429 reply."
        , why = text "A client over the limit is the case this PR adds."
        , fix = text "Add a test that sends one request too many."
        , exposure = Unstated
        }
