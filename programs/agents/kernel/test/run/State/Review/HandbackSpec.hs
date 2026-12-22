-- | A reviewer's hand-back block: what it reads, what it refuses, and its round trip.
module State.Review.HandbackSpec (spec) where

import Data.Char (isDigit)
import Data.Foldable (for_, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, tripping, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Requirement.Id (RequirementId)
import State.Review.Finding (
    Exposure (..),
    Finding (..),
    FindingId,
    FindingNo,
    Location (..),
    Path,
    PlaceRead (..),
    Severity (..),
    Stated (..),
    atLine,
    findingIdText,
    findingNoText,
    locationText,
    pathText,
    severityText,
    spanning,
 )
import State.Review.FindingGen (
    genEvidence,
    genFinding,
    genFindingId,
    genFindingNo,
    genFixVerdict,
    genLines,
    genLocation,
    genPath,
    genReviewText,
    genSeverity,
    genVerification,
 )
import State.Review.Fixtures (
    findingId,
    line,
    no,
    path,
    quoted,
    reason,
    rid,
    text,
 )
import State.Review.Handback (
    BlockError (..),
    ExposureRead (..),
    ReadFinding,
    ReadVerdict (..),
    Repair (..),
    ReviewBlock (..),
    Section (..),
    VerdictBlock (..),
    VerdictError (..),
    VerdictRead (..),
    asStated,
    exampleBlock,
    findingBlocks,
    foundFinding,
    foundRepairs,
    keyLine,
    parseBlock,
    parseVerdicts,
    readFinding,
    renderBlock,
    renderBlockError,
    renderVerdictLine,
    verdictRepairs,
 )
import State.Review.Verification (
    Evidence (..),
    FixVerdict (..),
    Quote (..),
    Reach (..),
    Verification (..),
    evidenceOf,
    quoteRefusal,
 )
import State.Run.EventGen (genRequirementId)
import State.Step.Artifact (
    Judgement (..),
    NonBlank,
    knownNonBlank,
    nonBlankText,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Handback" $ do
    describe "parseVerdicts" $ do
        it "reads a proven, an unproven and a disproven verdict, each by its finding" $
            bodyVerdicts
                ( Text.unlines
                    [ "1.tests.1 proven major at src/A.hs:12 \"  x = head xs\" reach src/Main.hs:3 src/A.hs:12 fix kept"
                    , "- 1.tests.2 unproven \"no caller reaches it\""
                    , "1.tests.3 disproven \"the guard at line 2 \"holds\"\" at src/B.hs:2 \"if null xs\""
                    ]
                )
                `shouldBe` VerdictBlock
                    { verdicts =
                        asWritten
                            <$> Map.fromList
                                [
                                    ( findingId "1.tests.1"
                                    , Proven
                                        Major
                                        (quoted "src/A.hs" 12 "  x = head xs")
                                        ( Just
                                            ( Reach
                                                ( atLine (path "src/Main.hs") (line 3)
                                                    :| [atLine (path "src/A.hs") (line 12)]
                                                )
                                            )
                                        )
                                        FixKept
                                    )
                                , (findingId "1.tests.2", Unproven (reason "no caller reaches it"))
                                ,
                                    ( findingId "1.tests.3"
                                    , Disproven
                                        (reason "the guard at line 2 \"holds\"")
                                        (quoted "src/B.hs" 2 "if null xs")
                                    )
                                ]
                    , errors = []
                    }

        it "keeps a quote holding double quotes whole, with an improved fix" $
            ( bodyVerdicts
                "1.tests.1 proven minor at src/A.hs:3 \"putStrLn \"hi\"\" fix improved \"use say\"\n"
            ).verdicts
                `shouldBe` Map.singleton
                    (findingId "1.tests.1")
                    ( asWritten $
                        Proven
                            Minor
                            (quoted "src/A.hs" 3 "putStrLn \"hi\"")
                            Nothing
                            (FixImproved (text "use say"))
                    )

        it
            "keeps each line it cannot read as an error, the first verdict on a finding standing"
            $ bodyVerdicts
                ( Text.unlines
                    [ "1.tests.1 unproven \"first\""
                    , "1.tests.1 unproven \"again\""
                    , "1.tests.2 proven major at src/A.hs \"x\" fix kept"
                    , "the rest looks fine"
                    ]
                )
                `shouldBe` VerdictBlock
                    { verdicts =
                        Map.singleton (findingId "1.tests.1") (asWritten (Unproven (reason "first")))
                    , errors =
                        [ RepeatedVerdict (findingId "1.tests.1")
                        , MalformedVerdict
                            (findingId "1.tests.2")
                            "1.tests.2 proven major at src/A.hs \"x\" fix kept"
                        , StrayVerdict "the rest looks fine"
                        ]
                    }

        it "reads a finding's verdict after a line on it that does not read" $
            bodyVerdicts
                ( Text.unlines
                    [ "1.tests.1 proven major at src/A.hs \"x\" fix kept"
                    , "1.tests.1 unproven \"no caller\""
                    ]
                )
                `shouldBe` VerdictBlock
                    { verdicts =
                        Map.singleton
                            (findingId "1.tests.1")
                            (asWritten (Unproven (reason "no caller")))
                    , errors =
                        [ MalformedVerdict
                            (findingId "1.tests.1")
                            "1.tests.1 proven major at src/A.hs \"x\" fix kept"
                        ]
                    }

        it "reads #74's escaped quote as written, a quote its file line passes" $ do
            (bodyVerdicts issue74Escaped).verdicts
                `shouldBe` Map.singleton
                    (findingId "1.blockers.1")
                    (asWritten (issue74Quoting issue74EscapedQuote))
            quoteRefusal
                (issue74Evidence issue74EscapedQuote)
                (replicate 17 "" <> [issue74Line])
                `shouldBe` Nothing

        it "rereads #74's verdict with format slips to its proven blocker, a repair" $ do
            let read' = Map.lookup (findingId "1.blockers.1") (bodyVerdicts issue74Slipped).verdicts
            read'
                `shouldBe` Just (ReadVerdict (issue74Quoting issue74Line) (Reread issue74Slipped))
            foldMap verdictRepairs read' `shouldBe` [VerdictReread issue74Slipped]

        describe "reads each slip a model makes, or knowingly gives no verdict" $
            for_ slips $ \(written, expected) ->
                it (Text.unpack written) $
                    Map.lookup (findingId "1.blockers.1") (bodyVerdicts written).verdicts
                        `shouldBe` (($ written) <$> expected)

        it "reads back every verdict it renders, as written" $ hedgehog $ do
            fid <- forAll genFindingId
            verdict <- forAll genVerification
            bodyVerdicts (renderVerdictLine fid verdict)
                === VerdictBlock (Map.singleton fid (asWritten verdict)) []

        it
            "rereads a rendered verdict with syntax slips to the same verdict, its quote untouched"
            $ hedgehog
            $ do
                fid <- forAll genFindingId
                verdict <- forAll genTrickyVerification
                slipped <- forAll (genSlipped fid verdict)
                bodyVerdicts slipped
                    === VerdictBlock (Map.singleton fid (ReadVerdict verdict (Reread slipped))) []

        it
            "reads no proven verdict from a line missing its severity, place line or quote"
            $ hedgehog
            $ do
                fid <- forAll genFindingId
                severity <- forAll genSeverity
                evidence <- forAll genEvidence
                fix <- forAll genFixVerdict
                let strict = renderVerdictLine fid (Proven severity evidence Nothing fix)
                    place = locationText (atLine evidence.path evidence.line)
                    Quote quote = evidence.quote
                missing <-
                    forAll $
                        Gen.element
                            [ Text.replace (" " <> severityText severity <> " at ") " at " strict
                            , Text.replace (" " <> place <> " ") (" " <> pathText evidence.path <> " ") strict
                            , Text.replace (" \"" <> nonBlankText quote <> "\"") "" strict
                            ]
                Map.lookup
                    fid
                    (bodyVerdicts (Text.replace " proven " " Proven " missing)).verdicts
                    === Nothing

        it
            "reads a reach spelled as a near miss, its places joined by commas, as the canonical one"
            $ hedgehog
            $ do
                fid <- forAll genFindingId
                severity <- forAll genSeverity
                evidence <- forAll genEvidence
                places <- forAll (Gen.nonEmpty (Range.linear 1 4) genLocation)
                fix <- forAll genFixVerdict
                keyword <-
                    forAll $
                        Gen.element ["reach", "reach:", "Reach", "REACH:", "assumption", "Assumption:"]
                joint <- forAll (Gen.element [" ", ", ", ","])
                let canonical = Proven severity evidence (Just (Reach places)) fix
                    unreached = renderVerdictLine fid (Proven severity evidence Nothing fix)
                    beforeFix =
                        Text.dropEnd
                            (Text.length " fix kept")
                            (renderVerdictLine fid (Proven severity evidence Nothing FixKept))
                    nearMiss =
                        Text.unwords
                            [ beforeFix
                            , keyword
                            , Text.intercalate joint (map locationText (toList places))
                            ]
                            <> Text.drop (Text.length beforeFix) unreached
                fmap readVerification (Map.lookup fid (bodyVerdicts nearMiss).verdicts)
                    === Just canonical

        it "gives a verdict or an error for each line of any text" $ hedgehog $ do
            lines' <- forAll (Gen.list (Range.linear 0 12) genVerdictJunk)
            let block = bodyVerdicts (Text.unlines lines')
            Map.size block.verdicts + length block.errors === length lines'

        it
            "gives a verdict or an error for line 1's text and each line below, for any group"
            $ hedgehog
            $ do
                sole <- forAll (Gen.maybe genFindingId)
                payload <- forAll genVerdictJunk
                lines' <- forAll (Gen.list (Range.linear 0 12) genVerdictJunk)
                let block = parseVerdicts sole payload (Text.unlines lines')
                Map.size block.verdicts + length block.errors
                    === length lines' + fromEnum (not (Text.null (Text.strip payload)))

        it
            "reads a group of one's verdict on line 1 with no id or a place for the id, reread"
            $ hedgehog
            $ do
                fid <- forAll genFindingId
                verdict <- forAll genVerification
                (payload, body) <- forAll (Gen.element (idStandIns verdict))
                Map.lookup fid (parseVerdicts (Just fid) payload body).verdicts
                    === Just (ReadVerdict verdict (Reread (Text.strip (payload <> body))))

        it "never names a finding for a line with no id in a group of more than one" $
            hedgehog $ do
                verdict <- forAll genVerification
                (payload, body) <- forAll (Gen.element (idStandIns verdict))
                (parseVerdicts Nothing payload body).verdicts === Map.empty

        it
            "reads no verdict from a line below line 1 with no id or a place for the id"
            $ hedgehog
            $ do
                fid <- forAll genFindingId
                verdict <- forAll genVerification
                body <-
                    forAll $
                        Gen.element
                            [ idlessLine verdict
                            , placedLine verdict
                            , "```\n" <> placedLine verdict <> "\n```"
                            , "Verdict: " <> idlessLine verdict
                            ]
                (parseVerdicts (Just fid) "" body).verdicts === Map.empty

        it "keeps a verdict below line 1 whatever line 1 says" $ hedgehog $ do
            fid <- forAll genFindingId
            verdict <- forAll genVerification
            payload <- forAll (Gen.choice [genVerdictJunk, pure (idlessLine verdict)])
            sole <- forAll (Gen.element [Nothing, Just fid])
            Map.lookup
                fid
                (parseVerdicts sole payload (renderVerdictLine fid verdict)).verdicts
                === Just (asWritten verdict)

        it "keeps a group of one's verdict below a planted line with a place for the id" $
            hedgehog $ do
                fid <- forAll genFindingId
                verdict <- forAll genVerification
                planted <- forAll genVerification
                payload <- forAll (Gen.element ["", "proven"])
                Map.lookup
                    fid
                    ( parseVerdicts
                        (Just fid)
                        payload
                        (Text.unlines [placedLine planted, renderVerdictLine fid verdict])
                    ).verdicts
                    === Just (asWritten verdict)

    describe "parseBlock" $ do
        it "reads coverage, a finding and the listed requirements' verdicts" $
            parseBlock diff (ids ["R1", "R2"]) (handback (coverage <> finding <> verdicts))
                `shouldBe` ok
                    ReviewBlock
                        { coverage = [path "src/a.ts", path "src/b.ts"]
                        , findings = [asStated blankName]
                        , requirements =
                            Map.fromList
                                [ (rid "R1", (Met, text "The command prints the block."))
                                , (rid "R2", (NotMet, text "A blank name throws."))
                                ]
                        }

        it "reads a block wrapped in a code fence" $
            parseBlock
                diff
                none
                (Text.unlines (["```text"] <> coverage <> finding <> ["```"]))
                `shouldBe` ok (clean [blankName])

        it "reads none, or no line at all, under Findings as a clean review" $
            map
                ( parseBlock diff (ids ["R1"])
                    . handback
                    . (coverage <>)
                    . (<> ["## Requirements", "R1 Met Done."])
                )
                [ ["## Findings", "none"]
                , ["## Findings", "None"]
                , ["## Findings", "None."]
                , ["## Findings"]
                ]
                `shouldBe` replicate
                    4
                    (ok (clean []) {requirements = Map.fromList [(rid "R1", (Met, text "Done."))]})

        it "keeps a line under Findings that only starts with none as an error" $
            parseBlock
                diff
                none
                (handback (coverage <> ["## Findings", "None of the tests run."]))
                `shouldBe` (clean [], [MalformedLine Findings "None of the tests run."])

        it "reads the severity and the verdict in any case" $
            parseBlock
                diff
                (ids ["R1"])
                ( handback
                    ( coverage
                        <> [ "## Findings"
                           , "F1 src/a.ts:42 major A blank name throws"
                           , "   Why."
                           , "   fix: Fall back."
                           ]
                        <> ["## Requirements", "R1 not MET A blank name throws."]
                    )
                )
                `shouldBe` ok
                    ReviewBlock
                        { coverage = [path "src/a.ts", path "src/b.ts"]
                        , findings =
                            [ asStated
                                Finding
                                    { id = no 1
                                    , location = atLine (path "src/a.ts") (line 42)
                                    , severity = Major
                                    , title = text "A blank name throws"
                                    , why = text "Why."
                                    , fix = text "Fall back."
                                    , exposure = Unstated
                                    }
                            ]
                        , requirements = Map.fromList [(rid "R1", (NotMet, text "A blank name throws."))]
                        }

        it "joins a why or a fix written over several lines" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> [ "## Findings"
                           , "F1 src/b.ts Minor Long"
                           , "   One"
                           , "   two."
                           , "   Fix: Three"
                           , "   four."
                           ]
                    )
                )
                `shouldBe` ok
                    ( clean
                        [ Finding
                            { id = no 1
                            , location = InFile (path "src/b.ts")
                            , severity = Minor
                            , title = text "Long"
                            , why = text "One two."
                            , fix = text "Three four."
                            , exposure = Unstated
                            }
                        ]
                    )

        it "keeps prose after the findings as an error, with its indented lines" $
            parseBlock
                diff
                none
                (handback (coverage <> finding <> ["", "Overall fine.", "   Ship it."]))
                `shouldBe` ( clean [blankName]
                           , [MalformedLine Findings "Overall fine.\n   Ship it."]
                           )

        it "keeps prose above every section as an error" $
            parseBlock
                diff
                none
                (handback (["Reviewed the auth change.", ""] <> coverage <> finding))
                `shouldBe` (clean [blankName], [StrayLine "Reviewed the auth change."])

        it
            "reads the sections in any order, a heading given again going on with its section"
            $ parseBlock
                diff
                (ids ["R1"])
                ( handback
                    ( finding
                        <> ["## Requirements", "R1 Met Done."]
                        <> ["## Coverage", "src/a.ts", "## coverage", "src/b.ts"]
                    )
                )
                `shouldBe` ok
                    (clean [blankName])
                        { requirements = Map.fromList [(rid "R1", (Met, text "Done."))]
                        }

        it "ignores the Requirements section when the slot lists none" $
            map
                (parseBlock diff none . handback . ((coverage <> finding) <>))
                [ ["## Requirements", "none"]
                , ["## Requirements"]
                , ["## Requirements", "R1 Met Invented.", "R2 Maybe malformed"]
                ]
                `shouldBe` replicate 3 (ok (clean [blankName]))

        it "keeps the listed verdicts, a verdict on an unlisted one an error" $
            parseBlock diff (ids ["R1"]) (handback (coverage <> finding <> verdicts))
                `shouldBe` ( (clean [blankName]) {requirements = Map.fromList [metR1]}
                           , [UnlistedRequirement (rid "R2")]
                           )

        it "names the listed requirements left out, or all of them with no section" $
            map
                (parseBlock diff (ids ["R1", "R2", "R3"]) . handback)
                [coverage <> finding <> verdicts, coverage <> finding]
                `shouldBe` [
                               ( (clean [blankName]) {requirements = Map.fromList [metR1, notMetR2]}
                               , [MissingRequirements (ids ["R3"])]
                               )
                           , (clean [blankName], [MissingRequirements (ids ["R1", "R2", "R3"])])
                           ]

        it "keeps the first of a requirement's verdicts, the next an error" $
            parseBlock
                diff
                (ids ["R1", "R2"])
                (handback (coverage <> finding <> verdicts <> ["R1 Unverified Again."]))
                `shouldBe` ( (clean [blankName]) {requirements = Map.fromList [metR1, notMetR2]}
                           , [RepeatedRequirement (rid "R1")]
                           )

        it "keeps a verdict word it does not know as an error, its requirement unjudged" $
            parseBlock
                diff
                (ids ["R1"])
                (handback (coverage <> finding <> ["## Requirements", "R1 Partly met"]))
                `shouldBe` ( clean [blankName]
                           , [MalformedLine Requirements "R1 Partly met", MissingRequirements (ids ["R1"])]
                           )

        it "strips the punctuation a reviewer puts after a verdict word" $
            map
                ( parseBlock diff (ids ["R1"])
                    . handback
                    . ((coverage <> finding <> ["## Requirements"]) <>)
                    . pure
                )
                [ "R1 Met — The command prints the block."
                , "R1 Met - The command prints the block."
                , "R1 Met – The command prints the block."
                , "R1 Met: The command prints the block."
                , "R1 Met:The command prints the block."
                , "R1 Met. The command prints the block."
                , "R1 Met, The command prints the block."
                , "R1 Met; The command prints the block."
                , "R1 Met—The command prints the block."
                ]
                `shouldBe` replicate
                    9
                    (ok (clean [blankName]) {requirements = Map.fromList [metR1]})

        it "reads no verdict in a word the verdict word only begins" $
            parseBlock
                diff
                (ids ["R1"])
                (handback (coverage <> finding <> ["## Requirements", "R1 Metric holds."]))
                `shouldBe` ( clean [blankName]
                           ,
                               [ MalformedLine Requirements "R1 Metric holds."
                               , MissingRequirements (ids ["R1"])
                               ]
                           )

        it "keeps a finding in a file outside its coverage" $
            parseBlock
                diff
                none
                ( handback
                    (coverage <> ["## Findings", "F1 src/c.ts:3 Nit Typo", "   Why.", "   Fix: Fix."])
                )
                `shouldBe` ok
                    ( clean
                        [ Finding
                            { id = no 1
                            , location = atLine (path "src/c.ts") (line 3)
                            , severity = Nit
                            , title = text "Typo"
                            , why = text "Why."
                            , fix = text "Fix."
                            , exposure = Unstated
                            }
                        ]
                    )

        it "keeps a bullet with no path as an error, as written, and the others" $
            parseBlock
                diff
                none
                ( handback
                    (coverage <> finding <> ["F2 :3 Major No path", "   Why.", "   Fix: Fix."])
                )
                `shouldBe` ( clean [blankName]
                           , [MalformedLine Findings "F2 :3 Major No path\n   Why.\n   Fix: Fix."]
                           )

        it "reads Critical after the place as Blocker" $
            parseBlock
                diff
                none
                (handback (coverage <> withHeader "F1 src/a.ts:42 Critical Bad"))
                `shouldBe` ok (clean [blankName {severity = Blocker, title = text "Bad"}])

        it "reads a scanner's severity after the place, in any case, as its nearest" $
            map
                (severities . parseBlock diff none . handback . (coverage <>) . withHeader)
                [ "F1 src/a.ts:42 HIGH Bad"
                , "F1 src/a.ts:42 Medium Bad"
                , "F1 src/a.ts:42 low Bad"
                , "F1 src/a.ts:42 Info Bad"
                , "F1 src/a.ts:42 None Bad"
                ]
                `shouldBe` map (\severity -> ([severity], [])) [Major, Minor, Nit, Nit, Nit]

        it "reads a synonym only right after the place, so a title keeps its word" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader)
                ["F1 Critical src/a.ts:42 Bad", "F1 src/a.ts:42 Major High load"]
                `shouldBe` [
                               ( clean [blankName {severity = Minor, title = text "Critical Bad"}]
                               , [UnratedFinding "F1 Critical src/a.ts:42 Bad"]
                               )
                           , ok (clean [blankName {title = text "High load"}])
                           ]

        it
            "keeps a bullet with a severity it does not know as Minor, the word starting its title, and the header an error"
            $ parseBlock
                diff
                none
                (handback (coverage <> withHeader "F1 src/a.ts:42 Severe Bad"))
                `shouldBe` ( clean [blankName {severity = Minor, title = text "Severe Bad"}]
                           , [UnratedFinding "F1 src/a.ts:42 Severe Bad"]
                           )

        it "keeps every finding past a stray indented line, the line an error" $
            parseBlock
                diff
                none
                (handback (coverage <> ["## Findings", "   stray"] <> drop 1 finding))
                `shouldBe` (clean [blankName], [MalformedLine Findings "   stray"])

        it "reads a Coverage line bulleted, backticked or cited at a line" $
            parseBlock
                diff
                none
                ( handback
                    (["## Coverage", "- src/a.ts", "* `src/b.ts`", "src/c.ts:12-14"] <> finding)
                )
                `shouldBe` ok
                    (clean [blankName])
                        { coverage = [path "src/a.ts", path "src/b.ts", path "src/c.ts"]
                        }

        it "keeps a Coverage line that names no path as an error" $
            parseBlock diff none (handback (coverage <> ["I read them all"] <> finding))
                `shouldBe` (clean [blankName], [MalformedLine Coverage "I read them all"])

        it "reads a severity word written before the place" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader)
                [ "F1 Major src/a.ts:42 A blank name no longer falls back"
                , "F1 **Major** src/a.ts:42 A blank name no longer falls back"
                ]
                `shouldBe` replicate 2 (ok (clean [blankName]))

        it "keeps a bullet whose place is no path-like word as an error, as written" $
            parseBlock
                diff
                none
                ( handback
                    (coverage <> ["## Findings", "F1 Typo in name", "   Why.", "   Fix: Fix."])
                )
                `shouldBe` (clean [], [MalformedLine Findings "F1 Typo in name\n   Why.\n   Fix: Fix."])

        it "never takes an ellipsis in the title for the place" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> ["## Findings", "F1 64cd076d Major A \"Draft: ... (plan only)\" commit"]
                    )
                )
                `shouldBe` ( clean []
                           , [MalformedLine Findings "F1 64cd076d Major A \"Draft: ... (plan only)\" commit"]
                           )

        it "takes a place with no dot or slash when it names a diff or Coverage file" $
            map
                ( \(diffFiles, files) ->
                    parseBlock
                        diffFiles
                        none
                        ( handback
                            (files <> ["## Findings", "F1 Justfile Nit Typo", "   Why.", "   Fix: Fix."])
                        )
                )
                [ (Set.insert (path "Justfile") diff, coverage)
                , (diff, coverage <> ["Justfile"])
                ]
                `shouldBe` [ ok (clean [typo {location = InFile (path "Justfile")}])
                           , ok
                                ( (clean [typo {location = InFile (path "Justfile")}])
                                    { coverage = [path "src/a.ts", path "src/b.ts", path "Justfile"]
                                    }
                                )
                           ]

        it "keeps a bullet with no title under its header as written" $
            parseBlock diff none (handback (coverage <> withHeader "F1 src/a.ts:42 Major"))
                `shouldBe` ok (clean [blankName {title = text "F1 src/a.ts:42 Major"}])

        it "keeps a bullet with no why or no Fix line, saying the reviewer gave none" $
            map
                (parseBlock diff none . handback . (coverage <>) . ("## Findings" :))
                [["F1 src/a.ts Nit Typo", "   Fix: Fix."], ["F1 src/a.ts Nit Typo", "   Why."]]
                `shouldBe` map
                    (ok . clean . pure)
                    [ typo {why = text "The reviewer gave no why."}
                    , typo {fix = text "The reviewer gave no fix."}
                    ]

        it "reads a Fix line in bold or with a spaced dash or an equals sign" $
            map
                ( parseBlock diff none
                    . handback
                    . (coverage <>)
                    . withBody
                    . (take 1 (drop 2 finding) <>)
                )
                [ ["   **Fix:** Match a blank name again."]
                , ["   Fix - Match a blank name again."]
                , ["   fix = Match a blank name again."]
                ]
                `shouldBe` replicate 3 (ok (clean [blankName]))

        it "keeps a line that only starts with a key in the why, repairing nothing" $
            map
                (parseBlock diff none . handback . (coverage <>) . withBody)
                [ ["   Fix-ups pile up.", "   Fix: Match a blank name again."]
                , ["   Exposure of the token reaches logs.", "   Fix: Match a blank name again."]
                , ["   Exposure-wise it stays inside.", "   Fix: Match a blank name again."]
                ]
                `shouldBe` map
                    (\why -> ok (clean [blankName {why = text why}]))
                    [ "Fix-ups pile up."
                    , "Exposure of the token reaches logs."
                    , "Exposure-wise it stays inside."
                    ]

        it "reads the Exposure line in any case and markdown, indented or not" $
            map
                (parseBlock diff none . handback . (coverage <>) . withBody . (: drop 2 finding))
                [ "   Exposure: stored"
                , "   **Exposure:** *stored*."
                , "   exposure = `Stored`"
                , "   - EXPOSURE - Stored"
                , "Exposure: Stored"
                ]
                `shouldBe` replicate 5 (ok (clean [blankName {exposure = Stated Stored}]))

        it "reads the Exposure in the header right after the place" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader)
                [ "F1 src/a.ts:42 Exposure: Published Major A blank name no longer falls back"
                , "F1 src/a.ts:42 **Exposure:** published Major A blank name no longer falls back"
                , "F1 Major src/a.ts:42 Exposure=Published A blank name no longer falls back"
                ]
                `shouldBe` replicate 3 (ok (clean [blankName {exposure = Stated Published}]))

        it "keeps an Exposure key past the severity or before the place in the title" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader)
                [ "F1 src/a.ts:42 Major Data exposure: internal in logs"
                , "F1 Exposure: published src/a.ts:42 Major Data in logs"
                ]
                `shouldBe` map
                    (\title' -> ok (clean [blankName {title = text title'}]))
                    ["Data exposure: internal in logs", "Exposure: published Data in logs"]

        it "keeps a title's Exposure key when no known word follows it" $
            parseBlock
                diff
                none
                (handback (coverage <> withHeader "F1 src/a.ts:42 Major Token exposure: logs"))
                `shouldBe` ok (clean [blankName {title = text "Token exposure: logs"}])

        it
            "reads an Exposure word it does not know as Unstated, the word kept as a repair"
            $ map
                (parseBlock diff none . handback . (coverage <>) . withBody . (: drop 2 finding))
                ["   Exposure: public", "   Exposure:"]
                `shouldBe` map
                    ( \word' -> ok (readAs [readFinding blankName PlaceAsWritten (ExposureUnnamed word')])
                    )
                    ["public", ""]

        it "reads the Exposure line's first word, the rest a gloss" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> withBody
                            [ "   Exposure: Stored (the events table)"
                            , "   The new arm matches only a missing name."
                            , "   Fix: Match a blank name again."
                            ]
                    )
                )
                `shouldBe` ok (clean [blankName {exposure = Stated Stored}])

        it "takes the first Exposure key, never putting one in the why or the fix" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> withBody
                            [ "   Exposure: Exposed"
                            , "   The new arm matches only a missing name."
                            , "   Exposure: garbled"
                            , "   Fix: Match a blank name again."
                            , "   Exposure: Stored"
                            ]
                    )
                )
                `shouldBe` ok (clean [blankName {exposure = Stated Exposed}])

        it "reads a finding cited as a line range, however the reviewer spells it" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader)
                [ "F1 src/a.ts:42-44 Major A blank name no longer falls back"
                , "F1 src/a.ts:44-42 Major A blank name no longer falls back"
                , "F1 src/a.ts:42–44 Major A blank name no longer falls back"
                , "F1 src/a.ts#L42-L44 Major A blank name no longer falls back"
                , "F1 `src/a.ts:42-44` Major A blank name no longer falls back"
                ]
                `shouldBe` replicate
                    5
                    ( ok
                        ( clean
                            [ blankName {location = AtLines (path "src/a.ts") (spanning (line 42) (line 44))}
                            ]
                        )
                    )

        it "keeps a finding whose lines do not read, at its whole file" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> withHeader "F1 src/a.ts:x Major A blank name no longer falls back"
                    )
                )
                `shouldBe` ok
                    ( readAs
                        [ readFinding
                            blankName {location = InFile (path "src/a.ts")}
                            (LinesUnread "src/a.ts:x")
                            ExposureAbsent
                        ]
                    )

        it "reads no line from a title that only opens like one" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader . ("F1 " <>))
                [ "Major src/a.ts L2 cache goes stale"
                , "Major src/a.ts: 3 callers break"
                , "Major src/a.ts: 3 minor callers break"
                , "Major src/a.ts 12 callers break"
                ]
                `shouldBe` map
                    ( \title ->
                        ok
                            ( clean
                                [blankName {location = InFile (path "src/a.ts"), title = text title}]
                            )
                    )
                    [ "L2 cache goes stale"
                    , "3 callers break"
                    , "3 minor callers break"
                    , "12 callers break"
                    ]

        it "reads a line alone before an Exposure and its severity" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> withHeader
                            "F1 src/a.ts L42 Exposure: Published Major A blank name no longer falls back"
                    )
                )
                `shouldBe` ok
                    ( readAs
                        [ readFinding
                            blankName
                            (PlaceSlipped "src/a.ts L42")
                            (ExposureNamed Published)
                        ]
                    )

        it "reads a spaced range before the severity, and only its start before a title" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader . ("F1 " <>))
                [ "src/a.ts:42 - 45 Major A blank name no longer falls back"
                , "Major src/a.ts:42 to 45 callers"
                ]
                `shouldBe` [ ok
                                ( readAs
                                    [ readFinding
                                        blankName
                                            { location =
                                                AtLines (path "src/a.ts") (spanning (line 42) (line 45))
                                            }
                                        (PlaceSlipped "src/a.ts:42 - 45")
                                        ExposureAbsent
                                    ]
                                )
                           , ok (clean [blankName {title = text "to 45 callers"}])
                           ]

        it
            "reads the line out of a slipped place, the place as written kept as a repair"
            $ map
                ( \place ->
                    parseBlock diff none . handback $
                        coverage
                            <> withHeader (blankNameAt place)
                )
                slippedPlaces
                `shouldBe` map
                    ( \place -> ok (readAs [readFinding blankName (PlaceSlipped place) ExposureAbsent])
                    )
                    slippedPlaces

        it "reads a slipped place after the severity, the title whole" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> withHeader
                            "F1 Major src/a.ts (line 42): A blank name no longer falls back"
                    )
                )
                `shouldBe` ok
                    ( readAs
                        [ readFinding blankName (PlaceSlipped "src/a.ts (line 42):") ExposureAbsent
                        ]
                    )

        it
            "logs a repair for a slipped place and for an unread Exposure, each as written"
            $ foundRepairs
                (readFinding blankName (PlaceSlipped "src/a.ts:42:7") (ExposureUnnamed "publik"))
                `shouldBe` [PlaceReread "src/a.ts:42:7", ExposureUnread "publik"]

        it "logs a repair for a place whose lines do not read, as written" $
            foundRepairs (readFinding blankName (LinesUnread "src/a.ts:x") ExposureAbsent)
                `shouldBe` [PlaceUnread "src/a.ts:x"]

        it
            "keeps every bullet: one with a path-like place as a finding, the rest an error as written"
            . hedgehog
            $ do
                block <- forAll genBlock
                junk <- forAll (Gen.list (Range.linear 0 3) genJunk)
                incomplete <- forAll (Gen.list (Range.linear 0 3) genIncomplete)
                bullets <- forAll (Gen.shuffle (junk <> incomplete))
                let (above, requirementLines) = break (== "## Requirements") (Text.lines (renderBlock block))
                    written = length block.findings
                    (read', errors) =
                        parseWith block (Text.unlines (above <> concat bullets <> requirementLines))
                errors
                    === map
                        (MalformedLine Findings . Text.intercalate "\n")
                        (filter (`elem` junk) bullets)
                take written read'.findings === block.findings
                length read'.findings === written + length incomplete

        it
            "is lossless: each line of prose between items is an error as written, the block read whole"
            . hedgehog
            $ do
                block <- forAll genBlock
                let rendered = Text.lines (renderBlock block)
                    -- Prose never goes between a finding header and its indented lines.
                    boundaries =
                        [ at
                        | at <- [0 .. length rendered]
                        , not (any (Text.isPrefixOf " ") (take 1 (drop at rendered)))
                        ]
                prose <-
                    forAll
                        (Gen.list (Range.linear 0 4) ((,) <$> Gen.element boundaries <*> genProse))
                let written =
                        concat
                            [ [line' | (before, line') <- prose, before == at] <> take 1 (drop at rendered)
                            | at <- [0 .. length rendered]
                            ]
                    (read', errors) = parseWith block (Text.unlines written)
                read' === block
                map unreadLine errors === map (Just . snd) (sortOn fst prose)

        it "is total: any text reads as a block and its errors" . hedgehog $ do
            lines' <- forAll (Gen.list (Range.linear 0 12) genAnyLine)
            listed <- forAll (Gen.set (Range.linear 0 2) genRequirementId)
            let (read', errors) = parseBlock diff listed (Text.unlines lines')
            -- Forcing both shows no line throws.
            length (show read') + length (show errors) /== 0

        it "renumbers a finding number given again past the highest one" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> finding
                        <> drop 1 finding
                        <> drop 1 (withHeader "F3 src/b.ts Nit Other")
                    )
                )
                `shouldBe` ok
                    ( clean
                        [ blankName
                        , blankName {id = no 4}
                        , blankName
                            { id = no 3
                            , location = InFile (path "src/b.ts")
                            , severity = Nit
                            , title = text "Other"
                            }
                        ]
                    )

        it "strips git's a/ and b/ prefixes from paths that are not diff files" $
            parseBlock
                diff
                none
                ( handback
                    ( ["## Coverage", "a/src/a.ts", "b/src/b.ts"]
                        <> withHeader "F1 b/src/a.ts:42 Major A blank name no longer falls back"
                    )
                )
                `shouldBe` ok (clean [blankName])

        it "reads a path past what stands before its one diff file" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader . blankNameAt)
                [ "./src/a.ts:42"
                , "./b/src/a.ts:42"
                , "/home/me/repo/src/a.ts:42"
                , "repo/src/a.ts:42"
                , "w/src/a.ts:42"
                ]
                `shouldBe` replicate 5 (ok (clean [blankName]))

        it "keeps a path that may name another file than the diff's" $
            map
                ( \(files, place) ->
                    map ((.location) . foundFinding)
                        . (.findings)
                        . fst
                        . parseBlock (Set.fromList (map path files)) none
                        . handback
                        . (coverage <>)
                        $ withHeader ("F1 " <> place <> " Major A title")
                )
                [ (["README.md"], "docs/README.md")
                , (["src/a.ts", "x/src/a.ts"], "/repo/x/src/a.ts")
                , (["src/a.ts"], "/repo/src/other.ts")
                , (["b/src/a.ts", "src/a.ts"], "./b/src/a.ts")
                ]
                `shouldBe` [ [InFile (path "docs/README.md")]
                           , [InFile (path "/repo/x/src/a.ts")]
                           , [InFile (path "/repo/src/other.ts")]
                           , [InFile (path "b/src/a.ts")]
                           ]

        it "keeps an a/ path that is a diff file" $
            parseBlock
                (Set.fromList [path "a/b.ts"])
                none
                ( handback
                    [ "## Coverage"
                    , "a/b.ts"
                    , "## Findings"
                    , "F1 a/b.ts Nit Typo"
                    , "   Why."
                    , "   Fix: Fix."
                    ]
                )
                `shouldBe` ok
                    ReviewBlock
                        { coverage = [path "a/b.ts"]
                        , findings = [asStated typo {location = InFile (path "a/b.ts")}]
                        , requirements = Map.empty
                        }

        it "reads a finding header bulleted or in bold" $
            map
                (parseBlock diff none . handback . (coverage <>) . withHeader)
                [ "- F1 src/a.ts:42 Major A blank name no longer falls back"
                , "* F1 src/a.ts:42 Major A blank name no longer falls back"
                , "+ F1 src/a.ts:42 Major A blank name no longer falls back"
                , "**F1** src/a.ts:42 Major A blank name no longer falls back"
                ]
                `shouldBe` replicate 4 (ok (clean [blankName]))

        it
            "keeps a line that looks like a finding header as an error, with its indented lines"
            $ let headers =
                    [ "1. F1 src/a.ts:42 Major A blank name no longer falls back"
                    , "### F1 src/a.ts:42 Major A blank name no longer falls back"
                    , "`F1` src/a.ts:42 Major A blank name no longer falls back"
                    , "f1 src/a.ts:42 Major A blank name no longer falls back"
                    ]
               in map (parseBlock diff none . handback . (coverage <>) . withHeader) headers
                    `shouldBe` map
                        ( \header ->
                            ( clean []
                            , [MalformedLine Findings (Text.intercalate "\n" (header : drop 2 finding))]
                            )
                        )
                        headers

        it "reads a finding past a line of prose, the prose an error" $
            parseBlock
                diff
                none
                ( handback
                    ( coverage
                        <> finding
                        <> ["Some prose.", "F2 src/b.ts Nit Typo", "   Why.", "   Fix: Fix."]
                    )
                )
                `shouldBe` ( clean [blankName, typo {id = no 2, location = InFile (path "src/b.ts")}]
                           , [MalformedLine Findings "Some prose."]
                           )

        it "reads the findings and verdicts around a code fence" $
            map
                ( \fence ->
                    parseBlock
                        diff
                        (ids ["R1", "R2"])
                        (handback (coverage <> finding <> [fence, ""] <> verdicts <> [fence]))
                )
                ["```", "~~~"]
                `shouldBe` replicate
                    2
                    (ok (clean [blankName]) {requirements = Map.fromList [metR1, notMetR2]})

        it "names a Coverage or Findings section missing, a line above them an error" $
            map (parseBlock diff none . handback) [drop 1 finding, coverage]
                `shouldBe` [
                               ( ReviewBlock {coverage = [], findings = [], requirements = Map.empty}
                               , map StrayLine (drop 1 finding)
                                    <> [MissingSection Coverage, MissingSection Findings]
                               )
                           , (clean [], [MissingSection Findings])
                           ]

    describe "findingBlocks" $
        it "reads a path past git's prefix or a ./, as a hand-back's does" $
            map
                (findingBlocks diff . Text.unlines . drop 1 . withHeader . blankNameAt)
                ["src/a.ts:42", "b/src/a.ts:42", "./src/a.ts:42", "/repo/src/a.ts:42"]
                `shouldBe` replicate 4 (Right (blankName :| []))

    describe "renderBlock" $ do
        it "is read back as the block it renders" . hedgehog $ do
            block <- forAll genBlock
            tripping block renderBlock (readBack block)

        it "is read back when its paths carry git's a/ or b/ diff prefix" . hedgehog $ do
            block <- forAll genBlock
            prefixed <- forAll (prefixPaths (Set.fromList block.coverage) block)
            readBack block (renderBlock prefixed) === Right block

        it "renders an example the kernel reads back" $
            readBack exampleBlock (renderBlock exampleBlock) `shouldBe` Right exampleBlock

        it "is read back when a title or a why holds a key and a colon" $
            let block =
                    clean
                        [ blankName
                            { title = text "Token exposure: logs"
                            , why = text "Exposure-wise: the fix: none."
                            , exposure = Stated Published
                            }
                        ]
             in readBack block (renderBlock block) `shouldBe` Right block

    describe "keyLine" $ do
        it "reads the value after a key in any case and markdown, and its separator"
            . hedgehog
            $ do
                key <- forAll (Gen.element ["fix", "exposure"])
                cased <- forAll (Gen.element [key, Text.toUpper key, Text.toTitle key])
                mark <- forAll (Gen.element ["", "*", "**", "_", "`"])
                bullet <- forAll (Gen.element ["", "- ", "   "])
                separator <- forAll (Gen.element [":", "=", " - ", " : ", ":   "])
                value <- forAll genProse
                keyLine key (bullet <> mark <> cased <> mark <> separator <> value)
                    === Just value

        it "reads a value after bold closing past the separator" $
            keyLine "fix" "**Fix:** Match it." `shouldBe` Just "Match it."

        it "reads nothing from a word that only starts with the key" . hedgehog $ do
            key <- forAll (Gen.element ["fix", "exposure"])
            joint <- forAll (Gen.element ["", "-"])
            rest <- forAll (Gen.text (Range.linear 1 6) Gen.alphaNum)
            keyLine key (key <> joint <> rest <> ": tail") === Nothing

        it "reads any text after a key and its separator as a value" . hedgehog $ do
            key <- forAll (Gen.element ["fix", "exposure"])
            junk <- forAll genAnyLine
            keyLine key (key <> ": " <> junk) /== Nothing

    describe "renderBlockError" $
        it "names what does not read, with the line as written" $
            map
                renderBlockError
                [ MalformedLine Findings "1. F1 src/a.ts Nit Typo"
                , StrayLine "Looks good."
                , UnratedFinding "F1 src/a.ts Typo"
                , MissingSection Coverage
                , MissingRequirements (ids ["R1", "R3"])
                ]
                `shouldBe` [ "Unread under `## Findings`: 1. F1 src/a.ts Nit Typo"
                           , "Unread above every section: Looks good."
                           , "No severity read, the finding kept as Minor for triage to rate: F1 src/a.ts Typo"
                           , "No `## Coverage` section."
                           , "No verdict on R1, R3."
                           ]

-- | A hand-back's prose below line 1, its trailers left out: the block's lines.
handback :: [Text] -> Text
handback = Text.unlines

-- | A block read with no error.
ok :: ReviewBlock -> (ReviewBlock, [BlockError])
ok = (,[])

-- | The findings' severities, beside the errors.
severities :: (ReviewBlock, [BlockError]) -> ([Severity], [BlockError])
severities (block, errors) = (map ((.severity) . foundFinding) block.findings, errors)

-- | The line an error keeps as written, if it keeps one.
unreadLine :: BlockError -> Maybe Text
unreadLine = \case
    MalformedLine _ line' -> Just line'
    StrayLine line' -> Just line'
    UnratedFinding header -> Just header
    MissingSection _ -> Nothing
    RepeatedRequirement _ -> Nothing
    UnlistedRequirement _ -> Nothing
    MissingRequirements _ -> Nothing

coverage :: [Text]
coverage = ["## Coverage", "src/a.ts", "src/b.ts"]

finding :: [Text]
finding =
    [ "## Findings"
    , "F1 src/a.ts:42 Major A blank name no longer falls back"
    , "   The new arm matches only a missing name."
    , "   Fix: Match a blank name again."
    ]

-- | Near-misses of 'blankName''s place, in one word and in more.
slippedPlaces :: [Text]
slippedPlaces =
    [ "src/a.ts:42:7"
    , "src/a.ts:L42"
    , "src/a.ts:42,57"
    , "src/a.ts:42,"
    , "src/a.ts line 42"
    , "src/a.ts (line 42)"
    , "`src/a.ts`, line 42:"
    , "src/a.ts: 42"
    , "src/a.ts L42"
    , "src/a.ts 42"
    , "src/a.ts (L42)"
    , "src/a.ts:l42"
    , "src/a.ts at line 42"
    , "src/a.ts on line 42"
    , "src/a.ts:line 42"
    , "src/a.ts(42,7)"
    , "(src/a.ts:42)"
    , "(src/a.ts line 42)"
    , "[src/a.ts:42]"
    , "[src/a.ts:42](src/a.ts#L42)"
    , "\"src/a.ts:42\""
    , "'src/a.ts':42"
    ]

-- | 'finding''s header at another place.
blankNameAt :: Text -> Text
blankNameAt place = "F1 " <> place <> " Major A blank name no longer falls back"

-- | 'finding' under another header line.
withHeader :: Text -> [Text]
withHeader header = "## Findings" : header : drop 2 finding

-- | 'finding''s header over these lines.
withBody :: [Text] -> [Text]
withBody = (take 2 finding <>)

blankName :: Finding FindingNo
blankName =
    Finding
        { id = no 1
        , location = atLine (path "src/a.ts") (line 42)
        , severity = Major
        , title = text "A blank name no longer falls back"
        , why = text "The new arm matches only a missing name."
        , fix = text "Match a blank name again."
        , exposure = Unstated
        }

-- | @F1 src/a.ts Nit Typo@, its why @Why.@ and its fix @Fix.@
typo :: Finding FindingNo
typo =
    Finding
        { id = no 1
        , location = InFile (path "src/a.ts")
        , severity = Nit
        , title = text "Typo"
        , why = text "Why."
        , fix = text "Fix."
        , exposure = Unstated
        }

verdicts :: [Text]
verdicts =
    [ "## Requirements"
    , "R1 Met The command prints the block."
    , "R2 Not met A blank name throws."
    ]

-- | A block over 'coverage' of these findings, each read with no repair.
clean :: [Finding FindingNo] -> ReviewBlock
clean = readAs . map asStated

-- | A block over 'coverage' of these findings as read.
readAs :: [ReadFinding] -> ReviewBlock
readAs findings =
    ReviewBlock
        { coverage = [path "src/a.ts", path "src/b.ts"]
        , findings
        , requirements = Map.empty
        }

none :: Set.Set RequirementId
none = Set.empty

-- | The diff's files, the ones 'coverage' lists.
diff :: Set.Set Path
diff = Set.fromList [path "src/a.ts", path "src/b.ts"]

-- | The block's text read with its own coverage as the diff's files, and its own requirements listed.
parseWith :: ReviewBlock -> Text -> (ReviewBlock, [BlockError])
parseWith block =
    parseBlock (Set.fromList block.coverage) (Map.keysSet block.requirements)

-- | 'parseWith', the block only when it reads with no error.
readBack :: ReviewBlock -> Text -> Either [BlockError] ReviewBlock
readBack block text' = case parseWith block text' of
    (read', []) -> Right read'
    (_, errors) -> Left errors

metR1 :: (RequirementId, (Judgement, NonBlank))
metR1 = (rid "R1", (Met, text "The command prints the block."))

notMetR2 :: (RequirementId, (Judgement, NonBlank))
notMetR2 = (rid "R2", (NotMet, text "A blank name throws."))

{- | The block with @a/@ or @b/@ before some of its paths, never one that
makes another diff file: git's prefix on @x@ cannot be told from a diff
file @a/x@.
-}
prefixPaths :: Set.Set Path -> ReviewBlock -> Gen ReviewBlock
prefixPaths diffFiles block = do
    covered <- traverse prefixed block.coverage
    findings <-
        traverse
            ( (\f -> (\l -> asStated f {location = l}) <$> relocated f.location)
                . foundFinding
            )
            block.findings
    pure block {coverage = covered, findings}
  where
    relocated = \case
        InFile file -> InFile <$> prefixed file
        AtLines file lines' -> (`AtLines` lines') <$> prefixed file
    prefixed file =
        Gen.element
            [ written
            | prefix <- ["", "a/", "b/"]
            , let written = path (prefix <> pathText file)
            , Text.null prefix || Set.notMember written diffFiles
            ]

ids :: [Text] -> Set.Set RequirementId
ids = Set.fromList . map rid

{- | Blocks whose findings sit in covered files, each number once, with
verdicts on the requirements they list.
-}
genBlock :: Gen ReviewBlock
genBlock = do
    covered <- Gen.list (Range.linear 1 4) genPath
    numbers <- Set.toList <$> Gen.set (Range.linear 0 4) genFindingNo
    findings <-
        Gen.shuffle
            =<< traverse (\k -> asStated <$> genFinding (pure k) (placeIn covered)) numbers
    requirements <-
        Gen.map
            (Range.linear 0 4)
            ((,) <$> genRequirementId <*> ((,) <$> Gen.enumBounded <*> genReason))
    pure ReviewBlock {coverage = covered, findings, requirements}
  where
    -- A word first: the lenient parser drops a separator leading the reason (@Met - why@).
    genReason = knownNonBlank . ("why " <>) . nonBlankText <$> genReviewText
    placeIn covered =
        Gen.choice
            [InFile <$> Gen.element covered, AtLines <$> Gen.element covered <*> genLines]

-- | A finding bullet that reads as none: its header holds no path-like word.
genJunk :: Gen [Text]
genJunk = do
    header <- genHeader
    Gen.element
        [ [header <> " :3 Major No path", "   Why.", "   Fix: Fix."]
        , [header <> " #L3 Major No path", "   Why.", "   Fix: Fix."]
        , [header <> " Typo in name", "   Why.", "   Fix: Fix."]
        ]

{- | A finding bullet with a path-like place that lacks the rest, or has its
severity before the place: a severity word, a title, a why or a @Fix:@ line.
-}
genIncomplete :: Gen [Text]
genIncomplete = do
    header <- genHeader
    Gen.element
        [ [header <> " src/a.ts Critical Bad severity", "   Why.", "   Fix: Fix."]
        , [header <> " src/a.ts:3 Major", "   Why.", "   Fix: Fix."]
        , [header <> " src/a.ts:3 Major No why", "   Fix: Fix."]
        , [header <> " src/a.ts:3 Major No fix", "   Why."]
        , [header <> " Major src/a.ts:3 Severity first", "   Why.", "   Fix: Fix."]
        ]

genHeader :: Gen Text
genHeader = ("F" <>) . findingNoText <$> genFindingNo

-- | A line of prose: words with no colon, so never a path, a heading, @none@ or an item.
genProse :: Gen Text
genProse =
    Text.unwords
        <$> Gen.list (Range.linear 2 5) (Gen.text (Range.linear 1 6) Gen.lower)

-- | Any line a hand-back may hold: block lines, prose and markup, in pieces.
genAnyLine :: Gen Text
genAnyLine =
    Text.concat
        <$> Gen.list
            (Range.linear 0 4)
            ( Gen.element
                [ "## Coverage"
                , "## Findings"
                , "## Requirements"
                , "F1 "
                , "R1 "
                , "Met "
                , "src/a.ts"
                , ":3"
                , "#L2-L4"
                , ":12:5"
                , " (line 12) "
                , "(src/a.ts"
                , " L12"
                , " - 15"
                , "["
                , ")"
                , " Major "
                , "Critical "
                , "   "
                , "Fix: "
                , "**Fix:** "
                , "Fix - "
                , "Exposure: "
                , "exposure="
                , "Exposure - "
                , "Stored "
                , "garbled "
                , "\""
                , "\\\""
                , "- "
                , "**"
                , "`"
                , "```"
                , "none"
                , "word "
                ]
            )

{- | Issue #74's verifier line, attempt 1: its quote escapes the file line's
double quotes as a JSON string body would. Its first 350 characters are
verbatim; the artifacts expired, so its reach and fix are rebuilt.
-}
issue74Escaped :: Text
issue74Escaped =
    "1.blockers.1 proven blocker at .github/workflows/dogfood-echo.yml:18 \"        run: echo \\\"${{ github.event.comment.body }}\\\"\" reach .github/workflows/dogfood-echo.yml:3 .github/workflows/dogfood-echo.yml:9 .github/workflows/dogfood-echo.yml:18 fix kept"

-- | #74's verdict with real format slips: a capitalised verdict, a backtick quote, no fix and a final full stop.
issue74Slipped :: Text
issue74Slipped =
    "1.blockers.1 Proven blocker at .github/workflows/dogfood-echo.yml:18 `        run: echo \"${{ github.event.comment.body }}\"` reach .github/workflows/dogfood-echo.yml:3 .github/workflows/dogfood-echo.yml:9 .github/workflows/dogfood-echo.yml:18."

-- | The file line #74's verdicts quote.
issue74Line :: Text
issue74Line = "        run: echo \"${{ github.event.comment.body }}\""

-- | #74's attempt-1 quote: the file line, its double quotes escaped.
issue74EscapedQuote :: Text
issue74EscapedQuote = "        run: echo \\\"${{ github.event.comment.body }}\\\""

-- | The evidence #74's verifier cited, its quote as given.
issue74Evidence :: Text -> Evidence
issue74Evidence = quoted issue74Workflow 18

-- | The verdict #74's verifier meant, its quote as given.
issue74Quoting :: Text -> Verification
issue74Quoting quote =
    Proven
        Blocker
        (issue74Evidence quote)
        (Just (Reach (at 3 :| [at 9, at 18])))
        FixKept
  where
    at = atLine (path issue74Workflow) . line

issue74Workflow :: Text
issue74Workflow = ".github/workflows/dogfood-echo.yml"

readVerification :: ReadVerdict -> Verification
readVerification (ReadVerdict verdict _) = verdict

-- | The verdicts of a block below line 1, of a group of more than one finding.
bodyVerdicts :: Text -> VerdictBlock
bodyVerdicts = parseVerdicts Nothing ""

asWritten :: Verification -> ReadVerdict
asWritten verdict = ReadVerdict verdict AsWritten

{- | Each slip a probe of models' verdict lines found, beside what the line
reads to given the line as written: no verdict where the slip is in the
evidence or the verdict word, which is never repaired.
-}
slips :: [(Text, Maybe (Text -> ReadVerdict))]
slips =
    [ ("1.blockers.1 proven blocker at a.yml:18 \"q\" fix kept", written kept)
    , ("- 1.blockers.1 proven blocker at a.yml:18 \"q\" fix kept", written kept)
    , ("1.blockers.1 proven Blocker at a.yml:18 \"q\" fix kept", written kept)
    , ("1.blockers.1 Proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("1.blockers.1 PROVEN blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("1.blockers.1 **proven** blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 `q` fix kept", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 \x201Cq\x201D fix kept", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 \"q\" fix kept.", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 \"q\"", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 \"q\".", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18-20 \"q\" fix kept", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 \"q\" fix: kept", reread kept)
    ,
        ( "1.blockers.1 PROVEN blocker at a.json:3 \"\"name\": \"x\"\" fix kept"
        , reread (Proven Blocker (quoted "a.json" 3 "\"name\": \"x\"") Nothing FixKept)
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" fix improved use x"
        , reread improved
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" fix: improved \"use x\""
        , reread improved
        )
    , ("1.blockers.1 - proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("1.blockers.1: proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("F1.blockers.1 proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("`1.blockers.1` proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("**1.blockers.1** proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("1. 1.blockers.1 proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    , ("1) 1.blockers.1 proven blocker at a.yml:18 \"q\" fix kept", reread kept)
    ,
        ( "1.blockers.1 unproven no way to tell"
        , reread (Unproven (reason "no way to tell"))
        )
    ,
        ( "1.blockers.1 disproven the guard holds at a.yml:3 \"q\""
        , reread (Disproven (reason "the guard holds") (quoted "a.yml" 3 "q"))
        )
    , ("1.blockers.1 proven blocker at a.yml \"q\" fix kept", Nothing)
    , ("1.blockers.1 proven blocker a.yml:18 \"q\" fix kept", reread kept)
    , ("1.blockers.1 proven blocker at a.yml:18 - \"q\" fix kept", reread kept)
    , ("1.blockers.1 proven blocker a.yml:18 \x2013 `q`", reread kept)
    ,
        ( "1.blockers.1 disproven \"r\" at a.yml:3 \x2014 \"q\""
        , reread (Disproven (reason "r") (quoted "a.yml" 3 "q"))
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach a.yml:3 fix kept"
        , written reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach: a.yml:3 fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" Reach a.yml:3 fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" REACH: a.yml:3 fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" assumption a.yml:3 fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" Assumption: a.yml:3 fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach a.yml:3, b.yml:4 fix kept"
        , reread reachedTwo
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach a.yml:3:5 fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach a.yml line 3 b.yml:4 fix kept"
        , reread reachedTwo
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach a.yml:3,b.yml:4 fix kept"
        , reread reachedTwo
        )
    ,
        ( "1.blockers.1 proven blocker at a.yml:18 \"q\" reach `a.yml:3` fix kept"
        , written reached
        )
    ,
        ( "1.blockers.1 Proven blocker at a.yml:18 \"q\" reach `a.yml:3` fix kept"
        , reread reached
        )
    ,
        ( "1.blockers.1 Proven blocker at a.yml:18 \"q\" reach `a.yml:3` `b.yml:4`"
        , reread reachedTwo
        )
    ,
        ( "1.blockers.1 Proven blocker at a.yml:18 \"q\" Reach `a.yml:3`, `b.yml:4`."
        , reread reachedTwo
        )
    , ("1.blockers.1 proven blocker at a.yml:18 \"q\" reach fix kept", Nothing)
    , ("1.blockers.1 proven blocker at - a.yml:18 \"q\" fix kept", Nothing)
    , ("1.blockers.1 proven at a.yml:18 \"q\" fix kept", Nothing)
    , ("1.blockers.1 proven blocker at a.yml:18 fix kept", Nothing)
    , ("1.blockers.1 confirmed blocker at a.yml:18 \"q\" fix kept", Nothing)
    , ("1.blockers.1 unproven \"r\" extra", Nothing)
    , ("1.blockers.1 disproven \"r\" a.yml:3 \"q\"", Nothing)
    , ("1.blockers.1 disproven at a.yml:3 \"q\"", Nothing)
    ]
  where
    kept = proven FixKept
    improved = proven (FixImproved (text "use x"))
    proven = Proven Blocker (quoted "a.yml" 18 "q") Nothing
    reached =
        Proven
            Blocker
            (quoted "a.yml" 18 "q")
            (Just (Reach (place "a.yml" 3 :| [])))
            FixKept
    reachedTwo =
        Proven
            Blocker
            (quoted "a.yml" 18 "q")
            (Just (Reach (place "a.yml" 3 :| [place "b.yml" 4])))
            FixKept
    place file n = atLine (path file) (line n)
    written verdict = Just (const (asWritten verdict))
    reread verdict = Just (ReadVerdict verdict . Reread)

{- | A verdict whose quote, where it has one, ends in marks a repair must leave
alone: a closing mark a space, or punctuation and a space, follows, and runs
of spaces.
-}
genTrickyVerification :: Gen Verification
genTrickyVerification = do
    verdict <- genVerification
    mark <-
        Gen.element
            [ "`"
            , "**"
            , "\x201C"
            , "\x201D"
            , "end."
            , "x\" y"
            , "x\"  y   z"
            , "\"a\": \"b\""
            , "x\", y"
            , "x\". y"
            , "`a`: b"
            , "x\" fix: kept y"
            ]
    let tricky (Evidence at line' (Quote quote)) =
            Evidence at line' (Quote (text (nonBlankText quote <> " " <> mark)))
    pure $ case verdict of
        Proven severity evidence reach fix -> Proven severity (tricky evidence) reach fix
        Unproven why -> Unproven why
        Disproven why evidence -> Disproven why (tricky evidence)

{- | The verdict's line with a slip in its id, and maybe more in its verdict
word, its place, its fix and its end: each one the reread repairs.
-}
genSlipped :: FindingId -> Verification -> Gen Text
genSlipped fid verdict = do
    idSlip <-
        Gen.element
            [ \written -> "**" <> written <> "**"
            , \written -> "`" <> written <> "`"
            , (<> ":")
            , (<> " -")
            , ("F" <>)
            , ("1. " <>)
            , ("1) " <>)
            ]
    wordSlip <-
        Gen.element
            [id, Text.toUpper, Text.toTitle, \written -> "**" <> written <> "**"]
    bodySlips <- Gen.subsequence (placeSlips <> fixSlips)
    ended <-
        Gen.element
            [id, \slipped -> if endsWord slipped then slipped <> "." else slipped]
    pure
        ( idSlip (findingIdText fid)
            <> " "
            <> wordSlip verdictWord
            <> ended (foldr ($) body bodySlips)
        )
  where
    (verdictWord, body) = Text.breakOn " " (idlessLine verdict)
    endsWord slipped = any (`Text.isSuffixOf` slipped) ["\"", "kept"]
    -- Applied last first: a range, a dash before the quote, then no @at@.
    placeSlips = case evidenceOf verdict of
        Just evidence ->
            let place = locationText (atLine evidence.path evidence.line)
                atPlace = " at " <> place
                onPlace slip body' = case Text.breakOn atPlace body' of
                    (before, after) | not (Text.null after) -> before <> slip after
                    _ -> body'
             in [onPlace ((" " <>) . Text.drop (Text.length " at ")) | provenVerdict]
                    <> [ onPlace
                            ( \after -> case Text.breakOn " \"" after of
                                (placed, quote) -> placed <> " -" <> quote
                            )
                       , Text.replace
                            (atPlace <> " \"")
                            (atPlace <> "-" <> Text.takeWhileEnd isDigit place <> "0 \"")
                       ]
        Nothing -> []
    provenVerdict = case verdict of
        Proven {} -> True
        Unproven _ -> False
        Disproven _ _ -> False
    -- A line ending in its reach keeps its last word's punctuation, which may be its path's.
    fixSlips = case verdict of
        Proven _ _ Nothing FixKept ->
            [ \body' -> fromMaybe body' (Text.stripSuffix " fix kept" body')
            , Text.replace " fix kept" " fix: kept"
            ]
        Proven {} -> []
        Unproven _ -> []
        Disproven _ _ -> []

{- | A verdict's line where a group of one's finding stands for its id, as
line 1's text after its token word and as the hand-back below it: no id or
a place where the id goes, on line 1 only.
-}
idStandIns :: Verification -> [(Text, Text)]
idStandIns verdict = [(idlessLine verdict, ""), (placedLine verdict, "")]

-- | A verdict's line with no id.
idlessLine :: Verification -> Text
idlessLine =
    Text.drop 1
        . snd
        . Text.breakOn " "
        . renderVerdictLine (findingId "1.blockers.1")

-- | A verdict's line with a place where its id goes.
placedLine :: Verification -> Text
placedLine verdict = "src/A.hs:3 " <> idlessLine verdict

-- | A line, its first word an id or not, then verdict words, quote marks and markup in pieces.
genVerdictJunk :: Gen Text
genVerdictJunk =
    (<>)
        <$> Gen.element
            [ "1.blockers.1 "
            , "**1.blockers.2** "
            , "1. 1.blockers.3 "
            , "F1.blockers.1 "
            , "word "
            , "- 1.blockers.1 "
            , "1) "
            ]
        <*> ( Text.concat
                <$> Gen.list
                    (Range.linear 0 8)
                    ( Gen.choice
                        [ Gen.element
                            [ "proven "
                            , "Unproven "
                            , "disproven "
                            , "blocker "
                            , "at "
                            , "a.yml:18"
                            , "-20"
                            , " "
                            , "\""
                            , "`"
                            , "\x201C"
                            , "\x201D"
                            , "\\\""
                            , "q"
                            , "fix "
                            , "fix: "
                            , "kept"
                            , "improved "
                            , "reach "
                            , "."
                            , ":"
                            , "**"
                            ]
                        , genAnyLine
                        ]
                    )
            )
