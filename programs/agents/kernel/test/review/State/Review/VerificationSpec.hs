-- | A verdict's rules: the reach a proven bad finding needs, its checking, the stage, and its quote's place.
module State.Review.VerificationSpec (spec) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Review.Finding (
    Category,
    Confidence (..),
    Decision (..),
    FindingId,
    Severity (..),
    Stage (..),
    categoryConfidence,
 )
import State.Review.FindingGen (
    genCategory,
    genDecision,
    genEvidence,
    genFindingId,
    genFixVerdict,
    genGroupStanding,
    genLocation,
    genReach,
    genReason,
    genSeverity,
    genStated,
    genVerification,
 )
import State.Review.Fixtures (quoted, text)
import State.Review.Fixtures qualified as Fixtures
import State.Review.TestCode (Code (..))
import State.Review.Verification (
    Checking (..),
    Evidence,
    GroupStanding (..),
    Proof (..),
    Reach,
    Reason (..),
    Treatment (..),
    Unchecked (..),
    Verification (..),
    VerifyRefusal (..),
    checking,
    countedSeverity,
    prTreatment,
    quoteRefusal,
    renderRefusal,
    stageOf,
    verdictRefusal,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Verification" $ do
    describe "verdictRefusal" $ do
        it "refuses a Proven Major or Blocker with no reach" . hedgehog $ do
            severity <- forAll (Gen.element [Major, Blocker])
            (kept, at, fix) <- forAll ((,,) <$> genKept <*> genEvidence <*> genFixVerdict)
            verdictRefusal (Just kept) (Proven severity at Nothing fix)
                === Just (NoReach severity)

        it "takes a Proven finding with a reach, or a Minor or Nit one without"
            . hedgehog
            $ do
                kept <- forAll genKept
                verification <-
                    forAll
                        ( Gen.choice
                            [ Proven <$> genSeverity <*> genEvidence <*> (Just <$> genReach) <*> genFixVerdict
                            , Proven
                                <$> Gen.element [Nit, Minor]
                                <*> genEvidence
                                <*> pure Nothing
                                <*> genFixVerdict
                            ]
                        )
                verdictRefusal (Just kept) verification === Nothing

        it "refuses a Proven Potential finding with no reach, whatever its severity"
            . hedgehog
            $ do
                kept <- forAll (Kept <$> genSeverity <*> genPotential)
                (severity, at, fix) <-
                    forAll ((,,) <$> genSeverity <*> genEvidence <*> genFixVerdict)
                verdictRefusal (Just kept) (Proven severity at Nothing fix)
                    === Just NoAssumption

        it "takes a Proven Potential finding with a reach" . hedgehog $ do
            kept <- forAll (Kept <$> genSeverity <*> genPotential)
            verification <-
                forAll
                    (Proven <$> genSeverity <*> genEvidence <*> (Just <$> genReach) <*> genFixVerdict)
            verdictRefusal (Just kept) verification === Nothing

        it "takes an Unproven or Disproven verdict on a kept finding" . hedgehog $ do
            kept <- forAll genKept
            verification <-
                forAll
                    (Gen.choice [Unproven <$> genReason, Disproven <$> genReason <*> genEvidence])
            verdictRefusal (Just kept) verification === Nothing

        it "refuses any verdict on a finding triage dropped or never decided" . hedgehog $ do
            decision <- forAll (Gen.maybe (Gen.filter dropped genDecision))
            verification <- forAll genVerification
            verdictRefusal decision verification === Just NotKept

    describe "prTreatment" $ do
        it
            "collapses a Potential finding with no Proven verdict that has a reach, never counting it"
            . hedgehog
            $ do
                (category, triaged) <- forAll ((,) <$> genPotential <*> genSeverity)
                (stated, reviewed, code) <-
                    forAll ((,,) <$> genStated <*> genLocation <*> Gen.element [Test, Production])
                checked <-
                    forAll
                        ( Gen.choice
                            [ Checked . Unproven <$> genReason
                            , Checked <$> (Disproven <$> genReason <*> genEvidence)
                            , -- A verdict an older kernel took, before it refused one with no reach.
                              Checked
                                <$> (Proven <$> genSeverity <*> genEvidence <*> pure Nothing <*> genFixVerdict)
                            , NotChecked <$> Gen.enumBounded
                            , pure Pending
                            ]
                        )
                let treated = prTreatment (const code) stated category reviewed triaged checked
                countedSeverity treated === Nothing
                assert (collapsed treated)

        it "keeps a Proven finding's reach only when it is Potential" . hedgehog $ do
            (category, triaged, stated, reviewed) <-
                forAll ((,,,) <$> genCategory <*> genSeverity <*> genStated <*> genLocation)
            (verified, at, reach, fix) <-
                forAll ((,,,) <$> genSeverity <*> genEvidence <*> genReach <*> genFixVerdict)
            let treated =
                    prTreatment
                        (const Production)
                        stated
                        category
                        reviewed
                        triaged
                        (Checked (Proven verified at (Just reach) fix))
            reachOf treated === if potential category then Just reach else Nothing

    describe "checking" $ do
        it "is the finding's verdict whatever its group's standing" . hedgehog $ do
            (findingId, verification) <- forAll ((,) <$> genFindingId <*> genVerification)
            verdicts <- forAll (Map.insert findingId verification <$> genVerdicts)
            standing <- forAll genGroupStanding
            standings <- forAll (groupsWith findingId standing)
            checking verdicts standings findingId === Checked verification

        it
            "is NotChecked with no verdict: the verifier gave none in a Settled group, none ran in a PastCap one"
            . hedgehog
            $ do
                findingId <- forAll genFindingId
                (standing, why) <-
                    forAll (Gen.element [(Settled, VerifierGaveNone), (PastCap, NoVerifierRan)])
                verdicts <- forAll (verdictsWithout findingId)
                standings <- forAll (groupsWith findingId standing)
                checking verdicts standings findingId === NotChecked why

        it "is Pending in an Open group with no verdict" . hedgehog $ do
            findingId <- forAll genFindingId
            verdicts <- forAll (verdictsWithout findingId)
            standings <- forAll (groupsWith findingId Open)
            checking verdicts standings findingId === Pending

        it "is Pending in no group with no verdict" . hedgehog $ do
            findingId <- forAll genFindingId
            verdicts <- forAll (verdictsWithout findingId)
            standings <- forAll (groupsWithout findingId)
            checking verdicts standings findingId === Pending

    describe "stageOf" $ do
        it "derives the stage from the judgement and the kept finding's checking" $ do
            let fid = Fixtures.findingId "1.blockers.1"
                unproven = Map.singleton fid (Unproven (Reason (text "No path shown.")))
                stageWith judgement standing verdicts =
                    stageOf judgement (maybe Map.empty (Map.singleton fid) standing) verdicts [fid]
            [ stageWith Nothing Nothing unproven
                , stageWith (Just ()) Nothing Map.empty
                , stageWith (Just ()) (Just Open) Map.empty
                , stageWith (Just ()) (Just Settled) Map.empty
                , stageWith (Just ()) (Just PastCap) Map.empty
                , stageWith (Just ()) (Just Open) unproven
                ]
                `shouldBe` [Untriaged, Triaged, Triaged, Verified, Verified, Verified]

        it
            "is verified once triaged and every kept finding has a verdict, whatever its group's standing"
            $ hedgehog
            $ do
                verdicts <- forAll genVerdicts
                standings <- forAll genStandings
                stageOf (Just ()) standings verdicts (Map.keys verdicts) === Verified

        it
            "stays triaged while one kept finding with no verdict waits on no group or an open one"
            $ hedgehog
            $ do
                waiting <- forAll genFindingId
                verdicts <- forAll (verdictsWithout waiting)
                standing <- forAll (Gen.element [Nothing, Just Open])
                others <- forAll (groupsWithout waiting)
                let standings = maybe others (\s -> Map.insert waiting s others) standing
                stageOf (Just ()) standings verdicts (waiting : Map.keys verdicts) === Triaged

    describe "quoteRefusal" $ do
        it "takes a quote cut from the evidence's line, spaces around it trimmed"
            . hedgehog
            $ do
                fileLines <- forAll (Gen.list (Range.linear 1 20) (genLineOf ['a' .. 'z']))
                n <- forAll (Gen.int (Range.linear 1 (length fileLines)))
                slice <-
                    forAll (Gen.filter (Text.any (/= ' ')) (genSliceOf (fileLines !! (n - 1))))
                (before, after) <- forAll ((,) <$> genSpaces <*> genSpaces)
                let cut = before <> slice <> after
                quoteRefusal (evidenceAt (fromIntegral n) cut) fileLines === Nothing

        it "refuses a quote not on the evidence's line" . hedgehog $ do
            fileLines <- forAll (Gen.list (Range.linear 1 20) (genLineOf ['a' .. 'm']))
            n <- forAll (Gen.int (Range.linear 1 (length fileLines)))
            cut <- forAll ((<> "z") <$> genLineOf ['a' .. 'z'])
            let at = evidenceAt (fromIntegral n) cut
            quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a line escaped as a JSON string body as a quote of that line"
            . hedgehog
            $ do
                fileLines <- forAll (Gen.list (Range.linear 1 20) (genLineOf "ab\\\""))
                n <- forAll (Gen.int (Range.linear 1 (length fileLines)))
                let escaped = jsonStringBody (fileLines !! (n - 1))
                quoteRefusal (evidenceAt (fromIntegral n) escaped) fileLines === Nothing

        it "refuses a quote whose raw and unescaped forms are both off the line"
            . hedgehog
            $ do
                fileLines <- forAll (Gen.list (Range.linear 1 20) (genLineOf "ab\\\""))
                n <- forAll (Gen.int (Range.linear 1 (length fileLines)))
                cut <- forAll ((<> "z") <$> genLineOf "ab\\\"z")
                let at = evidenceAt (fromIntegral n) cut
                quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a quote whose double quotes a verifier escaped" $
            quoteRefusal
                (evidenceAt 1 "run: echo \\\"${{ github.event.comment.body }}\\\"")
                ["        run: echo \"${{ github.event.comment.body }}\""]
                `shouldBe` Nothing

        it "takes a quote whose backslash a verifier escaped" $
            quoteRefusal (evidenceAt 1 "split \"\\\\n\"") ["xs = split \"\\n\" s"]
                `shouldBe` Nothing

        it "refuses an escaped quote off the line, showing it raw" $ do
            let at = evidenceAt 1 "echo \\\"x\\\""
            fmap renderRefusal (quoteRefusal at ["echo \"y\""])
                `shouldBe` Just "the quote `echo \\\"x\\\"` is not on src/a.hs:1"

        it "refuses a line past the file's end" . hedgehog $ do
            fileLines <- forAll (Gen.list (Range.linear 0 20) (genLineOf ['a' .. 'z']))
            past <- forAll (Gen.int (Range.linear 1 5))
            let at = evidenceAt (fromIntegral (length fileLines + past)) "a"
            quoteRefusal at fileLines === Just (QuoteNotAt at)

        it "takes a quote on a CRLF file's line" $
            quoteRefusal (evidenceAt 1 "x = 1") ["let x = 1\r"] `shouldBe` Nothing

        it "refuses a quote that stands only on another line" $ do
            let at = evidenceAt 1 "x = 1"
            quoteRefusal at ["let y = 2", "let x = 1"] `shouldBe` Just (QuoteNotAt at)

        it "refuses a quote spanning two lines' text" $ do
            let at = evidenceAt 1 "a b"
            quoteRefusal at ["a", "b"] `shouldBe` Just (QuoteNotAt at)

    describe "renderRefusal" $ do
        it "names the place a quote is not at" $
            renderRefusal (QuoteNotAt (evidenceAt 3 "  x = 1 "))
                `shouldBe` "the quote `x = 1` is not on src/a.hs:3"

        it "names the severity that needs a reach and an entry point's own reach" $
            renderRefusal (NoReach Blocker)
                `shouldBe` "a Proven Blocker needs a reach: the locations from an entry point to the flagged line. \
                           \An entry point with no caller, such as a CLI or a script, is its own reach: \
                           \the lines that read argv or main, or the workflow step or cron line that runs it"

        it "names the file read for a missing file or base" $
            map renderRefusal [FileAbsent (evidenceAt 3 "x"), NoBase (evidenceAt 3 "x")]
                `shouldSatisfy` all (Text.isInfixOf "src/a.hs:3")

-- | A kept finding whose category is not Potential, which needs a reach only at Major or above.
genKept :: Gen Decision
genKept = Kept <$> genSeverity <*> Gen.filter (not . potential) genCategory

genPotential :: Gen Category
genPotential = Gen.filter potential genCategory

collapsed :: Treatment -> Bool
collapsed = \case
    Collapsed _ -> True
    Counts {} -> False
    CountsPending _ -> False
    CountsUnchecked _ _ -> False
    Flagged _ -> False

reachOf :: Treatment -> Maybe Reach
reachOf = \case
    Counts _ _ _ (ProvenPotential reach) -> Just reach
    Counts _ _ _ ProvenConfirmed -> Nothing
    CountsPending _ -> Nothing
    CountsUnchecked _ _ -> Nothing
    Flagged _ -> Nothing
    Collapsed _ -> Nothing

potential :: Category -> Bool
potential = (== Just Potential) . categoryConfidence

dropped :: Decision -> Bool
dropped = \case
    Kept _ _ -> False
    Dropped _ -> True

genVerdicts :: Gen (Map FindingId Verification)
genVerdicts =
    Map.fromList
        <$> Gen.list (Range.linear 0 6) ((,) <$> genFindingId <*> genVerification)

verdictsWithout :: FindingId -> Gen (Map FindingId Verification)
verdictsWithout findingId = Map.delete findingId <$> genVerdicts

-- | Each grouped finding's group standing; a finding sits in one group at most.
genStandings :: Gen (Map FindingId GroupStanding)
genStandings =
    Map.fromList
        <$> Gen.list (Range.linear 0 8) ((,) <$> genFindingId <*> genGroupStanding)

-- | Standings of groups none of which holds the finding.
groupsWithout :: FindingId -> Gen (Map FindingId GroupStanding)
groupsWithout findingId = Map.delete findingId <$> genStandings

-- | Standings of groups, one of which holds the finding, among others, at the standing given.
groupsWith :: FindingId -> GroupStanding -> Gen (Map FindingId GroupStanding)
groupsWith findingId standing = Map.insert findingId standing <$> genStandings

-- | The text as the body of a JSON string escapes it (RFC 8259 section 7), for the two characters it must.
jsonStringBody :: Text -> Text
jsonStringBody = Text.replace "\"" "\\\"" . Text.replace "\\" "\\\\"

-- | One line's text of these letters and spaces, at least one letter.
genLineOf :: [Char] -> Gen Text
genLineOf letters = do
    letter <- Gen.element letters
    rest <-
        Gen.text
            (Range.linear 0 30)
            (Gen.frequency [(4, Gen.element letters), (1, pure ' ')])
    pure (Text.cons letter rest)

-- | A part of the text, one character or more.
genSliceOf :: Text -> Gen Text
genSliceOf whole = do
    start <- Gen.int (Range.linear 0 (Text.length whole - 1))
    size <- Gen.int (Range.linear 1 (Text.length whole - start))
    pure (Text.take size (Text.drop start whole))

genSpaces :: Gen Text
genSpaces = Gen.text (Range.linear 0 3) (pure ' ')

-- | Evidence in @src/a.hs@.
evidenceAt :: Natural -> Text -> Evidence
evidenceAt = quoted "src/a.hs"
