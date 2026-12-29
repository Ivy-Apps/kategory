-- | How a verdict counts: a finding's checking, its treatment in a pr-review, and the stage.
module Facts.Review.Logic.VerificationSpec (spec) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Review.Data.Derived.Verification (
    Checking (..),
    GroupStanding (..),
    Proof (..),
    Treatment (..),
    Unchecked (..),
 )
import Facts.Review.Data.Stored.Finding (
    FindingId,
    Stage (..),
 )
import Facts.Review.Data.Stored.Verification (Reach, Verification (..))
import Facts.Review.Logic.TestCode (Code (..))
import Facts.Review.Logic.Verification (
    checking,
    countedSeverity,
    prTreatment,
    stageOf,
 )
import Facts.Review.Testlib.FindingGen (
    genCategory,
    genEvidence,
    genFindingId,
    genFixVerdict,
    genGroupStanding,
    genLocation,
    genPotential,
    genReach,
    genReason,
    genSeverity,
    genStated,
    genUnreachedProof,
    genVerification,
    potential,
 )
import Facts.Review.Testlib.Fixtures (reason)
import Facts.Review.Testlib.Fixtures qualified as Fixtures
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Verification" $ do
    describe "prTreatment" $ do
        it
            "collapses a Potential finding with no Proven verdict that has a reach, never counting it"
            . hedgehog
            $ do
                (category, triaged) <- forAll ((,) <$> genPotential <*> genSeverity)
                (stated, reviewed, code) <-
                    forAll ((,,) <$> genStated <*> genLocation <*> Gen.element [Test, Production])
                checked <- forAll genUnreachedChecking
                let treated = prTreatment (const code) stated category reviewed triaged checked
                countedSeverity treated === Nothing
                assert (collapsed treated)

        it "keeps a Proven finding's reach only when it is Potential" . hedgehog $ do
            (category, triaged, stated, reviewed) <-
                forAll ((,,,) <$> genCategory <*> genSeverity <*> genStated <*> genLocation)
            (verified, at, reach, fix) <-
                forAll ((,,,) <$> genSeverity <*> genEvidence <*> genReach <*> genFixVerdict)
            let checked = Checked (Proven verified at (Just reach) fix)
                treated = prTreatment (const Production) stated category reviewed triaged checked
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
                    forAll
                        (Gen.element [(GroupSettled, VerifierGaveNone), (GroupPastCap, NoVerifierRan)])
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
                unproven = Map.singleton fid (Unproven (reason "No path shown."))
                stageWith judgement standing verdicts =
                    stageOf judgement (maybe Map.empty (Map.singleton fid) standing) verdicts [fid]
            [ stageWith Nothing Nothing unproven
                , stageWith (Just ()) Nothing Map.empty
                , stageWith (Just ()) (Just Open) Map.empty
                , stageWith (Just ()) (Just GroupSettled) Map.empty
                , stageWith (Just ()) (Just GroupPastCap) Map.empty
                , stageWith (Just ()) (Just Open) unproven
                ]
                `shouldBe` [ UntriagedStage
                           , TriagedStage
                           , TriagedStage
                           , VerifiedStage
                           , VerifiedStage
                           , VerifiedStage
                           ]

        it
            "is verified once triaged and every kept finding has a verdict, whatever its group's standing"
            $ hedgehog
            $ do
                verdicts <- forAll genVerdicts
                standings <- forAll genStandings
                stageOf (Just ()) standings verdicts (Map.keys verdicts) === VerifiedStage

        it
            "stays triaged while one kept finding with no verdict waits on no group or an open one"
            $ hedgehog
            $ do
                waiting <- forAll genFindingId
                verdicts <- forAll (verdictsWithout waiting)
                standing <- forAll (Gen.element [Nothing, Just Open])
                others <- forAll (groupsWithout waiting)
                let standings = maybe others (\s -> Map.insert waiting s others) standing
                stageOf (Just ()) standings verdicts (waiting : Map.keys verdicts)
                    === TriagedStage

-- | Every checking but a Proven verdict that has a reach.
genUnreachedChecking :: Gen Checking
genUnreachedChecking =
    Gen.choice
        [ Checked . Unproven <$> genReason
        , Checked <$> (Disproven <$> genReason <*> genEvidence)
        , -- A verdict an older kernel took, before it refused one with no reach.
          Checked <$> genUnreachedProof genSeverity
        , NotChecked <$> Gen.enumBounded
        , pure Pending
        ]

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
