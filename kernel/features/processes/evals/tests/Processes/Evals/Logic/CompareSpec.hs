module Processes.Evals.Logic.CompareSpec (spec) where

import Data.Map.Strict qualified as Map
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Evals.Api (
    CaseCounts (..),
    CaseId (..),
    CaseResult (..),
    ClientVersion (..),
    Direction (..),
    Doubt (..),
    GraderVersion (..),
    Outcome (..),
    Reason (..),
    Run (..),
    Runs (..),
    Side (..),
    SuiteName (..),
    Tokens (..),
    TreeId (..),
    Verdict (..),
    comparable,
    outcome,
    savable,
    verdict,
 )
import Processes.Evals.Testlib.RunGen (genRerun, genRun)
import Shared.Show (tshow)
import Shared.Stored.StepArtifact (Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "verdict" $ do
        it "sees no change between equal runs" . hedgehog $ do
            run <- forAll genRun

            judge run run === Right NoneSeen

        it "swaps with the sides" . hedgehog $ do
            before <- forAll genRun
            now <- forAll (genRerun before)
            let seen = judge before now
            cover 5 "worse" (seen == Right (Changed Worse))
            cover 5 "better" (seen == Right (Changed Better))
            cover 5 "none seen" (seen == Right NoneSeen)

            judge now before === (swapped <$> seen)

        it "sees no change when each loss has an equal gain" . hedgehog $ do
            moves <- forAll (Gen.list (Range.linear 1 8) ((,) <$> sixth <*> sixth))
            let mirrored = moves <> [(now, before) | (before, now) <- moves]

            judge (ofSix (map fst mirrored)) (ofSix (map snd mirrored)) === Right NoneSeen

        it "sees no change when one case of six trials moves by 4 or fewer" . hedgehog $ do
            unmoved <- forAll (Gen.list (Range.linear 0 8) sixth)
            low <- forAll sixth
            high <- forAll (Gen.integral (Range.linear low (min 6 (low + 4))))
            (before, now) <- forAll (Gen.element [(low, high), (high, low)])

            judge (ofSix (before : unmoved)) (ofSix (now : unmoved)) === Right NoneSeen

        it "calls a case of six trials that falls by 5 worse" $
            judge (ofSix [6, 6]) (ofSix [1, 6]) `shouldBe` Right (Changed Worse)

    describe "comparable" $ do
        it "refuses a run with no baseline" . hedgehog $ do
            run <- forAll genRun

            refusal Nothing run === Just NoBaseline

        it "refuses another suite, another tree of cases and another set of cases"
            . hedgehog
            $ do
                run <- forAll genRun
                other <-
                    forAll . Gen.element $
                        [ run {suite = SuiteName "other"}
                        , run {casesTree = TreeId "other"}
                        , run
                            { cases = Map.insert (CaseId "other") (FirstCall (CaseCounts 1 0 0)) run.cases
                            }
                        , run {cases = Map.deleteMin run.cases}
                        ]

                refusal (Just other) run === Just OtherCases

        it "refuses another grader and names both, the baseline's first" . hedgehog $ do
            run <- forAll genRun
            let other = GraderVersion 10

            refusal (Just run {graderVersion = other}) run
                === Just (OtherGrader other run.graderVersion)

        it "refuses another model and names both, the baseline's first" . hedgehog $ do
            run <- forAll genRun
            let other = ModelId "other"

            refusal (Just run {model = other}) run === Just (OtherModel other run.model)

        it "takes another client" . hedgehog $ do
            run <- forAll genRun

            refusal (Just run {client = ClientVersion "other"}) run === Nothing

        it "refuses more than one trial in ten in error, on either side" . hedgehog $ do
            graded <- forAll (Gen.integral (Range.linear 0 40))
            errors <- forAll (Gen.integral (Range.linear (graded `div` 9 + 1) (graded + 1)))
            let broken = ofCounts [CaseCounts 0 graded errors]
                fit = ofCounts [CaseCounts 0 1 0]

            refusal (Just fit) broken === Just (TooManyErrors Now errors (graded + errors))
            refusal (Just broken) fit === Just (TooManyErrors Then errors (graded + errors))

    describe "savable" $ do
        it "takes a run with one trial in ten in error" $
            let run = ofCounts [CaseCounts 5 4 1] in savable run `shouldBe` Right run

        it "refuses a run with more" $
            savable (ofCounts [CaseCounts 5 3 1]) `shouldBe` Left (TooManyErrors Now 1 9)

    describe "outcome" $ do
        let now = ofSix [3, 3, 3, 3, 3]
            higher = ofSix [6, 6, 6, 6, 6]
            lower = ofSix [0, 0, 0, 0, 0]
            -- Beside 'now': no change, one that did better and one that did worse.
            earlier = [now, higher, lower]

        it "judges by the baseline alone when no start is given" $
            [ outcome Runs {now, baseline = Just baseline, start = Nothing}
            | baseline <- earlier
            ]
                `shouldBe` [NotSignificant, Significant Worse, Significant Better]

        it "confirms a change only when the start shows the same one" $
            [ outcome Runs {now, baseline = Just baseline, start = Just start}
            | baseline <- earlier
            , start <- earlier
            ]
                `shouldBe` [ NotSignificant
                           , NotSignificant
                           , NotSignificant
                           , Unconfirmed Worse StartShowsNone
                           , Confirmed Worse
                           , Unconfirmed Worse StartShowsOpposite
                           , Unconfirmed Better StartShowsNone
                           , Unconfirmed Better StartShowsOpposite
                           , Confirmed Better
                           ]

        it "does not confirm a change against a start it cannot compare" $
            outcome
                Runs
                    { now
                    , baseline = Just higher
                    , start = Just higher {model = ModelId "other"}
                    }
                `shouldBe` Unconfirmed Worse (StartUnfit (OtherModel (ModelId "other") now.model))

        it "says why it cannot compare with the baseline, whatever the start" $
            outcome Runs {now, baseline = Nothing, start = Just higher}
                `shouldBe` CannotCompare NoBaseline
  where
    judge before = fmap verdict . comparable (Just before)
    refusal before = either Just (const Nothing) . comparable before

swapped :: Verdict -> Verdict
swapped = \case
    NoneSeen -> NoneSeen
    Changed Worse -> Changed Better
    Changed Better -> Changed Worse

-- | Passes of six trials.
sixth :: Gen Natural
sixth = Gen.integral (Range.linear 0 6)

-- | A run of six graded trials a case, with these passes.
ofSix :: [Natural] -> Run
ofSix passed = ofCounts [CaseCounts {pass, fail = 6 - pass, error = 0} | pass <- passed]

-- | A run of first calls with these counts.
ofCounts :: [CaseCounts] -> Run
ofCounts counts =
    Run
        { suite = SuiteName "first"
        , mainCommit = Sha "1a2b3c4"
        , model = ModelId "claude-haiku-5-5"
        , client = ClientVersion "2.1.357"
        , casesTree = TreeId "5d6e7f8"
        , graderVersion = GraderVersion 1
        , cases =
            Map.fromList (zip (map (CaseId . tshow) [1 :: Int ..]) (map FirstCall counts))
        , tokens = Tokens {input = 0, cacheRead = 0, cacheWrite = 0, output = 0}
        }
