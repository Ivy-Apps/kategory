module Processes.Evals.Logic.ReviewRunSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api
import Processes.Evals.Testlib.Reviews
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "reviewRun" $ do
        it "counts each side of a pair as a case, a trial that is not there as an error" $
            ( runOn
                (pairOf "loop" (tried [found, stopped]) (tried [quiet, quiet, found]) :| [])
            ).cases
                `shouldBe` Map.fromList
                    [ (CaseId "loop/bug", CaseCounts {pass = 1, fail = 1, error = 1})
                    , (CaseId "loop/twin", CaseCounts {pass = 2, fail = 1, error = 0})
                    ]

        it "sums the tokens of every trial" $
            (runOn (tenPairs [found] [quiet])).tokens
                `shouldBe` Tokens {input = 200, cacheRead = 140, cacheWrite = 40, output = 100}

        it "reads back as it was written, whatever trials came back" . hedgehog $ do
            bug <- forAll genTrials
            twin <- forAll genTrials
            let run = runOn (tenPairs bug twin)

            decodeRun (encodeRun run) === Right run

    describe "pairScore" $
        it "gives a full run no verdict once a side holds a trial that nobody asked for" $ do
            let full = tenPairs [found, found, found] [quiet, quiet, quiet]
                extra =
                    pairOf "p0" (tried [found, found, found, found]) (tried [quiet, quiet, quiet])

            barVerdict (foldMap pairScore full) `shouldBe` Pass
            barVerdict (foldMap pairScore (extra :| drop 1 (foldMap pure full)))
                `shouldBe` NoVerdict

    describe "ofSide" $
        it "keeps the cases of that side alone" $
            Map.keys (ofSide "bug" (runOn (pairOf "debug" mempty mempty :| []))).cases
                `shouldBe` [CaseId "debug/bug"]
  where
    runOn = reviewRun (SuiteName "reviewer") reviewMeta

genTrials :: Gen [ReviewTrial]
genTrials = Gen.list (Range.linear 0 4) (Gen.element [found, quiet, stopped])
