module Processes.Evals.Data.Derived.RunSpec (spec) where

import Hedgehog (Gen)
import Processes.Evals.Data.Derived.Run (CaseCounts (..), Tally (..))
import Processes.Evals.Testlib.Laws (sumsLawfully)
import Processes.Evals.Testlib.RunGen (genTokens, upTo)
import Test.Hspec (Spec, describe)

spec :: Spec
spec = do
    describe "Tally" (sumsLawfully genTally)
    describe "Tokens" (sumsLawfully genTokens)
    describe "CaseCounts" (sumsLawfully genCaseCounts)

genTally :: Gen Tally
genTally = Tally <$> upTo 100 <*> upTo 100

genCaseCounts :: Gen CaseCounts
genCaseCounts = CaseCounts <$> upTo 100 <*> upTo 100 <*> upTo 100
