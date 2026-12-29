-- | The printed report.
module Flows.Upgrader.View.DetectSpec (spec) where

import Flows.Upgrader.Logic.Detect (detect)
import Flows.Upgrader.Testlib.DetectGen (fromRaw, genPermuted, genRawTree)
import Flows.Upgrader.View.Detect (render)
import Hedgehog (forAll, (===))
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "the report"
        . it "is the same bytes whatever the order of git's paths and the reads"
        . hedgehog
        $ do
            raw <- forAll genRawTree
            permuted <- forAll (genPermuted raw)
            render (detect (fromRaw permuted)) === render (detect (fromRaw raw))
