module Processes.Relay.Logic.FlagsSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Relay.Data.Derived.Backend (FlagValue (..), When (..))
import Processes.Relay.Data.Derived.Environment (
    Name,
    knownName,
    nameBytes,
 )
import Processes.Relay.Logic.Flags (flagArguments)
import Shared.Stored.StepArtifact (knownNonBlank)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
-- Enough runs that no seed falls under a floor by chance.
spec = modifyMaxSuccess (const 400) . describe "the next agent's flags" $ do
    it "adds a flag once, however many of its variables are set" . hedgehog $ do
        names <-
            forAll (Gen.nonEmpty (Range.constant 1 4) (Gen.element [phone, bridge, mode]))
        set <- forAll (Gen.subsequence (NonEmpty.toList names))

        let environment = [(nameBytes name, "1") | name <- set]

        cover 10 "several are set" (length set > 1)
        cover 10 "none is set" (null set)
        with "--remote-control" (FromSessionName (AnyOf names)) environment
            === if null set then [] else ["--remote-control", "10x · relay"]

    it "always adds the flag whose rule always holds" $
        with "--name" (FromSessionName Always) []
            `shouldBe` ["--name", "10x · relay"]

    it "gives a flag its variable's value" $
        with "--permission-mode" (FromVariable (mode :| [])) [(nameBytes mode, "auto")]
            `shouldBe` ["--permission-mode", "auto"]

    it "takes the first variable that holds a value" $
        with
            "--permission-mode"
            (FromVariable (phone :| [bridge, mode]))
            [(nameBytes mode, "plan"), (nameBytes bridge, "auto"), (nameBytes phone, "")]
            `shouldBe` ["--permission-mode", "auto"]

    it "adds no flag for an empty variable" $
        with "--permission-mode" (FromVariable (mode :| [])) [(nameBytes mode, "")]
            `shouldBe` []

    it "counts an empty variable as not set" $
        with
            "--remote-control"
            (FromSessionName (AnyOf (bridge :| [])))
            [(nameBytes bridge, "")]
            `shouldBe` []
  where
    with flag value =
        flagArguments
            (Map.singleton (knownNonBlank flag) value)
            (knownNonBlank "10x · relay")

phone, bridge, mode :: Name
phone = knownName "PHONE"
bridge = knownName "BRIDGE"
mode = knownName "MODE"
