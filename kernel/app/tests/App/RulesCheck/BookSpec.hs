module App.RulesCheck.BookSpec (spec) where

import App.RulesCheck.Book (DeslopRun (..), Finding (..), RuleId (..), parseRun)
import Data.Foldable (for_)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a Deslop run" $ do
    it "reads each rule with a finding and each warning, behind any colour"
        . hedgehog
        $ do
            findings <- forAll (Gen.list (Range.linear 0 5) genFinding)
            warnings <- forAll (Gen.list (Range.linear 0 2) (("WARNING: " <>) <$> genWord))
            colour <- forAll genColour
            cover 5 "green" (null findings && null warnings)
            let broken = Set.fromList . map (Broken . RuleId . fst) $ findings
                out = Text.unlines . map (colour <>) $ warnings <> [verdict]
                err = Text.unlines . foldMap (printedFinding colour) $ findings
            cover 5 "a rule found twice or more" (Set.size broken < length findings)
            parseRun out err === Checked warnings broken

    it "reads a finding on an import Deslop cannot resolve as one of its rule" $
        for_ ["lib/a.nix", "lib/a#b.nix"] $ \path ->
            parseRun verdict ("# book#a-rule#" <> path <> "#unresolved#../gone.nix\n")
                `shouldBe` Checked [] (Set.singleton unresolved)

    it "judges nothing without a verdict on stdout, whatever stderr says" $
        parseRun
            "\ESC[94;1mChecking project: x\n\ESC[0m"
            ("\ESC[31mCould not load\n" <> verdict)
            `shouldBe` NotLoaded ("Checking project: x\nCould not load\n" <> verdict)
  where
    unresolved = Unresolved (RuleId "a-rule")

-- | A rule, and the module that breaks it.
genFinding :: Gen (Text, Text)
genFinding =
    (,)
        <$> Gen.element ["a-rule", "b-rule", "c-rule"]
        <*> Gen.element ["lib/a.nix", "Facts/Gaps/Api", "a # b#c.py"]

genWord :: Gen Text
genWord = Gen.text (Range.linear 1 8) Gen.alpha

genColour :: Gen Text
genColour = Gen.element ["", "\ESC[0m", "\ESC[31m", "\ESC[94;1m"]

printedFinding :: Text -> (Text, Text) -> [Text]
printedFinding colour (rule, broken) =
    [ colour <> "# book#" <> rule <> "#" <> broken
    , broken <> ":1"
    , "FIX: f\ESC[0m"
    , "---------"
    ]

verdict :: Text
verdict = "\9201  Checked 5 modules enforcing 3 rules in 10ms"
