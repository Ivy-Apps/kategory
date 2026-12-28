module App.RulesCheck.FaultsSpec (spec) where

import App.RulesCheck.Book (DeslopRun (..), Finding (..), RuleId (..))
import App.RulesCheck.Faults (
    Fault (..),
    FaultSet (..),
    TreePath (toFilePath),
    faultProblems,
    planted,
    unplanted,
 )
import Data.Aeson (FromJSON, Value, eitherDecodeStrictText, object, (.=))
import Data.Aeson.Types (parseEither, parseJSON)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the problems of a fault set" $ do
        it "are none when each rule has a fault that turns it red" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            cover 20 "a rule with two faults" (length runs > Set.size rules)
            faultProblems (Set.toList rules) green runs === []

        it "name a rule with no fault" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            bare <- forAll . Gen.element . Set.toList $ rules
            cover 5 "it was the only rule" (Set.size rules == 1)
            let problems =
                    faultProblems (Set.toList rules) green (filter ((/= bare) . (.rule) . fst) runs)
            annotateShow problems
            assert (bare.text <> " has no planted fault" `elem` problems)

        it "name a fault with no rule" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            gone <- forAll . Gen.element . Set.toList $ rules
            faultProblems (Set.toList (Set.delete gone rules)) green runs
                === ["there is no rule" | Set.size rules == 1]
                    <> [gone.text <> " has a planted fault and is no rule"]

        it "name a fault its rule stays green on, though another rule is red" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            blind <- forAll . Gen.element . Set.toList $ rules
            others <- forAll (Gen.subset rules)
            let red = Set.delete blind others
            cover 20 "another rule is red" . not . Set.null $ red
            faultProblems (Set.toList rules) green ((faultOf blind, redOn red) : runs)
                === [blind.text <> " stayed green on + a.nix"]

        it "name a fault only an import Deslop cannot resolve speaks for" $
            faultProblems
                [rule]
                green
                [(faultOf rule, Checked [] unresolved)]
                `shouldBe` ["a stayed green on + a.nix"]

        it "name an id that several rules use, once" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            shared <- forAll . Gen.element . Set.toList $ rules
            more <- forAll . Gen.int $ Range.linear 1 3
            ids <- forAll . Gen.shuffle $ replicate more shared <> Set.toList rules
            faultProblems ids green runs
                === [shared.text <> " is the id of more than one rule"]

        it "name an empty set of rules and of faults" $
            faultProblems [] green []
                `shouldBe` ["there is no rule", "there is no planted fault"]

        it "name what is wrong on the unplanted tree" $
            map
                ( \clean -> faultProblems [rule] clean [(faultOf rule, redOn (Set.singleton rule))]
                )
                [ Checked ["WARNING: x"] Set.empty
                , redOn (Set.singleton rule)
                , Checked [] unresolved
                , NotLoaded "why"
                ]
                `shouldBe` [ ["the unplanted tree warns: WARNING: x"]
                           , ["a is red on the unplanted tree"]
                           , ["a meets an unresolved import on the unplanted tree"]
                           , ["the rules did not load on the unplanted tree:\nwhy"]
                           ]

        it "name a fault whose rules did not load" $
            faultProblems [rule] green [(faultOf rule, NotLoaded "why")]
                `shouldBe` ["the rules did not load on + a.nix:\nwhy"]

    describe "a planted tree" $ do
        it "writes imports as the file's language does, and a text as it is" $
            files unplanted
                `shouldBe` Right [mainFile, apiFile, ("lib/a.nix", "[ ./b.nix ../c ]\n"), cabalFile]
        it "swaps, adds and removes files" $
            [files (`planted` fault) | Right fault <- map decoded [swap, removal]]
                `shouldBe` [ Right
                                [ mainFile
                                , apiFile
                                , ("lib/a.nix", "[  ]\n")
                                , ("lib/b.nix", "{ }")
                                , cabalFile
                                ]
                           , Right [mainFile, apiFile, cabalFile]
                           ]

    it "refuses a fault that adds and removes, does neither, or leaves the tree" $
        map
            (decoded @Fault)
            [ "{\"rule\": \"a\"}"
            , "{\"rule\": \"a\", \"add\": {}, \"remove\": \"x\"}"
            , "{\"rule\": \"a\", \"remove\": \"../x\"}"
            , "{\"rule\": \"a\", \"add\": {\"/x\": []}}"
            ]
            `shouldSatisfy` all isLeft

    it "refuses a key it does not know, in a fault or beside the faults" $ do
        decoded @Fault "{\"rule\": \"a\", \"add\": {}, \"removes\": \"x\"}"
            `shouldBe` Left "Error in $: unknown key: removes"
        decoded @FaultSet "{\"tree\": {}, \"faults\": [], \"fautls\": []}"
            `shouldBe` Left "Error in $: unknown key: fautls"

    it "refuses a fault that removes a file the tree lacks" $
        faultSet [object ["rule" .= ("a" :: Text), "remove" .= ("gone" :: Text)]]
            `shouldSatisfy` isLeft
  where
    rule = RuleId "a"
    unresolved = Set.singleton (Unresolved rule)
    decoded :: (FromJSON a) => Text -> Either String a
    decoded = eitherDecodeStrictText
    files make = do
        set <- faultSet []
        pure [(path.toFilePath, content) | (path, content) <- Map.toList (make set)]
    swap = "{\"rule\": \"a\", \"add\": {\"lib/a.nix\": [], \"lib/b.nix\": \"{ }\"}}"
    removal = "{\"rule\": \"a\", \"remove\": \"lib/a.nix\"}"
    mainFile = ("app/state/Main.hs", "module Main where\n")
    apiFile =
        ( "features/gaps/Facts/Gaps/Api.hs"
        , "module Facts.Gaps.Api where\nimport Data.Text\n"
        )
    cabalFile = ("x.cabal", "name: x\n")

faultSet :: [Value] -> Either String FaultSet
faultSet faults = parseEither parseJSON (object ["tree" .= tree, "faults" .= faults])

tree :: Value
tree =
    object
        [ "features/gaps/Facts/Gaps/Api.hs" .= ["Data.Text" :: Text]
        , "app/state/Main.hs" .= ([] :: [Text])
        , "lib/a.nix" .= ["./b.nix", "../c" :: Text]
        , "x.cabal" .= ("name: x\n" :: Text)
        ]

green :: DeslopRun
green = Checked [] Set.empty

-- | A run that finds a broken module for each of these rules.
redOn :: Set RuleId -> DeslopRun
redOn = Checked [] . Set.map Broken

-- | A fault of the rule that adds @a.nix@.
faultOf :: RuleId -> Fault
faultOf rule =
    either error id . eitherDecodeStrictText $
        "{\"rule\": \"" <> rule.text <> "\", \"add\": {\"a.nix\": []}}"

genRules :: Gen (Set RuleId)
genRules = Gen.set (Range.linear 1 5) (RuleId . Text.singleton <$> Gen.enum 'a' 'h')

-- | One fault or more for each rule, in any order, that turns it and maybe others red.
genRuns :: Set RuleId -> Gen [(Fault, DeslopRun)]
genRuns rules = do
    again <- Gen.subset rules
    order <- Gen.shuffle (Set.toList rules <> Set.toList again)
    traverse run order
  where
    run rule = do
        others <- Gen.subset rules
        pure (faultOf rule, redOn (Set.insert rule others))
