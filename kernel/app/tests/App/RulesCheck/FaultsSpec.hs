module App.RulesCheck.FaultsSpec (spec) where

import App.RulesCheck.Book (DeslopRun (..), RuleId (..))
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
            faultProblems rules green runs === []

        it "name a rule with no fault" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            bare <- forAll (Gen.element (Set.toList rules))
            cover 5 "it was the only rule" (Set.size rules == 1)
            let problems = faultProblems rules green (filter ((/= bare) . (.rule) . fst) runs)
            annotateShow problems
            assert (bare.text <> " has no planted fault" `elem` problems)

        it "name a fault with no rule" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            gone <- forAll (Gen.element (Set.toList rules))
            faultProblems (Set.delete gone rules) green runs
                === ["there is no rule" | Set.size rules == 1]
                    <> [gone.text <> " has a planted fault and is no rule"]

        it "name a fault its rule stays green on, though another rule is red" . hedgehog $ do
            rules <- forAll genRules
            runs <- forAll (genRuns rules)
            blind <- forAll (Gen.element (Set.toList rules))
            others <- forAll (Gen.subset rules)
            let red = Set.delete blind others
            cover 20 "another rule is red" (not (Set.null red))
            faultProblems rules green ((faultOf blind, Checked [] red) : runs)
                === [blind.text <> " stayed green on + a.nix"]

        it "name an empty set of rules and of faults" $
            faultProblems Set.empty green []
                `shouldBe` ["there is no rule", "there is no planted fault"]

        it "name what is wrong on the unplanted tree" $
            map
                (\clean -> faultProblems (Set.singleton rule) clean [(faultOf rule, redOn rule)])
                [ Checked ["WARNING: x"] Set.empty
                , Checked [] (Set.singleton rule)
                , NotLoaded "why"
                ]
                `shouldBe` [ ["the unplanted tree warns: WARNING: x"]
                           , ["a is red on the unplanted tree"]
                           , ["the rules did not load on the unplanted tree:\nwhy"]
                           ]

        it "name a fault whose rules did not load" $
            faultProblems (Set.singleton rule) green [(faultOf rule, NotLoaded "why")]
                `shouldBe` ["the rules did not load on + a.nix:\nwhy"]

    describe "a planted tree" $ do
        it "writes imports as the file's language does, and a text as it is" $
            files unplanted
                `shouldBe` Right
                    [ ("app/state/Main.hs", "module Main where\n")
                    ,
                        ( "features/gaps/Facts/Gaps/Api.hs"
                        , "module Facts.Gaps.Api where\nimport Data.Text\n"
                        )
                    , ("lib/a.nix", "[ ./b.nix ../c ]\n")
                    , ("x.cabal", "name: x\n")
                    ]
        it "swaps, adds and removes files" $
            [files (`planted` fault) | Right fault <- map decoded [swap, removal]]
                `shouldBe` [ Right
                                [ ("app/state/Main.hs", "module Main where\n")
                                ,
                                    ( "features/gaps/Facts/Gaps/Api.hs"
                                    , "module Facts.Gaps.Api where\nimport Data.Text\n"
                                    )
                                , ("lib/a.nix", "[  ]\n")
                                , ("lib/b.nix", "{ }")
                                , ("x.cabal", "name: x\n")
                                ]
                           , Right
                                [ ("app/state/Main.hs", "module Main where\n")
                                ,
                                    ( "features/gaps/Facts/Gaps/Api.hs"
                                    , "module Facts.Gaps.Api where\nimport Data.Text\n"
                                    )
                                , ("x.cabal", "name: x\n")
                                ]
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

    it "refuses a fault that removes a file the tree lacks" $
        parseEither
            (parseJSON @FaultSet)
            ( object
                [ "tree" .= tree
                , "faults" .= [object ["rule" .= text "a", "remove" .= text "gone"]]
                ]
            )
            `shouldSatisfy` isLeft
  where
    rule = RuleId "a"
    decoded :: (FromJSON a) => Text -> Either String a
    decoded = eitherDecodeStrictText
    files make = do
        set <-
            parseEither parseJSON (object ["tree" .= tree, "faults" .= ([] :: [Value])])
        pure [(path.toFilePath, content) | (path, content) <- Map.toList (make set)]
    swap = "{\"rule\": \"a\", \"add\": {\"lib/a.nix\": [], \"lib/b.nix\": \"{ }\"}}"
    removal = "{\"rule\": \"a\", \"remove\": \"lib/a.nix\"}"
    text = id :: Text -> Text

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

redOn :: RuleId -> DeslopRun
redOn = Checked [] . Set.singleton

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
    traverse
        ( \rule ->
            (\others -> (faultOf rule, Checked [] (Set.insert rule others)))
                <$> Gen.subset rules
        )
        order
