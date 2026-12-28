module App.RulesCheck.AliveSpec (spec) where

import App.RulesCheck.Alive (aliveProblems, askingBook, questions)
import App.RulesCheck.Book (
    Book (..),
    DeslopRun (..),
    Finding (..),
    Pattern (..),
    Rule (..),
    RuleId (..),
 )
import Data.Aeson.Types (parseEither, parseJSON)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the live patterns of a rule set" $ do
    it "are no problem when each names a module" . hedgehog $ do
        rules <- forAll genRules
        problemsAmong (patternsOf rules) rules === []

    it "name each rule whose target or forbidden pattern matches nothing" . hedgehog $ do
        rules <- forAll genRules
        dead <- forAll . Gen.element . Set.toList . patternsOf $ rules
        let targeting = [rule | rule <- rules, rule.target == dead]
            forbidding = [rule | rule <- rules, dead `elem` rule.forbids]
            live = Set.delete dead (patternsOf rules)
        cover 20 "a target" . not . null $ targeting
        cover 20 "a forbidden pattern" . not . null $ forbidding
        Set.fromList (problemsAmong live rules)
            === Set.fromList
                ( [ rule.id.text <> ": target " <> dead.text <> " names no module"
                  | rule <- targeting
                  ]
                    <> [ rule.id.text <> ": forbids " <> dead.text <> " names no module"
                       | rule <- forbidding
                       ]
                )

    it "are a problem when there is no rule" $
        problemsAmong Set.empty [] `shouldBe` ["there is no rule to ask about"]

    it "are a problem when the asking rules do not load" $
        aliveProblems (questions [aRule]) (NotLoaded "why")
            `shouldBe` ["the asking rules did not load:\nwhy"]

    it "include a forbidden folder only an exclude names, and no package's module" $
        asked
            [ aRule
                { exclude = [Pattern "App/**"]
                , forbids = map Pattern ["App/**", "Effectful/**", "**/*Spec"]
                }
            ]
            `shouldBe` [("Facts/**", ["App/**"]), ("App/**", []), ("**/*Spec", [])]

    it "ask a forbidden pattern with a star for each name" $
        asked [aRule {forbids = [Pattern "{{Rank}}/{{Feature}}/View/**"]}]
            `shouldBe` [("Facts/**", []), ("*/*/View/**", [])]

    it "leave out a ban's target, and keep that of a rule that wants a module" $
        map
            (map fst . asked)
            [ [aRule {exists = [Pattern "put-it-elsewhere"]}]
            , [aRule {exists = [Pattern "Facts/Api"]}]
            ]
            `shouldBe` [[], ["Facts/**"]]

aRule :: Rule
aRule =
    Rule
        { id = RuleId "a"
        , target = Pattern "Facts/**"
        , exclude = []
        , forbids = []
        , exists = []
        }

-- | The target and excludes of each rule of the asking book.
asked :: [Rule] -> [(Text, [Text])]
asked rules = [(rule.target.text, map (.text) rule.exclude) | rule <- askingRules rules]

askingRules :: [Rule] -> [Rule]
askingRules =
    either error (.rules) . parseEither (parseJSON @Book) . askingBook . questions

{- | The problems on a tree where these patterns alone name a module: there
Deslop finds each rule that targets one.
-}
problemsAmong :: Set Pattern -> [Rule] -> [Text]
problemsAmong live rules =
    aliveProblems (questions rules) . Checked [] $
        Set.fromList
            [Broken rule.id | rule <- askingRules rules, Set.member rule.target live]

patternsOf :: [Rule] -> Set Pattern
patternsOf = foldMap (\rule -> Set.fromList (rule.target : rule.forbids))

-- | Rules over our own folders, with ids of their own.
genRules :: Gen [Rule]
genRules = do
    ids <- Gen.set (Range.linear 1 5) (Gen.element ["a", "b", "c", "d", "e", "f"])
    traverse (genRule . RuleId) (Set.toList ids)

genRule :: RuleId -> Gen Rule
genRule name = do
    target <- genPattern
    forbids <- Gen.list (Range.linear 0 3) genPattern
    pure
        aRule
            { id = name
            , target
            , forbids
            , exclude = map (Pattern . (<> "/**")) ["Facts", "Run", "App"]
            }

genPattern :: Gen Pattern
genPattern =
    Pattern
        <$> Gen.element ["Facts/**", "Run/*", "App/Shell", "**/*Spec", "*/*/Api"]
