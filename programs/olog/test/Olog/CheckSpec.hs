module Olog.CheckSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Hedgehog (assert, cover, forAll)
import Olog.Check
import Olog.D2 (Arrow (..), parseOlog)
import Olog.Gen (genArrows, withHeader)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Test.Hspec.Golden (Golden (..), defaultGolden)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the report of a lab olog" $
        traverse_
            fixture
            [ "03-kategory-harness"
            , "08b-levels"
            , "12b-review-information-flow"
            , "13-engineer-review-loop"
            ]

    describe "the report" $ do
        it "reads each aspect as a sentence, not a fact's ✓" $
            sections "## arrow sentences" (check diamond)
                `shouldBe` [ "- a run has a step"
                           , "- a run has a log"
                           , "- a step folds to a state"
                           , "- a log folds to a state"
                           ]

        it "checks each label for a/an and trailing punctuation" $
            sections
                "## labels"
                ( check
                    [ "a: \"an idea\" {class: type}"
                    , "b: \"the plan.\" {class: type}"
                    , "c: \"a\\nset\" {class: type}"
                    ]
                )
                `shouldBe` [ "- a: starts a/an=True ends-punct=False"
                           , "- b: starts a/an=False ends-punct=True"
                           , "- c: starts a/an=True ends-punct=False"
                           ]

        it "lists each shared label once, line breaks read as spaces" $
            sections
                "## duplicate"
                ( check
                    [ "a: \"a run\" {class: type}"
                    , "b: \"a\\nrun\" {class: type}"
                    , "c: \"a run\" {class: type}"
                    , "d: \"a step\" {class: type}"
                    ]
                )
                `shouldBe` ["- a run"]

        it "pairs the two paths of a diamond" $
            sections "## parallel" (check diamond)
                `shouldBe` [ "- a run → has → a step → folds to → a state"
                           , "  vs a run → has → a log → folds to → a state"
                           ]

        it "reads a reversed arrow as the same function as the forward one" $
            check reversedDiamond `shouldBe` check diamond

        it "pairs no walk that goes back and forth" $
            sections
                "## parallel"
                ( check
                    [ "a: \"an idea\" {class: type}"
                    , "b: \"a plan\" {class: type}"
                    , "a -> b: \"has\" {class: aspect}"
                    , "b -> a: \"specifies\" {class: aspect}"
                    ]
                )
                `shouldBe` []

    describe "the parallel pairs" $ do
        it "share their start and end, and differ" $ hedgehog $ do
            arrows <- forAll genArrows
            let pairs = parallelPairs maxPathArrows arrows
            cover 20 "has a pair" (not (null pairs))
            assert $
                and
                    [ pathStart a == pathStart b
                        && pathEnd a == pathEnd b
                        && a /= b
                    | (a, b) <- pairs
                    ]

        it "are made of simple paths of at most the depth" $ hedgehog $ do
            arrows <- forAll genArrows
            let paths = simplePaths maxPathArrows arrows
            cover 20 "has a path longer than 1" $
                any ((> 1) . NonEmpty.length . pathArrows) paths
            assert $
                and
                    [ length steps <= maxPathArrows
                        && chained steps
                        && distinct (boxesOf path)
                    | path <- paths
                    , let steps = NonEmpty.toList (pathArrows path)
                    ]
  where
    diamond =
        [ "r: \"a run\" {class: type}"
        , "s: \"a step\" {class: type}"
        , "l: \"a log\" {class: type}"
        , "t: \"a state\" {class: type}"
        , "r -> s: \"has\" {class: aspect}"
        , "r -> l: \"has\" {class: aspect}"
        , "s -> t: \"folds to\" {class: aspect}"
        , "l -> t: \"folds to\" {class: aspect}"
        , "r -> t: \"✓\" {class: check}"
        ]
    -- the diamond with its folds written from the state's side
    reversedDiamond =
        take 6 diamond
            <> [ "t <- s: \"folds to\" {class: aspect}"
               , "t <- l: \"folds to\" {class: aspect}"
               , "r -> t: \"✓\" {class: check}"
               ]
    chained steps =
        and (zipWith (\a b -> a.target == b.source) steps (drop 1 steps))
    boxesOf path =
        pathStart path : map (.target) (NonEmpty.toList (pathArrows path))
    distinct = \case
        [] -> True
        x : xs -> x `notElem` xs && distinct xs

-- | The golden of @olog check@ on @test/fixtures/<name>.d2@.
fixture :: String -> Spec
fixture name = do
    source <-
        runIO (decodeUtf8 <$> ByteString.readFile ("test/fixtures/" <> name <> ".d2"))
    it name $
        golden
            ("check-" <> name <> ".txt")
            (either (Text.pack . show) report (parseOlog source))
  where
    golden file output =
        (defaultGolden file (Text.unpack output))
            { goldenFile = path
            , actualFile = Just (path <> ".actual")
            , failFirstTime = True
            }
      where
        path = "test/golden/" <> file

-- | The report on the header and these body lines.
check :: [Text] -> Text
check lines' = case parseOlog (withHeader lines') of
    Right olog -> report olog
    Left refusal -> error (show refusal)

-- | The lines under the report's heading that starts with @heading@.
sections :: Text -> Text -> [Text]
sections heading =
    takeWhile (not . ("## " `Text.isPrefixOf`))
        . drop 1
        . dropWhile (not . (heading `Text.isPrefixOf`))
        . Text.lines
