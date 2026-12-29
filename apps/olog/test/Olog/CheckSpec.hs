module Olog.CheckSpec (spec) where

import Control.Arrow ((&&&))
import Data.ByteString qualified as ByteString
import Data.Function (on)
import Data.List (tails)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Hedgehog (assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Olog.Check
import Olog.D2 (Arrow (..), parseOlog)
import Olog.Gen (genArrows, withTitle)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Test.Hspec.Golden (Golden (..), defaultGolden)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the report of a lab olog" $ fixture "08b-levels"

    describe "the report" $ do
        it "reads each arrow as a sentence" $
            sections "## arrow sentences" diamond
                `shouldBe` [ "- a run has a step"
                           , "- a run has a log"
                           , "- a step folds to a state"
                           , "- a log folds to a state"
                           ]

        it "checks each label for a/an and trailing punctuation" $
            sections
                "## labels"
                [ "a: \"an idea\" {class: type}"
                , "b: \"the plan.\" {class: type}"
                , "c: \"a\\nset\" {class: type}"
                ]
                `shouldBe` [ "- a: starts a/an=True ends-punct=False"
                           , "- b: starts a/an=False ends-punct=True"
                           , "- c: starts a/an=True ends-punct=False"
                           ]

        it "lists each shared label once, line breaks read as spaces" $
            sections
                "## duplicate"
                [ "a: \"a run\" {class: type}"
                , "b: \"a\\nrun\" {class: type}"
                , "c: \"a run\" {class: type}"
                , "d: \"a step\" {class: type}"
                ]
                `shouldBe` ["- a run"]

        it "names a box by the lines above its type and its formula" $
            check
                [ "a: \"a state\\n:: Map (K, V)\\nin memory\" {class: type}"
                , "b: \"a\\nstep\\n= f x.\" {class: type}"
                , "a -> b: \"folds to\\nfoldM\" {class: aspect}"
                ]
                `shouldBe` Text.unlines
                    [ "boxes 2, arrows 1"
                    , "## arrow sentences"
                    , "- a state folds to foldM a step"
                    , "## labels"
                    , "- a: starts a/an=True ends-punct=False"
                    , "- b: starts a/an=True ends-punct=False"
                    , "## duplicate labels"
                    , "## parallel path pairs up to length 4"
                    ]

        it "never shows a type or formula line in a box's name" $ hedgehog $ do
            above <- forAll (Gen.list (Range.linear 0 3) (genLine ["", "a = "]))
            marked <- forAll (genLine ["::", " ::", "=", "= "])
            below <- forAll (Gen.list (Range.linear 0 3) (genLine ["", "::"]))
            let label = Text.intercalate "\\n" (above <> [marked] <> below)
            sections
                "## arrow"
                [ "a: \"" <> label <> "\" {class: type}"
                , "b: \"an end\" {class: type}"
                , "a -> b: \"has\" {class: aspect}"
                ]
                === ["- " <> Text.unwords above <> " has an end"]

        it "pairs the two paths of a diamond" $
            sections "## parallel" diamond
                `shouldBe` [ "- a run → has → a step → folds to → a state"
                           , "  vs a run → has → a log → folds to → a state"
                           ]

        it "reads a reversed arrow as the same function as the forward one" $
            check reversedDiamond `shouldBe` check diamond

        it "pairs no walk that goes back and forth" $
            sections
                "## parallel"
                [ "a: \"an idea\" {class: type}"
                , "b: \"a plan\" {class: type}"
                , "a -> b: \"has\" {class: aspect}"
                , "b -> a: \"specifies\" {class: aspect}"
                ]
                `shouldBe` []

    describe "the parallel pairs" $ do
        it "share their start and end, and differ" $ hedgehog $ do
            arrows <- forAll genArrows
            let pairs = parallelPairs maxPathArrows arrows
            cover 20 "has a pair" (not (null pairs))
            assert $ all (\(a, b) -> sameEnds a b && a /= b) pairs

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
    genLine starts =
        (<>)
            <$> Gen.element starts
            <*> Gen.text (Range.linear 1 5) (Gen.element @[] "ab(,) ")
    diamond =
        [ "r: \"a run\" {class: type}"
        , "s: \"a step\" {class: type}"
        , "l: \"a log\" {class: type}"
        , "t: \"a state\" {class: type}"
        , "r -> s: \"has\" {class: aspect}"
        , "r -> l: \"has\" {class: aspect}"
        , "s -> t: \"folds to\" {class: aspect}"
        , "l -> t: \"folds to\" {class: aspect}"
        ]
    -- the diamond with its folds written from the state's side
    reversedDiamond =
        take 6 diamond
            <> [ "t <- s: \"folds to\" {class: aspect}"
               , "t <- l: \"folds to\" {class: aspect}"
               ]
    sameEnds = (==) `on` (pathStart &&& pathEnd)
    chained steps =
        and (zipWith (\a b -> a.target == b.source) steps (drop 1 steps))
    boxesOf path =
        pathStart path : map (.target) (NonEmpty.toList (pathArrows path))
    distinct boxes = and [box `notElem` later | box : later <- tails boxes]

-- | The golden of the report on @test/fixtures/<name>@.
fixture :: String -> Spec
fixture name = do
    source <-
        runIO . fmap decodeUtf8 . ByteString.readFile $
            "test/fixtures/" <> name <> "/olog.d2"
    it name $
        golden
            ("check-" <> name <> ".txt")
            (either (Text.pack . show) report . parseOlog $ source)
  where
    golden file output =
        (defaultGolden file (Text.unpack output))
            { goldenFile = path
            , actualFile = Just (path <> ".actual")
            , failFirstTime = True
            }
      where
        path = "test/golden/" <> file

-- | The report on a title and these lines.
check :: [Text] -> Text
check = either (error . show) report . parseOlog . withTitle

-- | The lines of 'check' under the heading that starts with @heading@.
sections :: Text -> [Text] -> [Text]
sections heading =
    takeWhile (not . ("## " `Text.isPrefixOf`))
        . drop 1
        . dropWhile (not . (heading `Text.isPrefixOf`))
        . Text.lines
        . check
