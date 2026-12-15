-- | The ADR check on file sets: each reference form, stale line and index rule.
module Upgrader.AdrSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)
import Upgrader.Adr (checkAdrs, renderProblem)
import Upgrader.Detect.Item (adrDirs)
import Upgrader.Fixtures (pathOf)

spec :: Spec
spec = do
    describe "references" $ do
        it "pass when they name an existing ADR, by path or number" $
            problems
                ( current
                    <> [("README.md", "See docs/adr/0001-a.md and ADRs 0001, 0002 and 0002.\n")]
                )
                `shouldBe` []
        it "dangle when the path or number names no ADR" $
            problems
                (current <> [("x.nix", "# ADR 0007\n"), ("y.yml", "see docs/adr/0004-b.md\n")])
                `shouldBe` [ "x.nix:1: no such ADR: ADR 0007"
                           , "y.yml:1: no such ADR: docs/adr/0004-b.md"
                           ]
        it "resolve relative to the file's directory" $
            problems (current <> [("docs/harness/A.md", "[x](../adr/0009-z.md#top)\n")])
                `shouldBe` ["docs/harness/A.md:1: no such ADR: docs/adr/0009-z.md"]
        it "are not URLs, other dirs, three digits or ADR-FORMAT.md" $
            problems
                ( current
                    <> [
                           ( "a.md"
                           , "https://x.org/docs/adr/0009-z.md ADR-FORMAT.md 0003-q.md ADR 003\n"
                           )
                       ]
                )
                `shouldBe` []
    describe "an ADR's lines" $
        it "flag a Status line, a History heading and a supersede" $
            problems
                ( current
                    <> [("docs/adr/0003-c.md", "# C\n**Status:** done\n## History\nSuperseded by x\n")]
                    <> [
                           ( "docs/adr/0000-index.md"
                           , "- [A](0001-a.md)\n- [B](0002-b.md)\n- [C](0003-c.md)\n"
                           )
                       ]
                )
                `shouldBe` [ "docs/adr/0003-c.md:2: a Status line: an ADR states only its current decision"
                           , "docs/adr/0003-c.md:3: a History heading: an ADR states only its current decision"
                           , "docs/adr/0003-c.md:4: a supersede: an ADR states only its current decision"
                           ]
    describe "the index" $ do
        it "names every ADR, or each missing one is a problem" $
            problems [("docs/adr/0001-a.md", "# A\n"), ("docs/adr/0002-b.md", "# B\n")]
                `shouldBe` [ "docs/adr/0001-a.md: not in its directory's index, ADR 0000"
                           , "docs/adr/0002-b.md: not in its directory's index, ADR 0000"
                           ]
        it "holds iff it lists exactly the ADR files" . hedgehog $ do
            files <- forAll (Gen.subsequence [1 .. 30 :: Int])
            listed <- forAll (Gen.subsequence files)
            let tree = index listed : map adr files
            null (problems tree) === (listed == files)
    describe "the check" $ do
        it "dangles a number iff no ADR has it" . hedgehog $ do
            files <- forAll (Gen.subsequence [1 .. 30 :: Int])
            n <- forAll (Gen.int (Range.linear 1 30))
            let tree = index files : ("x.md", "ADR " <> number n <> "\n") : map adr files
            null (problems tree) === (n `elem` files)
        it "is the same whatever the order of the files" . hedgehog $ do
            tree <- forAll genTree
            shuffled <- forAll (Gen.shuffle tree)
            problems shuffled === problems tree
        it "finds nothing in a file with no reference" . hedgehog $ do
            tree <- forAll genTree
            text <-
                forAll (Gen.text (Range.linear 0 80) (Gen.element ("abc xyz.\n#-" :: String)))
            problems (("plain.txt", text) : tree) === problems tree

problems :: [(FilePath, Text)] -> [Text]
problems files = map renderProblem (checkAdrs adrDirs [(pathOf p, t) | (p, t) <- files])

-- | Two current ADRs and their index.
current :: [(FilePath, Text)]
current =
    [ ("docs/adr/0000-index.md", "- [A](0001-a.md)\n- [B](0002-b.md)\n")
    , ("docs/adr/0001-a.md", "# A\n")
    , ("docs/adr/0002-b.md", "# B\n")
    ]

adr :: Int -> (FilePath, Text)
adr n = ("docs/adr/" <> Text.unpack (number n) <> "-x.md", "# X\n")

index :: [Int] -> (FilePath, Text)
index ns =
    ( "docs/adr/0000-index.md"
    , Text.unlines ["- [X](" <> number n <> "-x.md)" | n <- ns]
    )

number :: Int -> Text
number n = Text.justifyRight 4 '0' (Text.pack (show n))

-- | ADRs, an index of some of them and files that reference some numbers.
genTree :: Gen [(FilePath, Text)]
genTree = do
    files <- Gen.subsequence [1 .. 12 :: Int]
    listed <- Gen.subsequence files
    refs <- Gen.list (Range.linear 0 4) (Gen.int (Range.linear 1 12))
    pure $
        index listed
            : map adr files
                <> [ ("r" <> show i <> ".md", "ADR " <> number n <> "\n")
                   | (i, n) <- zip [0 :: Int ..] refs
                   ]
