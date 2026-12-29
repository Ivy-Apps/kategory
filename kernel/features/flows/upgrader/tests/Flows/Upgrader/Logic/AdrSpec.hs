-- | The ADR check on file sets: each reference form, stale line and index rule.
module Flows.Upgrader.Logic.AdrSpec (spec) where

import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as Text
import Flows.Upgrader.Logic.Adr (checkAdrs)
import Flows.Upgrader.Logic.Detect.Item (adrDirs)
import Flows.Upgrader.Testlib.Fixtures (pathOf)
import Flows.Upgrader.View.Adr (renderProblem)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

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
        it "dangle at any item of a list" $
            problems
                (current <> [("x.md", "ADRs 0001, 0007 and 0002, ADRs 0002 or 0008\n")])
                `shouldBe` ["x.md:1: no such ADR: ADR 0007", "x.md:1: no such ADR: ADR 0008"]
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
                ( withIndex
                    "- [A](0001-a.md)\n- [B](0002-b.md)\n- [C](0003-c.md)\nNext number: 0004.\n"
                    <> [
                           ( "docs/adr/0003-c.md"
                           , "# C\n**Status:** done\n## History\nSuperseded by x\n## Status\n"
                           )
                       ]
                )
                `shouldBe` [ "docs/adr/0003-c.md:2: a Status line: an ADR states only its current decision"
                           , "docs/adr/0003-c.md:3: a History heading: an ADR states only its current decision"
                           , "docs/adr/0003-c.md:4: a supersede: an ADR states only its current decision"
                           , "docs/adr/0003-c.md:5: a Status line: an ADR states only its current decision"
                           ]
    describe "the index" $ do
        it "names every ADR, or each missing one is a problem" $
            problems [("docs/adr/0001-a.md", "# A\n"), ("docs/adr/0002-b.md", "# B\n")]
                `shouldBe` [ "docs/adr/0001-a.md: not in its directory's index, ADR 0000"
                           , "docs/adr/0002-b.md: not in its directory's index, ADR 0000"
                           ]
        it "holds iff it lists exactly the ADR files" . hedgehog $ do
            files <- forAll (Gen.subsequence [1 .. 30 :: Int])
            listed <- forAll (Gen.choice [pure files, Gen.subsequence files])
            cover 30 "complete" (listed == files)
            cover 30 "incomplete" (listed /= files)
            let tree = index listed : map adr files
            null (problems tree) === (listed == files)
        it "gives no two ADRs in a directory one number" $
            problems
                ( withIndex
                    "- [A](0001-a.md)\n- [B](0002-b.md)\n- [C](0002-c.md)\nNext number: 0003.\n"
                    <> [ ("docs/adr/0002-c.md", "# C\n")
                       , ("docs/decisions/0000-index.md", "- [B](0002-b.md)\nNext number: 0003.\n")
                       , ("docs/decisions/0002-b.md", "# B\n")
                       ]
                )
                `shouldBe` ["docs/adr/0002-b.md: its number is also on docs/adr/0002-c.md"]
        it "counts no date-named file as an ADR, its year as no number" $
            problems
                (current <> [("docs/decisions/2024-03-01-x.md", "# X\n"), ("a.md", "ADR 2024\n")])
                `shouldBe` ["a.md:1: no such ADR: ADR 2024"]
        it "names a next number above every ADR in its directory" $
            map
                (problems . withIndex)
                [ "- [A](0001-a.md)\n- [B](0002-b.md)\n"
                , "- [A](0001-a.md)\n- [B](0002-b.md)\nNext number: 0002.\n"
                , "- [A](0001-a.md)\n- [B](0002-b.md)\nNext number: 0003.\n"
                ]
                `shouldBe` [ ["docs/adr/0000-index.md: no \"Next number: NNNN\" line"]
                           ,
                               [ "docs/adr/0000-index.md:3: the next number is not above the highest ADR, 0002"
                               ]
                           , []
                           ]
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
                forAll (Text.unlines <$> Gen.list (Range.linear 0 20) (Gen.element nearMisses))
            problems (("plain.txt", text) : tree) === problems tree

problems :: [(FilePath, Text)] -> [Text]
problems = map renderProblem . checkAdrs adrDirs . map (first pathOf)

-- | Two current ADRs and their index.
current :: [(FilePath, Text)]
current = withIndex "- [A](0001-a.md)\n- [B](0002-b.md)\nNext number: 0003.\n"

-- | ADRs 0001 and 0002, and an index of this text.
withIndex :: Text -> [(FilePath, Text)]
withIndex text =
    [ ("docs/adr/0000-index.md", text)
    , ("docs/adr/0001-a.md", "# A\n")
    , ("docs/adr/0002-b.md", "# B\n")
    ]

adr :: Int -> (FilePath, Text)
adr n = ("docs/adr/" <> Text.unpack (number n) <> "-x.md", "# X\n")

-- | An index listing these of 'adr''s files, its next number above them all.
index :: [Int] -> (FilePath, Text)
index ns =
    ( "docs/adr/0000-index.md"
    , Text.unlines
        (["- [X](" <> number n <> "-x.md)" | n <- ns] <> ["Next number: 0031."])
    )

number :: Int -> Text
number = Text.justifyRight 4 '0' . Text.pack . show

{- | Lines near a reference that hold none: three, five or glued digits, an
ADR word with no number, a path beside, below or outside an ADR directory or
with no slug, a date-named file, a URL.
-}
nearMisses :: [Text]
nearMisses =
    [ "ADR 001"
    , "ADR 00001"
    , "ADRs 0001x"
    , "ADR-0001"
    , "adr 0001"
    , "ADRs"
    , "0001"
    , "docs/adr/0001.md"
    , "docs/adr/0001-x.txt"
    , "docs/adr/sub/0001-x.md"
    , "docs/0001-x.md"
    , "docs/adrs/0001-x.md"
    , "docs/adr/2024-03-01-x.md"
    , "0001-x.md"
    , "https://x.org/docs/adr/0001-x.md"
    ]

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
