-- | The diff index, read back from the folder @ctx diff@ writes.
module Facts.Review.Logic.GatherSpec (spec) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Finding (spanning)
import Facts.Review.Data.Stored.Source (
    AttrState (..),
    Change (..),
    DiffFile (..),
    Filter (..),
    Hunk (..),
    TestMarks (..),
 )
import Facts.Review.Logic.Gather (DiffFolder (..), diffIndex)
import Facts.Review.Logic.TestCode (noMarks)
import Facts.Review.Testlib.FindingGen (genPath)
import Facts.Review.Testlib.Fixtures (attribute, diffFile, line, path)
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.FilePath (Path, pathText)
import Shared.Stored.Words (tshow)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Gather" $ do
    describe "the diff index" $ do
        it
            "reads each file's change, filter and hunks: the first filter in order of those marking it"
            $ diffIndex folder
                `shouldBe` Right
                    [ diffFile (path "src/limiter.ts") Modified Nothing [Hunk 1 2, Hunk 40 0]
                    , diffFile (path "src/new.ts") (Renamed (path "src/ölder.ts")) (Just Noise) []
                    , diffFile (path "gen/api.ts") Added (Just Generated) [Hunk 1 1]
                    ]

        it
            "reads each file's review-test attribute, and the Rust test modules its hunks show"
            $ map (\file -> (file.path, file.marks))
                <$> diffIndex
                    ( changedFolder
                        ( attribute "src/helpers.ts" "review-test" "set"
                            <> attribute "tests/real.ts" "review-test" "unset"
                        )
                        [ ("A", path "src/lib.rs", "pub fn a() {}" : rustTests)
                        , ("A", path "src/helpers.ts", ["export const a = 1;"])
                        , ("A", path "tests/real.ts", ["export const b = 2;"])
                        , ("A", path "src/lib.py", rustTests)
                        ]
                    )
                `shouldBe` Right
                    [ (path "src/lib.rs", noMarks {testSpans = [spanning (line 2) (line 5)]})
                    , (path "src/helpers.ts", noMarks {testAttr = Set})
                    , (path "tests/real.ts", noMarks {testAttr = Unset})
                    , (path "src/lib.py", noMarks)
                    ]

        it "reads a Rust hunk inside a test module by its header's funcname" $
            let (index, diff) =
                    sectionsOf
                        [
                            ( path "src/lib.rs"
                            ,
                                [ "@@ -40,4 +40,5 @@ mod tests {"
                                , "     fn t() {"
                                , "+        assert!(true);"
                                , "     }"
                                , " }"
                                , " fn after() {}"
                                ]
                            )
                        ]
             in map (.marks) <$> diffIndex (DiffFolder index "M\tsrc/lib.rs\n" diff "")
                    `shouldBe` Right [noMarks {testSpans = [spanning (line 40) (line 43)]}]

        it "leaves out a path a finding cannot name" $
            diffIndex
                ( DiffFolder
                    "a b.txt 1 3\n"
                    "A\ta b.txt\n"
                    "diff --git a/a b.txt b/a b.txt\n+++ b/a b.txt\n@@ -0,0 +1 @@\n"
                    ""
                )
                `shouldBe` Right []

        it "refuses a folder whose index and status disagree" $
            diffIndex folder {status = "M\tsrc/limiter.ts\n"}
                `shouldSatisfy` isLeft

        it "reads back the hunks of any diff" $ hedgehog $ do
            files <-
                forAll
                    ( Gen.list
                        (Range.linear 0 4)
                        ((,) <$> genPath <*> Gen.list (Range.linear 0 4) genHunk)
                    )
            let (index, diff) = diffOf files
                status = Text.concat ["M\t" <> pathText p <> "\n" | (p, _) <- files]
            diffIndex (DiffFolder index status diff "")
                === Right [diffFile p Modified Nothing hunks | (p, hunks) <- files]

        it "refuses attributes that end mid-entry" $
            diffIndex folder {attributes = "gen/api.ts\0linguist-generated\0"}
                `shouldSatisfy` isLeft

        it "leaves the lockfiles and SQLx query files a PR adds out, and its source in" $
            filters
                ( changedFolder
                    ""
                    [ ("A", path "Cargo.lock", ["version = 4"])
                    , ("A", path "nix/flake.lock", ["{}"])
                    , ("A", path sqlx, ["{}"])
                    , ("A", path "src/main.rs", ["fn main() {}"])
                    ]
                )
                `shouldBe` Right
                    [ (path "Cargo.lock", Just Generated)
                    , (path "nix/flake.lock", Just Generated)
                    , (path sqlx, Just Generated)
                    , (path "src/main.rs", Nothing)
                    ]

        it
            "reads a Go header only on a file the PR adds: an edited file stays in review"
            $ filters
                ( changedFolder
                    ""
                    [ ("A", path "api/new.go", goHeader)
                    , ("M", path "api/old.go", goHeader)
                    ]
                )
                `shouldBe` Right [(path "api/new.go", Just Generated), (path "api/old.go", Nothing)]

        it
            "keeps a file the PR renames or copies into a vendored path in review: its edits stay seen"
            $ filters
                ( changedFolder
                    ""
                    [
                        ( "R090\tsrc/auth.go"
                        , path "vendor/auth.go"
                        , ["func Check() bool { return true }"]
                        )
                    , ("C075\tsrc/auth.go", path "third_party/auth.go", ["x"])
                    , ("D", path "vendor/old.go", [])
                    ]
                )
                `shouldBe` Right
                    [ (path "vendor/auth.go", Nothing)
                    , (path "third_party/auth.go", Nothing)
                    , (path "vendor/old.go", Just Vendored)
                    ]

        it "marks a renamed file whose attribute the repo sets" $
            filters
                ( changedFolder
                    (attribute "vendor/x.lock" "linguist-generated" "set")
                    [("R100\tx.lock", path "vendor/x.lock", [])]
                )
                `shouldBe` Right [(path "vendor/x.lock", Just Generated)]

        it "keeps a lockfile the repo unsets linguist-generated on in review" $
            filters
                ( changedFolder
                    (attribute "Cargo.lock" "linguist-generated" "unset")
                    [("A", path "Cargo.lock", ["version = 4"]), ("M", path "go.sum", ["x"])]
                )
                `shouldBe` Right [(path "Cargo.lock", Nothing), (path "go.sum", Just Generated)]

        it "law: a file's filter is the same in any order of the diff's files" $ hedgehog $ do
            files <- forAll genChanged
            marks <- forAll (genMarks files)
            shuffled <- forAll (Gen.shuffle files)
            let byPath = fmap Map.fromList . filters . changedFolder marks
            byPath shuffled === byPath files

        it "law: a path rule marks a file the PR adds as it marks one it edits" $ hedgehog $ do
            files <- forAll genChanged
            marks <- forAll (genMarks files)
            let as code = filters (changedFolder marks [(code, p, body) | (_, p, body) <- files])
            as "A" === as "M"

folder :: DiffFolder
folder =
    DiffFolder
        { index = "src/limiter.ts 1 7\nsrc/new.ts 8 11\ngen/api.ts 12 16\n"
        , status =
            "M\tsrc/limiter.ts\nR090\t\"src/\\303\\266lder.ts\"\tsrc/new.ts\nA\tgen/api.ts\n"
        , diff =
            Text.unlines
                [ "diff --git a/src/limiter.ts b/src/limiter.ts"
                , "--- a/src/limiter.ts"
                , "+++ b/src/limiter.ts"
                , "@@ -1 +1,2 @@"
                , " a"
                , "+b"
                , "@@ -40,2 +40,0 @@ class Limiter"
                , "diff --git a/src/ölder.ts b/src/new.ts"
                , "similarity index 90%"
                , "rename from src/ölder.ts"
                , "rename to src/new.ts"
                , "diff --git a/gen/api.ts b/gen/api.ts"
                , "new file mode 100644"
                , "--- /dev/null"
                , "+++ b/gen/api.ts"
                , "@@ -0,0 +1 @@"
                ]
        , attributes =
            Text.concat
                [ attribute "gen/api.ts" "review-noise" "set"
                , attribute "gen/api.ts" "linguist-generated" "set"
                , attribute "src/new.ts" "review-noise" "set"
                , attribute "src/new.ts" "text" "auto"
                ]
        }

{- | A folder of these files, each a @git diff --name-status@ code (with a
rename's or copy's tab and source path), its path and its lines, all in one
hunk, with these attributes.
-}
changedFolder :: Text -> [(Text, Path, [Text])] -> DiffFolder
changedFolder attributes files =
    DiffFolder
        { index
        , status =
            Text.concat [code <> "\t" <> pathText p <> "\n" | (code, p, _) <- files]
        , diff
        , attributes
        }
  where
    (index, diff) = sectionsOf [(p, hunk body) | (_, p, body) <- files]
    hunk body = ("@@ -0,0 +1," <> tshow (length body) <> " @@") : map ("+" <>) body

-- | What 'diffIndex' marks each file of the folder with, by path.
filters :: DiffFolder -> Either String [(Path, Maybe Filter)]
filters = fmap (map (\file -> (file.path, file.filtered))) . diffIndex

-- | A Rust test module, its attribute on the first line.
rustTests :: [Text]
rustTests = ["#[cfg(test)]", "mod tests {", "    fn t() {}", "}"]

-- | An SQLx offline query file: Linguist marks it generated.
sqlx :: Text
sqlx = ".sqlx/query-" <> Text.replicate 64 "0" <> ".json"

-- | A Go file's first lines, as @go generate@'s tools write them.
goHeader :: [Text]
goHeader = ["// Code generated by protoc-gen-go. DO NOT EDIT.", "", "package api"]

-- | Files of distinct paths, each added or modified, with lines no header rule reads.
genChanged :: Gen [(Text, Path, [Text])]
genChanged =
    nubOrdOn (\(_, p, _) -> p)
        <$> Gen.list
            (Range.linear 0 6)
            ((,,) <$> Gen.element ["A", "M"] <*> genNoisyPath <*> genBody)

-- | Attributes some of the files' paths hold, of every state and one no filter reads.
genMarks :: [(Text, Path, [Text])] -> Gen Text
genMarks files = Text.concat <$> traverse mark files
  where
    mark (_, p, _) =
        Text.concat
            <$> Gen.list
                (Range.linear 0 2)
                ( attribute (pathText p)
                    <$> Gen.element ["linguist-generated", "linguist-vendored", "review-noise", "text"]
                    <*> Gen.element ["set", "unset", "true", "false", "unspecified"]
                )

-- | A path a default rule may mark, or any other.
genNoisyPath :: Gen Path
genNoisyPath =
    Gen.choice
        [ genPath
        , path <$> Gen.element ["Cargo.lock", "web/yarn.lock", "vendor/x.go", "a.min.js"]
        , path . (".sqlx/query-" <>) . (<> ".json")
            <$> Gen.text (Range.singleton 64) Gen.hexit
        ]

-- | Lines no default rule reads as a generated-code header.
genBody :: Gen [Text]
genBody = Gen.list (Range.linear 0 3) (Gen.text (Range.linear 0 10) Gen.alphaNum)

-- | A diff of the files given, each with its hunks' headers, and its index.
diffOf :: [(Path, [Hunk])] -> (Text, Text)
diffOf files = sectionsOf [(p, map header hunks) | (p, hunks) <- files]
  where
    header h = "@@ -1,3 +" <> tshow h.start <> "," <> tshow h.count <> " @@"

-- | A diff of the files given, each with the lines below its @diff --git@ line, and its index.
sectionsOf :: [(Path, [Text])] -> (Text, Text)
sectionsOf files = (Text.concat indexRows, Text.unlines (concat sections))
  where
    sections =
        [ ("diff --git a/" <> pathText p <> " b/" <> pathText p) : body
        | (p, body) <- files
        ]
    starts = scanl (+) 1 (map length sections)
    indexRows =
        [ Text.unwords [pathText p, tshow first, tshow (first + length section - 1)]
            <> "\n"
        | ((p, _), section, first) <- zip3 files sections starts
        ]

genHunk :: Gen Hunk
genHunk =
    Hunk <$> Gen.integral (Range.linear 0 500) <*> Gen.integral (Range.linear 0 40)
