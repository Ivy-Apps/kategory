module State.Review.TestCodeSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, eval, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Review.Finding (
    Lines,
    Location (..),
    Path,
    lineNumber,
    linesEnd,
    linesStart,
    locationPath,
    parsePath,
    spanning,
 )
import State.Review.FindingGen (genLocation, genPath, genTestMarks)
import State.Review.Fixtures (diffFile, line, path)
import State.Review.Log (Change (Modified), DiffFile (..), locationCode)
import State.Review.Noise (AttrState (..))
import State.Review.TestCode (
    Code (..),
    HunkText (..),
    TestMarks (..),
    markedCode,
    noMarks,
    rustTestSpans,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.TestCode" $ do
    describe "markedCode" $ do
        it "reads a path by its ecosystem's test convention" $
            [(raw, codeOf raw) | (raw, _) <- paths] `shouldBe` paths
        it "marks lines a test span holds as test code, and lines before it not" $ do
            let marks = noMarks {testSpans = [lines' 10 20]}
            map
                (markedCode marks . AtLines (path "src/lib.rs"))
                [lines' 12 14, lines' 10 20, lines' 9 9, lines' 9 12, lines' 20 21]
                `shouldBe` [Test, Test, Production, Production, Production]
        it "reads a whole-file location by its path alone" $
            markedCode noMarks {testSpans = [lines' 1 100]} (InFile (path "src/lib.rs"))
                `shouldBe` Production
        it "marks every location test code when review-test is set" . hedgehog $ do
            marks <- forAll genTestMarks
            location <- forAll genTestLocation
            markedCode marks {testAttr = Set} location === Test
        it "marks no location test code when review-test is unset" . hedgehog $ do
            marks <- forAll genTestMarks
            location <- forAll genTestLocation
            markedCode marks {testAttr = Unset} location === Production
        it "decides on any path" . hedgehog $ do
            p <-
                forAll
                    ( Gen.mapMaybe
                        parsePath
                        (Gen.text (Range.linear 0 40) (Gen.choice [Gen.unicode, pure '/']))
                    )
            location <- forAll (Gen.element [InFile p, AtLines p (lines' 1 1)])
            marks <- forAll genTestMarks
            _ <- eval (markedCode marks location)
            pure ()
    describe "rustTestSpans" $ do
        it "spans a #[cfg(test)] module to its closing brace" $
            spansOf
                ""
                [ " fn run() {}"
                , "+#[cfg(test)]"
                , "+#[allow(dead_code)]"
                , "+mod tests {"
                , "+    fn helper() {"
                , "+    }"
                , "+}"
                , " fn after() {}"
                ]
                `shouldBe` [lines' 11 16]
        it "spans an indented module to the brace at its indent" $
            spansOf
                ""
                [ " mod outer {"
                , "     #[cfg(test)]"
                , "+    pub(crate) mod tests {"
                , "+    }"
                , " }"
                ]
                `shouldBe` [lines' 11 13]
        it "spans an unclosed module to the hunk's end" $
            spansOf "" [" #[cfg(test)]", " mod tests {", "+    fn a() {}"]
                `shouldBe` [lines' 10 12]
        it "spans each module of a hunk" $
            spansOf
                ""
                [ "+#[cfg(test)]"
                , "+mod a {"
                , "+}"
                , " fn b() {}"
                , "+#[cfg(test)]"
                , "+mod c {"
                , "+}"
                ]
                `shouldBe` [lines' 10 12, lines' 14 16]
        it "opens no span at an attribute that builds into production" $
            map
                (\attr -> spansOf "" [attr, "+mod tests {", "+}"])
                [ "+#[cfg(not(test))]"
                , "+#[cfg(any(test, feature = \"x\"))]"
                , "+#[cfg_attr(test, derive(Debug))]"
                ]
                `shouldBe` [[], [], []]
        it "opens no span at a one-line #[cfg(test)] mod tests {, a known recall gap" $
            spansOf "" ["+#[cfg(test)] mod tests {", "+}"] `shouldBe` []
        it "opens no span at a #[cfg(test)] item that is no module" $
            spansOf "" ["+#[cfg(test)]", "+fn helper() {", "+}"] `shouldBe` []
        it "opens no span at a deleted #[cfg(test)]" $
            spansOf "" ["-#[cfg(test)]", " mod tests {", "+    fn a() {}", " }"]
                `shouldBe` []
        it "spans a hunk inside a test module from its start to the module's end" $
            map
                ( \header -> spansOf header ["     #[test]", "+    fn a() {}", " }", " ", " fn b() {}"]
                )
                [ "mod tests {"
                , "mod test {"
                , "pub mod tests {"
                , "pub(crate) mod tests {"
                , "pub(in crate::a) mod tests {"
                ]
                `shouldBe` replicate 5 [lines' 10 12]
        -- The two hunks below are git's own output: it names a hunk by the last
        -- funcname line above it, so a hunk after a closed test module still
        -- carries its heading.
        it "spans an edit deep in a test module that the hunk shows closing" $
            rustTestSpans
                HunkText
                    { newStart = 8
                    , funcname = "mod tests {"
                    , body =
                        [ "     #[test]"
                        , "     fn b() {"
                        , "         let x = 1;"
                        , "-        let y = 2;"
                        , "+        let y = 22;"
                        , "     }"
                        , " }"
                        , " "
                        ]
                    }
                `shouldBe` [lines' 8 13]
        it "spans no production edit after a closed test module under its heading" $
            map
                ( markedCode
                    noMarks
                        { testSpans =
                            rustTestSpans
                                HunkText
                                    { newStart = 8
                                    , funcname = "mod tests {"
                                    , body =
                                        [ " "
                                        , " fn prod() {"
                                        , "     let x = 1;"
                                        , "-    let y = 2;"
                                        , "+    let y = 20;"
                                        , "     let z = 3;"
                                        , " }"
                                        , " "
                                        ]
                                    }
                        }
                    . AtLines (path "src/lib.rs")
                )
                [lines' 11 11, lines' 8 15]
                `shouldBe` [Production, Production]
        it "spans no hunk under a test module heading that it does not show closing" $
            spansOf "mod tests {" ["     #[test]", "+    fn a() {}"] `shouldBe` []
        it "spans no hunk under another or a nested heading" $
            map
                (\header -> spansOf header ["+    fn a() {}", " }"])
                ["mod testing {", "    mod tests {", "fn tests() {", "impl Tests {", ""]
                `shouldBe` replicate 5 []
        it "decides on any hunk text" . hedgehog $ do
            hunk <- forAll (genHunk (Gen.text (Range.linear 0 30) Gen.unicode))
            _ <- eval (length (rustTestSpans hunk))
            pure ()
        it "keeps every span within the hunk's new side" . hedgehog $ do
            hunk <- forAll (genHunk genRustLine)
            let newCount = fromIntegral (length (filter newSide hunk.body)) :: Natural
            assert
                ( all
                    ( \s ->
                        lineNumber (linesStart s) >= hunk.newStart
                            && lineNumber (linesEnd s) < hunk.newStart + newCount
                    )
                    (rustTestSpans hunk)
                )
        it "reads no deleted line" . hedgehog $ do
            hunk <- forAll (genHunk genRustLine)
            deleted <- forAll (Gen.list (Range.linear 0 6) (("-" <>) <$> genRustText))
            body <- forAll (Gen.shuffle (hunk.body <> deleted))
            let kept = filter newSide body
            rustTestSpans hunk {body = body} === rustTestSpans hunk {body = kept}
    describe "locationCode" $ do
        it "reads a location by the marks of its own file in the diff" $ do
            map
                ( locationCode
                    [ markedFile (path "src/lib.rs") noMarks {testSpans = [lines' 10 20]}
                    , markedFile (path "src/main.rs") noMarks
                    ]
                )
                [ AtLines (path "src/lib.rs") (lines' 12 14)
                , AtLines (path "src/main.rs") (lines' 12 14)
                ]
                `shouldBe` [Test, Production]
        it "reads a location by its own file's marks, whatever the other files"
            . hedgehog
            $ do
                location <- forAll genTestLocation
                marks <- forAll genTestMarks
                others <- forAll (genOtherFiles location)
                files <-
                    forAll (Gen.shuffle (markedFile (locationPath location) marks : others))
                locationCode files location === markedCode marks location
        it "reads a location outside the diff by its path alone" . hedgehog $ do
            location <- forAll genTestLocation
            others <- forAll (genOtherFiles location)
            locationCode others location === markedCode noMarks location
  where
    codeOf = markedCode noMarks . InFile . path
    spansOf header body = rustTestSpans HunkText {newStart = 10, funcname = header, body}
    newSide = maybe False ((`elem` [' ', '+']) . fst) . Text.uncons

lines' :: Natural -> Natural -> Lines
lines' from to = spanning (line from) (line to)

-- | A modified file of the diff with these marks.
markedFile :: Path -> TestMarks -> DiffFile
markedFile p marks = (diffFile p Modified Nothing []) {marks}

{- | Each rule's paths and near misses, the acceptance examples among them:
exact segments and affixes only.
-}
paths :: [(Text, Code)]
paths =
    [ ("src/foo.test.ts", Test)
    , ("tests/x.rs", Test)
    , ("FooSpec.hs", Test)
    , ("foo_test.go", Test)
    , ("src/testFixtures/X.kt", Test)
    , ("spec/openapi.yaml", Production)
    , ("src/contest/latest.rs", Production)
    , ("testing/x.go", Production)
    , ("attestation.rs", Production)
    , ("test/Main.hs", Test)
    , ("pkg/a/testdata/in.json", Test)
    , ("web/__tests__/App.jsx", Test)
    , ("web/__mocks__/fs.js", Test)
    , ("lib/src/commonTest/kotlin/A.kt", Test)
    , ("app/src/androidUnitTest/A.kt", Test)
    , ("app/src/main/A.kt", Production)
    , ("app/src/Test/A.kt", Production)
    , ("app/lib/jvmTest/A.kt", Production)
    , ("spec/models/user_spec.rb", Test)
    , ("spec/support/helpers.rb", Test)
    , ("lib/user_test.rb", Test)
    , ("app/spec.rb", Production)
    , ("test_api.py", Test)
    , ("api_test.py", Test)
    , ("pkg/conftest.py", Test)
    , ("pytest.py", Production)
    , ("test_api.pyc", Production)
    , ("a.spec.tsx", Test)
    , ("a.test.mjs", Test)
    , ("a.test.cts", Test)
    , ("a.test.rs", Production)
    , ("a.spec.yaml", Production)
    , ("test.ts", Production)
    , ("contest.ts", Production)
    , ("src/Main.hs", Production)
    , ("src/Spec.hs.orig", Production)
    , ("foo_test.go.bak", Production)
    , ("Test/x.go", Production)
    ]

-- | A location whose path the test rules often match.
genTestLocation :: Gen Location
genTestLocation =
    Gen.choice
        [ genLocation
        , do
            raw <- Gen.element (map fst paths)
            Gen.element [InFile (path raw), AtLines (path raw) (lines' 1 3)]
        ]

-- | Marked diff files at paths other than the location's.
genOtherFiles :: Location -> Gen [DiffFile]
genOtherFiles location =
    Gen.list
        (Range.linear 0 4)
        ( markedFile
            <$> Gen.filter (/= locationPath location) genPath
            <*> genTestMarks
        )

genHunk :: Gen Text -> Gen HunkText
genHunk genLine' =
    HunkText
        <$> Gen.integral (Range.linear 0 50)
        <*> Gen.choice [genRustText, Gen.text (Range.linear 0 20) Gen.unicode]
        <*> Gen.list (Range.linear 0 20) genLine'

-- | A body line built from the text the scanner reads, so spans open often.
genRustLine :: Gen Text
genRustLine = (<>) <$> Gen.element [" ", "+", "-", "\\"] <*> genRustText

genRustText :: Gen Text
genRustText = do
    indent <- Gen.element ["", "    "]
    (indent <>)
        <$> Gen.element
            [ "#[cfg(test)]"
            , "#[cfg(not(test))]"
            , "#[allow(dead_code)]"
            , "mod tests {"
            , "pub(crate) mod test {"
            , "fn a() {"
            , "}"
            , ""
            ]
