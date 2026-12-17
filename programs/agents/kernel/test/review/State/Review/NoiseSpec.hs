module State.Review.NoiseSpec (spec) where

import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, forAll, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Review.Finding (Path, pathText)
import State.Review.Fixtures (attribute, path)
import State.Review.Noise (
    Attr (..),
    AttrState (..),
    Defaults (..),
    allAttrs,
    attributeName,
    attrs,
    classify,
    parseAttributes,
 )
import State.Review.Skip (Filter (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Noise" $ do
    describe "classify" $ do
        it "marks a path as git did with ctx's old default attributes" $
            [(raw, byDefault raw) | (raw, _) <- oldDefaults] `shouldBe` oldDefaults
        it "marks an SQLx offline query file as generated" $
            [(raw, byDefault raw) | (raw, _) <- sqlxQueries] `shouldBe` sqlxQueries
        it "marks a Go file whose leading comments say it is generated" $
            [ (raw, header, classify (attrs []) (path raw) (PathAndHeader header))
            | (raw, header, _) <- goHeaders
            ]
                `shouldBe` goHeaders
        it "marks a file whose attribute is set, with no default rule" $
            classify (attrs [(FilterAttr Noise, Set)]) (path "docs/big.md") PathRules
                `shouldBe` Just Noise
        it "keeps a lockfile the repo opts back in" $
            classify (attrs [(FilterAttr Generated, Unset)]) (path "flake.lock") PathRules
                `shouldBe` Nothing
        it "lets an opt-out block only its own filter" $
            classify
                (attrs [(FilterAttr Generated, Unset)])
                (path "vendor/Cargo.lock")
                PathRules
                `shouldBe` Just Vendored
        it "keeps a generated Go file the repo opts back in" $
            classify
                (attrs [(FilterAttr Generated, Unset)])
                (path "api.pb.go")
                (PathAndHeader [goMarker])
                `shouldBe` Nothing
        it "lets the default apply to an unspecified attribute" $
            classify
                (attrs [(FilterAttr Generated, Unspecified)])
                (path "Cargo.lock")
                PathRules
                `shouldBe` Just Generated
        it
            "leaves a file whose attribute is unspecified, with no default rule, in review"
            $ classify
                (attrs [(FilterAttr Noise, Unspecified)])
                (path "docs/big.md")
                PathRules
                `shouldBe` Nothing
        it "marks a renamed or copied file only as a path no default rule reads"
            . hedgehog
            $ do
                (given, p, _) <- forAll genCase
                classify (attrs given) p NoDefaults
                    === classify (attrs given) (path "docs/big.md") PathRules
        it "never marks a file with a filter whose attribute is unset" . hedgehog $ do
            (given, p, header) <- forAll genCase
            f <- forAll Gen.enumBounded
            classify (attrs (given <> [(FilterAttr f, Unset)])) p header /== Just f
        it "marks a file with a filter whose attribute is set, or an earlier one"
            . hedgehog
            $ do
                (given, p, header) <- forAll genCase
                f <- forAll Gen.enumBounded
                assert
                    (maybe False (<= f) (classify (attrs (given <> [(FilterAttr f, Set)])) p header))
        it "marks no filter by the review-test attribute" . hedgehog $ do
            (given, p, header) <- forAll genCase
            state <- forAll Gen.enumBounded
            classify (attrs (given <> [(TestAttr, state)])) p header
                === classify (attrs [(attr, s) | (attr, s) <- given, attr /= TestAttr]) p header
        it "reads no header but a Go file's" . hedgehog $ do
            (given, _, _) <- forAll genCase
            header <- forAll genHeader
            notGo <-
                forAll (Gen.filter (not . (".go" `Text.isSuffixOf`) . pathText) genNoisePath)
            classify (attrs given) notGo (PathAndHeader header)
                === classify (attrs given) notGo PathRules
    describe "parseAttributes" $ do
        it "reads unset, false and unspecified as Linguist does" $
            map noiseValue ["unset", "false", "unspecified", "set", "true"]
                `shouldBe` map
                    (Right . Map.singleton (path "a.txt") . attrs)
                    [ [(FilterAttr Noise, Unset)]
                    , [(FilterAttr Noise, Unset)]
                    , []
                    , [(FilterAttr Noise, Set)]
                    , [(FilterAttr Noise, Set)]
                    ]
        it "reads any other value as set" . hedgehog $ do
            value <-
                forAll
                    ( Gen.filter
                        (`notElem` ["unset", "false", "unspecified"])
                        (Gen.text (Range.linear 0 12) Gen.alphaNum)
                    )
            noiseValue value
                === Right (Map.singleton (path "a.txt") (attrs [(FilterAttr Noise, Set)]))
        it "reads review-test" $
            parseAttributes "a.rs\0review-test\0set\0"
                `shouldBe` Right (Map.singleton (path "a.rs") (attrs [(TestAttr, Set)]))
        it "reads each path's review attributes and ignores the others" . hedgehog $ do
            entries <- forAll genEntries
            parseAttributes (Text.concat (concatMap render entries))
                === Right
                    ( Map.fromList
                        [ (path raw, attrs (attrStates fields))
                        | (raw, fields) <- entries
                        , not (null (attrStates fields))
                        ]
                    )
        it "reads no output as no attributes" $
            parseAttributes "" `shouldBe` Right Map.empty
        it "refuses output that ends mid-entry" $
            isLeft (parseAttributes "Cargo.lock\0linguist-generated\0") `shouldBe` True
  where
    byDefault raw = classify (attrs []) (path raw) PathRules
    noiseValue value = parseAttributes ("a.txt\0review-noise\0" <> value <> "\0")

{- | Each path's verdict from @git check-attr@ with ctx's old NOISE_DEFAULTS
as @core.attributesFile@, @core.ignorecase=false@ and @GIT_ATTR_NOSYSTEM=1@:
the first of linguist-generated and linguist-vendored set. Frozen once, before
the defaults moved to Noise.hs.
-}
oldDefaults :: [(Text, Maybe Filter)]
oldDefaults =
    [ ("package-lock.json", Just Generated)
    , ("web/package-lock.json", Just Generated)
    , ("package-lock.json/inner", Nothing)
    , ("npm-shrinkwrap.json", Just Generated)
    , ("pnpm-lock.yaml", Just Generated)
    , ("yarn.lock", Just Generated)
    , ("bun.lock", Just Generated)
    , ("bun.lockb", Just Generated)
    , ("deno.lock", Just Generated)
    , ("composer.lock", Just Generated)
    , ("Gemfile.lock", Just Generated)
    , ("Cargo.lock", Just Generated)
    , ("crates/core/Cargo.lock", Just Generated)
    , ("Cargo.toml.orig", Just Generated)
    , ("go.sum", Just Generated)
    , ("Gopkg.lock", Just Generated)
    , ("glide.lock", Just Generated)
    , ("poetry.lock", Just Generated)
    , ("pdm.lock", Just Generated)
    , ("uv.lock", Just Generated)
    , ("pixi.lock", Just Generated)
    , ("Pipfile.lock", Just Generated)
    , ("flake.lock", Just Generated)
    , ("MODULE.bazel.lock", Just Generated)
    , ("Package.resolved", Just Generated)
    , (".terraform.lock.hcl", Just Generated)
    , ("Manifest.toml", Just Generated)
    , ("JuliaManifest.toml", Just Generated)
    , ("app.js.map", Just Generated)
    , ("dist/app.css.map", Just Generated)
    , (".js.map", Just Generated)
    , ("src/__snapshots__/a.snap", Just Generated)
    , ("__snapshots__/a.snap", Just Generated)
    , ("__snapshots__", Nothing)
    , ("a/__snapshots__", Nothing)
    , (".idea/workspace.xml", Just Generated)
    , ("x/.idea/y", Just Generated)
    , ("Pods/x", Just Generated)
    , ("ios/Pods/a/b", Just Generated)
    , ("Carthage/Build/x", Just Generated)
    , ("a/Carthage/Build/y", Just Generated)
    , ("x/Carthage/z/Build/y", Nothing)
    , ("Carthage/Build", Nothing)
    , ("node_modules/a.js", Just Vendored)
    , ("web/node_modules/x/y.js", Just Vendored)
    , ("node_modules/x/package-lock.json", Just Generated)
    , ("bower_components/x", Just Vendored)
    , ("vendor/a.js", Just Vendored)
    , ("lib/vendor/b/c.go", Just Vendored)
    , ("vendor", Nothing)
    , ("Vendor/a.js", Nothing)
    , ("vendors/x", Just Vendored)
    , ("third_party/x", Just Vendored)
    , ("third-party/x", Just Vendored)
    , ("a.min.js", Just Vendored)
    , (".min.js", Just Vendored)
    , ("x/b.min.css", Just Vendored)
    , ("c-min.js", Just Vendored)
    , ("d-min.css", Just Vendored)
    , ("min.js", Nothing)
    , ("amin.js", Nothing)
    , ("src/Main.hs", Nothing)
    , ("README.md", Nothing)
    , ("Cargo.toml", Nothing)
    , ("yarn.lock.bak", Nothing)
    , ("lib/flake.lock.nix", Nothing)
    , ("Cargo.LOCK", Nothing)
    , ("Package-Lock.json", Nothing)
    , ("gradlew", Nothing)
    , ("mvnw", Nothing)
    , ("gradle/wrapper/gradle-wrapper.jar", Nothing)
    , (".yarn/releases/yarn-4.0.0.cjs", Nothing)
    , (".pnp.cjs", Nothing)
    , (".pnp.loader.mjs", Nothing)
    , (".secrets.baseline", Nothing)
    ]

-- | Linguist's generated.rb rule, new with Noise.hs: not in 'oldDefaults'.
sqlxQueries :: [(Text, Maybe Filter)]
sqlxQueries =
    [ (".sqlx/query-" <> hex64 <> ".json", Just Generated)
    , ("crates/db/.sqlx/query-" <> hex64 <> ".json", Just Generated)
    , (".sqlx/query-" <> Text.toUpper hex64 <> ".json", Nothing)
    , (".sqlx/query-" <> Text.drop 1 hex64 <> ".json", Nothing)
    , (".sqlx/query-" <> Text.take 63 hex64 <> "g.json", Nothing)
    , ("sqlx/query-" <> hex64 <> ".json", Nothing)
    , (".sqlx/a/query-" <> hex64 <> ".json", Nothing)
    , (".sqlx/notes.json", Nothing)
    ]
  where
    hex64 = Text.replicate 4 "0123456789abcdef"

goHeaders :: [(Text, [Text], Maybe Filter)]
goHeaders =
    [ ("api.pb.go", [goMarker, "", "package api"], Just Generated)
    ,
        ( "api.pb.go"
        , ["// Copyright 2026 x", "", "//go:build linux", goMarker]
        , Just Generated
        )
    , ("api.pb.go", [goMarker <> "\r", "package api"], Just Generated)
    , ("api.pb.go", ["// Code generated  DO NOT EDIT."], Just Generated)
    , ("api.pb.go", ["package api", goMarker], Nothing)
    , ("api.pb.go", ["// Code generated by protoc-gen-go. DO NOT EDIT"], Nothing)
    , ("api.pb.go", ["// Code generated DO NOT EDIT."], Nothing)
    , ("api.pb.go", ["  " <> goMarker], Nothing)
    , ("api.pb.go", [], Nothing)
    , ("api.pb.ts", [goMarker], Nothing)
    ]

goMarker :: Text
goMarker = "// Code generated by protoc-gen-go. DO NOT EDIT."

genCase :: Gen ([(Attr, AttrState)], Path, Defaults)
genCase = (,,) <$> genStates <*> genNoisePath <*> genDefaults

genDefaults :: Gen Defaults
genDefaults = Gen.choice [pure NoDefaults, pure PathRules, PathAndHeader <$> genHeader]

genStates :: Gen [(Attr, AttrState)]
genStates =
    Gen.list (Range.linear 0 4) ((,) <$> Gen.element allAttrs <*> Gen.enumBounded)

-- | A path built from the segments the default rules read, so they match often.
genNoisePath :: Gen Path
genNoisePath = do
    dirs <- Gen.list (Range.linear 0 3) (Gen.element dirPool)
    name <- Gen.element namePool
    pure (path (Text.intercalate "/" (dirs <> [name])))
  where
    dirPool =
        [ "src"
        , "vendor"
        , "Vendor"
        , "node_modules"
        , "__snapshots__"
        , "Carthage"
        , "Build"
        , ".sqlx"
        , "x"
        ]
    namePool =
        [ "Cargo.lock"
        , "go.sum"
        , "main.go"
        , "api.pb.go"
        , "Main.hs"
        , "a.min.js"
        , "app.js.map"
        , "query-" <> Text.replicate 64 "a" <> ".json"
        , "vendor"
        ]

genHeader :: Gen [Text]
genHeader =
    Gen.list
        (Range.linear 0 5)
        ( Gen.element
            ["", "// license", goMarker, goMarker <> "\r", "package main", "import x"]
        )

{- | A path's check-attr attributes and values, review attributes mixed with
others git reports. A review attribute carries the state its value means.
-}
genEntries :: Gen [(Text, [(Maybe (Attr, AttrState), Text, Text)])]
genEntries = do
    paths <- Gen.set (Range.linear 0 6) genNoisePath
    traverse
        (\p -> (pathText p,) <$> Gen.list (Range.linear 0 4) genField)
        (Set.toList paths)
  where
    genField = Gen.choice [genReviewField, genOtherField]
    genReviewField = do
        attr <- Gen.element allAttrs
        (state, value) <-
            Gen.element
                [(Set, "set"), (Set, "true"), (Set, "lf"), (Unset, "unset"), (Unset, "false")]
        pure (Just (attr, state), attributeName attr, value)
    genOtherField =
        (Nothing,,)
            <$> Gen.element ["text", "eol", "diff", "linguist-language"]
            <*> Gen.element ["set", "unset", "lf", "Go"]

attrStates ::
    [(Maybe (Attr, AttrState), Text, Text)] -> [(Attr, AttrState)]
attrStates fields = [state | (Just state, _, _) <- fields]

render :: (Text, [(Maybe (Attr, AttrState), Text, Text)]) -> [Text]
render (raw, fields) = [attribute raw name value | (_, name, value) <- fields]
