-- | The stacks and the UI flag on one fixture tree per stack, and their traps.
module Upgrader.Detect.StackSpec (spec) where

import Test.Hspec (Spec, describe, it, shouldBe)
import Upgrader.Detect.Stack (Stack (..))
import Upgrader.Fixtures (
    androidCatalogOnly,
    androidComposeFresh,
    androidViews,
    stacksOf,
    uiOf,
 )

spec :: Spec
spec = do
    describe "a stack" $ do
        it "is haskell for a cabal package" $
            stacksOf
                [ ("foo.cabal", "test-suite foo-test\n  build-depends: hedgehog\n")
                , ("src/Foo.hs", "module Foo where\n")
                ]
                `shouldBe` [Haskell]
        it "is nix for a flake" $
            stacksOf [("flake.nix", "{ outputs = _: { }; }\n")] `shouldBe` [Nix]
        it "is shell for a script" $
            stacksOf [("bin/run.sh", "#!/usr/bin/env bash\necho ok\n")] `shouldBe` [Shell]
        it "is python for a pyproject and its modules" $
            stacksOf
                [ ("pyproject.toml", "[tool.ruff]\n")
                , ("pkg/mod.py", "")
                , ("tests/test_mod.py", "")
                ]
                `shouldBe` [Python]
        it "is markdown for a README" $
            stacksOf [("README.md", "# Foo\n")] `shouldBe` [Markdown]
        it "is github-actions for a workflow" $
            stacksOf [(".github/workflows/ci.yml", "      - run: just check\n")]
                `shouldBe` [GithubActions]
        it "is typescript for a tsconfig and its sources" $
            stacksOf [("tsconfig.json", "{}\n"), ("src/index.ts", "")]
                `shouldBe` [TypeScript]
        it "is rust for a crate" $
            stacksOf [("Cargo.toml", "[package]\n"), ("src/main.rs", "")] `shouldBe` [Rust]
        it "shows at any depth" $
            map
                (\path -> stacksOf [(path, "")])
                [ "programs/agents/kernel/state.cabal"
                , "programs/qa/tsconfig.json"
                , "crates/a/Cargo.toml"
                ]
                `shouldBe` [[Haskell], [TypeScript], [Rust]]
        it "comes in declaration order, whatever the files'" $
            stacksOf [("README.md", ""), ("flake.nix", ""), ("foo.cabal", "")]
                `shouldBe` [Haskell, Nix, Markdown]

    describe "android" $ do
        it "is a fresh AGP 9 Compose project, ids only in the catalog" $
            (stacksOf androidComposeFresh, uiOf androidComposeFresh)
                `shouldBe` ([Android], True)
        it "is an app on Views, with a layout" $
            (stacksOf androidViews, uiOf androidViews) `shouldBe` ([Android], True)
        it "is an app naming its plugins only by catalog alias" $
            (stacksOf androidCatalogOnly, uiOf androidCatalogOnly)
                `shouldBe` ([Android], True)
        it "is a library by its manifest, with no UI" $
            let library =
                    [ ("settings.gradle", "include ':lib'\n")
                    , ("lib/build.gradle", "plugins { id 'com.android.library' }\n")
                    , ("lib/src/main/AndroidManifest.xml", "<manifest />\n")
                    ]
             in (stacksOf library, uiOf library) `shouldBe` ([Android], False)
        it "is not a Kotlin JVM build, nor a manifest outside a Gradle build" $
            map
                stacksOf
                [
                    [ ("settings.gradle.kts", "include(\":app\")\n")
                    , ("app/build.gradle.kts", "plugins { kotlin(\"jvm\") }\n")
                    ]
                , [("app/src/main/AndroidManifest.xml", "<manifest />\n")]
                ]
                `shouldBe` [[], []]

    describe "a UI" $ do
        it "is a web UI framework among the dependencies of any kind" $
            map
                (\deps -> uiOf [("package.json", deps)])
                [ "{\"dependencies\": {\"react\": \"19.0.0\", \"react-dom\": \"19.0.0\"}}\n"
                , "{\n  \"peerDependencies\": {\n    \"vue\" : \"3.5.0\"\n  }\n}\n"
                , "{\"devDependencies\": {\"@sveltejs/kit\": \"2.0.0\"}}\n"
                ]
                `shouldBe` [True, True, True]
        it "is not a test tool, nor a framework named in the description" $
            uiOf
                [
                    ( "package.json"
                    , "{\n\
                      \  \"description\": \"Wallet helpers for react and next pages\",\n\
                      \  \"devDependencies\": {\n\
                      \    \"@types/node\": \"26.6.6\",\n\
                      \    \"playwright\": \"1.59.1\",\n\
                      \    \"vitest\": \"5.1.1\"\n\
                      \  }\n\
                      \}\n"
                    )
                ]
                `shouldBe` False
