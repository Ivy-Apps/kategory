-- | The rules of the standard on fixture trees, the verdict and the JSON.
module Flows.Upgrader.Logic.DetectSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Flows.Upgrader.Logic.Detect (
    Finding (..),
    Verdict (..),
    detect,
    render,
    stacks,
    verdict,
    wantsContent,
 )
import Flows.Upgrader.Logic.Detect.Item (Item (..))
import Flows.Upgrader.Logic.Detect.Marker (Tree, treeFrom)
import Flows.Upgrader.Testlib.DetectGen (
    RawTree (..),
    genGrowths,
    genPermuted,
    genRawTree,
 )
import Flows.Upgrader.Testlib.Fixtures (
    atStandard,
    currentAdrs,
    frozenTree,
    kategory,
    listed,
    pathOf,
    present,
    rendered,
    treeOf,
 )
import Flows.Upgrader.Testlib.Golden (golden)
import Hedgehog (forAll, (===))
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldNotContain)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "agents-md" $ do
        it "is a root AGENTS.md" $
            present AgentsMd [("AGENTS.md", "# Rules\n")] `shouldBe` True
        it "is not one in a subdirectory" $
            present AgentsMd [("docs/AGENTS.md", "")] `shouldBe` False

    describe "claude-md-import" $ do
        it "is a root CLAUDE.md with the line @AGENTS.md" $
            present ClaudeMdImport [("CLAUDE.md", "@AGENTS.md\n")] `shouldBe` True
        it "takes the line among others, white space around it" $
            present ClaudeMdImport [("CLAUDE.md", "# Claude\n\n  @AGENTS.md \nmore\n")]
                `shouldBe` True
        it "is not a mention inside a line" $
            present ClaudeMdImport [("CLAUDE.md", "Read @AGENTS.md first.\n")]
                `shouldBe` False
        it "is not a CLAUDE.md in a subdirectory" $
            present ClaudeMdImport [("sub/CLAUDE.md", "@AGENTS.md\n")] `shouldBe` False

    describe "vision-md" $ do
        it "is a root VISION.md" $
            present VisionMd [("VISION.md", "")] `shouldBe` True
        it "is not one in a subdirectory" $
            present VisionMd [("programs/agents/VISION.md", "")] `shouldBe` False

    describe "adr" $ do
        it "is a Markdown file under docs/adr, docs/decisions or doc/adr" $
            map
                (shownBy Adr)
                ["docs/adr/0001-x.md", "docs/decisions/0001-x.md", "doc/adr/old/0001-x.md"]
                `shouldBe` [True, True, True]
        it "is not a file beside those directories or of another kind" $
            map
                (shownBy Adr)
                ["docs/adr-notes.md", "docs/adr/README.txt", "adr/0001-x.md"]
                `shouldBe` [False, False, False]

    describe "adr-current" $ do
        it "is current ADRs, indexed, and a rule that names their directory" $
            present AdrCurrent currentAdrs `shouldBe` True
        it "is not ADRs no rule names" $
            present AdrCurrent (filter ((/= ".claude/rules/adr.md") . fst) currentAdrs)
                `shouldBe` False
        it "is not ADRs with no index" $
            present AdrCurrent (filter ((/= "docs/adr/0000-index.md") . fst) currentAdrs)
                `shouldBe` False

    describe "pr-template" $ do
        it "is GitHub's file at the root, in .github or docs, in any case" $
            map
                (shownBy PrTemplate)
                [ "pull_request_template.md"
                , ".github/PULL_REQUEST_TEMPLATE.md"
                , "docs/Pull_Request_Template.md"
                ]
                `shouldBe` [True, True, True]
        it "is a file in a PULL_REQUEST_TEMPLATE directory there" $
            present PrTemplate [(".github/PULL_REQUEST_TEMPLATE/feature.md", "")]
                `shouldBe` True
        it "is not a template anywhere else" $
            map
                (shownBy PrTemplate)
                ["src/pull_request_template.md", "src/PULL_REQUEST_TEMPLATE/feature.md"]
                `shouldBe` [False, False]

    describe "justfile-check" $ do
        it "is a recipe check in a root justfile, by any of just's names" $
            map
                (\name -> present JustfileCheck [(name, "check:\n    just lint\n")])
                ["Justfile", "justfile", ".justfile"]
                `shouldBe` [True, True, True]
        it "takes a quiet recipe, dependencies and parameters" $
            map (justfileHas . (<> "\n")) ["@check:", "check: lint test", "check *args:"]
                `shouldBe` [True, True, True]
        it "is not an assignment, a comment, another recipe or a recipe body" $
            map
                (justfileHas . (<> "\n"))
                ["check := \"x\"", "# check:", "checkout:", "check-docs:", "    check:"]
                `shouldBe` [False, False, False, False, False]
        it "is not a justfile in a subdirectory" $
            present JustfileCheck [("sub/Justfile", "check:\n")] `shouldBe` False

    describe "ci-just-check" $ do
        it "is a workflow line running just check or nix flake check" $
            map
                workflowHas
                [ "      - run: nix develop .#default --command just check\n"
                , "      - run: nix flake check\n"
                , "      - run: |\n          just check\n"
                ]
                `shouldBe` [True, True, True]
        it "reads .yaml workflows too" $
            present CiJustCheck [(".github/workflows/ci.yaml", "run: just check\n")]
                `shouldBe` True
        it "is not a comment or another recipe" $
            map
                workflowHas
                ["  # just check runs on main\n", "      - run: just check-docs\n"]
                `shouldBe` [False, False]
        it "is not a file GitHub does not run" $
            map
                (\path -> present CiJustCheck [(path, "run: just check\n")])
                [".github/workflows/sub/ci.yml", ".github/workflows/ci.txt", "ci/check.yml"]
                `shouldBe` [False, False, False]

    describe "formatter" $ do
        it "is a just recipe fmt" $
            justfile Formatter "fmt:\n    treefmt\n" `shouldBe` True
        it "is a formatter's config at any depth" $
            missedPaths
                Formatter
                [ "treefmt.toml"
                , "programs/agents/kernel/fourmolu.yaml"
                , "web/biome.json"
                , "web/.prettierrc.json"
                , "rustfmt.toml"
                ]
                `shouldBe` []
        it "is the root flake's formatter output" $
            missedLines
                Formatter
                "flake.nix"
                [ "      formatter = lib.forAllSystems (pkgs: treefmt pkgs);"
                , "  formatter.x86_64-linux = fmt;"
                , "    inputs.treefmt-nix.url = \"github:numtide/treefmt-nix\";"
                ]
                `shouldBe` []
        it "is ruff's section in pyproject.toml" $
            missedLines Formatter "pyproject.toml" ["[tool.ruff]", "[tool.ruff.format]"]
                `shouldBe` []
        it "is prettier in package.json" $
            inFile
                Formatter
                "package.json"
                "{\"devDependencies\": {\"prettier\": \"3.6.0\"}}\n"
                `shouldBe` True
        it "is Spotless or ktfmt in a Gradle build or the catalog" $
            [ inFile
                Formatter
                "build.gradle.kts"
                "plugins { id(\"com.diffplug.spotless\") }\n"
            , inFile Formatter "gradle/libs.versions.toml" "ktfmt = \"0.54\"\n"
            ]
                `shouldBe` [True, True]
        it "is not a comment, another attribute or a flake below the root" $
            [ inFile Formatter "flake.nix" "      # formatter = treefmt;\n"
            , inFile Formatter "flake.nix" "      formatters = [ treefmt ];\n"
            , inFile Formatter "sub/flake.nix" "      formatter = treefmt;\n"
            , inFile Formatter "pyproject.toml" "# [tool.ruff]\n"
            ]
                `shouldBe` [False, False, False, False]

    describe "linter" $ do
        it "is a linter's config at any depth" $
            missedPaths
                Linter
                [ "programs/agents/kernel/.hlint.yaml"
                , "statix.toml"
                , "biome.json"
                , "web/eslint.config.js"
                , "web/.eslintrc.json"
                , ".github/actionlint.yaml"
                , ".github/zizmor.yml"
                , ".markdownlint-cli2.jsonc"
                , "app/lint-baseline.xml"
                , ".shellcheckrc"
                ]
                `shouldBe` []
        it "is a linter run by the justfile or the flake" $
            [ justfile Linter "lint:\n    shellcheck bin/*.sh\n"
            , justfile Linter "lint:\n    statix check .\n"
            , inFile Linter "flake.nix" "        zizmor = zizmorCheck;\n"
            , inFile Linter "flake.nix" "        actionlint = run [ actionlint ];\n"
            ]
                `shouldBe` [True, True, True, True]
        it "is a lint section in pyproject.toml" $
            missedLines
                Linter
                "pyproject.toml"
                [ "[tool.ruff.lint]"
                , "[tool.ruff.lint.per-file-ignores]"
                , "[tool.basedpyright]"
                , "[tool.mypy]"
                ]
                `shouldBe` []
        it "is eslint or Biome in package.json" $
            missedLines
                Linter
                "package.json"
                ["  \"eslint\": \"9.0.0\",", "  \"@biomejs/biome\": \"2.2.0\","]
                `shouldBe` []
        it "is Android Lint's block or detekt in Gradle" $
            [ inFile
                Linter
                "app/build.gradle.kts"
                "android {\n    lint {\n        warningsAsErrors = true\n    }\n}\n"
            , inFile
                Linter
                "gradle/libs.versions.toml"
                "detekt = { id = \"io.gitlab.arturbosch.detekt\" }\n"
            ]
                `shouldBe` [True, True]
        it "is not a shellcheck directive in a comment" $
            justfile
                Linter
                "lint:\n    # shellcheck disable=SC2016 # the inner bash expands them\n    echo ok\n"
                `shouldBe` False

    describe "unit-tests" $ do
        it "is a test-suite stanza in a cabal file at any depth, in any case" $
            missedLines
                UnitTests
                "programs/k/state.cabal"
                ["test-suite state-test", "Test-Suite spec"]
                `shouldBe` []
        it "is a test file of pytest, bats, Vitest or Jest, Cargo or Gradle" $
            missedPaths
                UnitTests
                [ "tests/test_mod.py"
                , "pkg/mod_test.py"
                , "test/run.bats"
                , "web/src/index.test.ts"
                , "web/src/App.spec.tsx"
                , "crates/core/tests/parse.rs"
                , "app/src/test/java/com/example/ExampleUnitTest.kt"
                ]
                `shouldBe` []
        it "is a test runner's config" $
            [ inFile UnitTests "pyproject.toml" "[tool.pytest.ini_options]\n"
            , inFile
                UnitTests
                "package.json"
                "{\"devDependencies\": {\"vitest\": \"4.0.0\"}}\n"
            , inFile
                UnitTests
                "package.json"
                "{\"devDependencies\": {\"jest\": \"30.0.0\"}}\n"
            , inFile UnitTests "flake.nix" "      checks = forAllSystems (pkgs: { });\n"
            ]
                `shouldBe` [True, True, True, True]
        it "is not a source file, a comment or a word in a value" $
            [ inFile UnitTests "foo.cabal" "-- test-suite later\nlibrary\n"
            , inFile UnitTests "package.json" "{\"scripts\": {\"test\": \"vitest run\"}}\n"
            ]
                <> map
                    (shownBy UnitTests)
                    ["src/testing.py", "src/main.rs", "lib/latest.ts"]
                `shouldBe` [False, False, False, False, False]

    describe "snapshot-tests" $ do
        it "is the goldens of Paparazzi, Roborazzi, Playwright or Vitest" $
            filter
                (not . snapshotsWith . pure . (,""))
                [ "app/src/test/snapshots/images/Greeting.png"
                , "app/src/testDemo/screenshots/Greeting.png"
                , "e2e/home.spec.ts-snapshots/home-chromium-linux.png"
                , "src/__screenshots__/button.png"
                ]
                `shouldBe` []
        it "is the Paparazzi or Roborazzi plugin in Gradle" $
            [ snapshotsWith
                [("app/build.gradle.kts", "plugins { id(\"app.cash.paparazzi\") }\n")]
            , snapshotsWith
                [
                    ( "gradle/libs.versions.toml"
                    , "roborazzi = { id = \"io.github.takahirom.roborazzi\" }\n"
                    )
                ]
            ]
                `shouldBe` [True, True]
        it "is not an image outside a snapshot directory" $
            map
                (snapshotsWith . pure . (,""))
                ["snapshots/a.png", "src/test/a.png", "docs/screenshots/a.png"]
                `shouldBe` [False, False, False]

    describe "property-tests" $ do
        it "is a property library of any stack" $
            [ inFile PropertyTests "k/state.cabal" "  build-depends:\n    , hedgehog\n"
            , inFile PropertyTests "k/state.cabal" "  build-depends: QuickCheck >=2.14\n"
            , inFile PropertyTests "pyproject.toml" "dev = [\"hypothesis>=6\"]\n"
            , inFile PropertyTests "package.json" "  \"fast-check\": \"4.10.3\",\n"
            , inFile PropertyTests "Cargo.toml" "proptest = \"1\"\n"
            , inFile
                PropertyTests
                "gradle/libs.versions.toml"
                "kotest-property = { module = \"io.kotest:kotest-property\" }\n"
            ]
                `shouldBe` [True, True, True, True, True, True]
        it "is not a library named in a comment" $
            inFile PropertyTests "pyproject.toml" "# hypothesis comes in the next release\n"
                `shouldBe` False

    describe "architecture-checks" $ do
        it "is deslop's rules, import-linter, dependency-cruiser or Konsist" $
            [ present ArchitectureChecks [("deslop/rules/architecture.yaml", "")]
            , present ArchitectureChecks [(".importlinter", "")]
            , present ArchitectureChecks [(".dependency-cruiser.cjs", "")]
            , inFile ArchitectureChecks "pyproject.toml" "[tool.importlinter]\n"
            , inFile
                ArchitectureChecks
                "gradle/libs.versions.toml"
                "konsist = { module = \"com.lemonappdev:konsist\" }\n"
            ]
                `shouldBe` [True, True, True, True, True]
        it "is not a deslop file beside its rules" $
            present ArchitectureChecks [("deslop/baseline.yaml", "")] `shouldBe` False

    describe "mutation-testing" $ do
        it "is a just recipe mutation or mutation-diff" $
            [ justfile MutationTesting "mutation:\n    just mutate\n"
            , justfile MutationTesting "mutation-diff $base=\"origin/main\":\n    run\n"
            ]
                `shouldBe` [True, True]
        it "is a mutation tool's config" $
            [ present MutationTesting [("web/stryker.config.mjs", "")]
            , present MutationTesting [(".cargo/mutants.toml", "")]
            , inFile MutationTesting "pyproject.toml" "[tool.mutmut]\n"
            , inFile
                MutationTesting
                "app/build.gradle.kts"
                "plugins { id(\"pl.droidsonroids.pitest\") }\n"
            ]
                `shouldBe` [True, True, True, True]
        it "is not another recipe" $
            justfile MutationTesting "mutation-report:\n    run\n" `shouldBe` False

    describe "the shell's read set" $
        it "is the files a Line marker looks into" $
            map
                (wantsContent . pathOf)
                [ "Justfile"
                , "CLAUDE.md"
                , ".github/workflows/ci.yml"
                , "web/package.json"
                , "app/build.gradle.kts"
                , "AGENTS.md"
                , "src/Main.hs"
                ]
                `shouldBe` [True, True, True, True, True, True, False]

    describe "the report" $ do
        it "lists snapshot-tests only for a repository with a UI" $
            listed [("AGENTS.md", "")] `shouldNotContain` [SnapshotTests]
        it "is the same bytes whatever the order of git's paths and the reads"
            . hedgehog
            $ do
                raw <- forAll genRawTree
                permuted <- forAll (genPermuted raw)
                render (detect (fromRaw permuted)) === render (detect (fromRaw raw))
        it "keeps every stack when a file is added" . hedgehog $ do
            (tree, growths) <- forAll genGrowths
            let stacksIn = stacks . detect . fromRaw
                lost grown = filter (`notElem` stacksIn grown) (stacksIn tree)
            foldMap lost growths === []

    describe "verdict" $ do
        it "is at standard when every P0 item is present, whatever P1 and P2" $
            verdict (findings [PropertyTests, MutationTesting]) `shouldBe` AtStandard
        it "names every missing P0 item, in the report's order" $
            verdict (findings [VisionMd, Linter, PropertyTests])
                `shouldBe` Below (Linter :| [VisionMd])

    describe "the JSON" $ do
        it "of a repository at standard" $
            golden "at-standard.json" . rendered . detect . treeOf $
                atStandard
        it "of a repository below it" $
            golden "below.json" . rendered . detect . treeOf $
                [("AGENTS.md", ""), ("CLAUDE.md", "@AGENTS.md\n"), ("Justfile", "check:\n")]

    describe "kategory at e9bf949" $ do
        files <- runIO kategory
        it "has every file a marker reads frozen" $
            [path | (path, Nothing) <- files, wantsContent path] `shouldBe` []
        it
            "lacks AGENTS.md, the CLAUDE.md import, VISION.md, current ADRs and a PR template"
            $ golden "kategory-e9bf949.json" . rendered . detect
            $ frozenTree files

-- | The tree the shell would build from what git listed and what it read.
fromRaw :: RawTree -> Tree
fromRaw raw = treeFrom raw.paths raw.contents

-- | Every item, all present but the ones named.
findings :: [Item] -> [Finding]
findings missing =
    [Finding {item, present = item `notElem` missing} | item <- [minBound ..]]

justfileHas :: Text -> Bool
justfileHas = justfile JustfileCheck

-- | Whether the item is present with the text as the only file at the path.
inFile :: Item -> FilePath -> Text -> Bool
inFile item path content = present item [(path, content)]

-- | Whether the item is present with an empty file at the path as the only file.
shownBy :: Item -> FilePath -> Bool
shownBy item path = inFile item path ""

justfile :: Item -> Text -> Bool
justfile item = inFile item "Justfile"

-- | The paths that, each alone in a tree, do not show the item.
missedPaths :: Item -> [FilePath] -> [FilePath]
missedPaths item = filter (not . shownBy item)

-- | The lines that, each alone in the file at the path, do not show the item.
missedLines :: Item -> FilePath -> [Text] -> [Text]
missedLines item path = filter (not . inFile item path . (<> "\n"))

-- | Whether a UI repository with these files has snapshot tests.
snapshotsWith :: [(FilePath, Text)] -> Bool
snapshotsWith files =
    present
        SnapshotTests
        (("package.json", "{\"dependencies\": {\"react\": \"19.0.0\"}}\n") : files)

workflowHas :: Text -> Bool
workflowHas = inFile CiJustCheck ".github/workflows/check.yml"
