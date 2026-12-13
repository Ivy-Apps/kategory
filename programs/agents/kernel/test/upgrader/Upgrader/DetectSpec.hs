-- | The rules of the standard on fixture trees, the verdict and the JSON.
module Upgrader.DetectSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotContain)
import Upgrader.Detect (
    Finding (..),
    Report (..),
    Verdict (..),
    detect,
    verdict,
    wantsContent,
 )
import Upgrader.Detect.Item (Item (..))
import Upgrader.Detect.Stack (Stack (..))
import Upgrader.Fixtures (listed, pathOf, present, rendered, treeOf)
import Upgrader.Golden (golden)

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
                (\path -> present Adr [(path, "")])
                ["docs/adr/0001-x.md", "docs/decisions/0001-x.md", "doc/adr/old/0001-x.md"]
                `shouldBe` [True, True, True]
        it "is not a file beside those directories or of another kind" $
            map
                (\path -> present Adr [(path, "")])
                ["docs/adr-notes.md", "docs/adr/README.txt", "adr/0001-x.md"]
                `shouldBe` [False, False, False]

    describe "pr-template" $ do
        it "is GitHub's file at the root, in .github or docs, in any case" $
            map
                (\path -> present PrTemplate [(path, "")])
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
                (\path -> present PrTemplate [(path, "")])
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

    describe "the shell's read set" $
        it "is the files a Line marker looks into" $
            map
                (wantsContent . pathOf)
                [ "Justfile"
                , "CLAUDE.md"
                , ".github/workflows/ci.yml"
                , "AGENTS.md"
                , "src/Main.hs"
                ]
                `shouldBe` [True, True, True, False, False]

    describe "the report" $
        it "lists snapshot-tests only for a repository with a UI" $
            listed [("AGENTS.md", "")] `shouldNotContain` [SnapshotTests]

    describe "verdict" $ do
        it "is at standard when every P0 item is present, whatever P1 and P2" $
            verdict (findings [PropertyTests, MutationTesting]) `shouldBe` AtStandard
        it "names every missing P0 item, in the report's order" $
            verdict (findings [VisionMd, Linter, PropertyTests])
                `shouldBe` Below (Linter :| [VisionMd])

    describe "the JSON" $ do
        it "of a repository at standard" $
            golden "at-standard.json" . rendered $
                Report
                    { items = findings []
                    , stacks = [Haskell, Android]
                    , ui = True
                    }
        it "of a repository below it" $
            golden "below.json" . rendered . detect . treeOf $
                [("AGENTS.md", ""), ("CLAUDE.md", "@AGENTS.md\n"), ("Justfile", "check:\n")]

-- | Every item, all present but the ones named.
findings :: [Item] -> [Finding]
findings missing =
    [Finding {item, present = item `notElem` missing} | item <- [minBound ..]]

justfileHas :: Text -> Bool
justfileHas content = present JustfileCheck [("Justfile", content)]

workflowHas :: Text -> Bool
workflowHas content = present CiJustCheck [(".github/workflows/check.yml", content)]
