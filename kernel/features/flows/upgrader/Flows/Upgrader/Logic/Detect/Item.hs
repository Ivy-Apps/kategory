{- | The engineering standard: every item a repository should have, its
priority and the marker that shows it. The single source of the standard:
the report, its verdict and the files the shell reads all derive from here.
-}
module Flows.Upgrader.Logic.Detect.Item (
    Item (..),
    Priority (..),
    Task (..),
    itemId,
    priority,
    marker,
    adrDirs,
) where

import Data.List (isSuffixOf)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Flows.Upgrader.Logic.Adr (checkAdrs)
import Flows.Upgrader.Logic.Detect.Marker (
    Glob,
    Marker (..),
    RepoPath,
    assigns,
    both,
    command,
    contains,
    directlyIn,
    exactly,
    extension,
    file,
    inDirNamed,
    key,
    nameWith,
    named,
    namedIn,
    oneOf,
    recipe,
    repoPath,
    starts,
    toFilePath,
    under,
    within,
 )
import Flows.Upgrader.Logic.Detect.Stack (
    cabalFile,
    cargo,
    gradleBuild,
    gradleLine,
    packageJson,
    pyproject,
    workflow,
 )

-- | In the report's order: P0 first, by the task that brings each.
data Item
    = JustfileCheck
    | Formatter
    | Linter
    | UnitTests
    | -- | Only a repository with a UI has it.
      SnapshotTests
    | CiJustCheck
    | AgentsMd
    | ClaudeMdImport
    | VisionMd
    | Adr
    | -- | The ADRs state only current decisions, and a rule names their dir.
      AdrCurrent
    | PrTemplate
    | PropertyTests
    | ArchitectureChecks
    | MutationTesting
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The bootstrap breakdown's task that brings a P0 item, by its number.
newtype Task = Task Int
    deriving stock (Eq, Show)

-- | P0 is the standard; P1 and P2 are worth having, and no task brings them.
data Priority = P0 Task | P1 | P2
    deriving stock (Eq, Show)

-- | The report's id, part of its contract: never rename one.
itemId :: Item -> Text
itemId = \case
    JustfileCheck -> "justfile-check"
    Formatter -> "formatter"
    Linter -> "linter"
    UnitTests -> "unit-tests"
    SnapshotTests -> "snapshot-tests"
    CiJustCheck -> "ci-just-check"
    AgentsMd -> "agents-md"
    ClaudeMdImport -> "claude-md-import"
    VisionMd -> "vision-md"
    Adr -> "adr"
    AdrCurrent -> "adr-current"
    PrTemplate -> "pr-template"
    PropertyTests -> "property-tests"
    ArchitectureChecks -> "architecture-checks"
    MutationTesting -> "mutation-testing"

priority :: Item -> Priority
priority = \case
    JustfileCheck -> P0 (Task 1)
    Formatter -> P0 (Task 2)
    Linter -> P0 (Task 3)
    UnitTests -> P0 (Task 4)
    SnapshotTests -> P0 (Task 4)
    CiJustCheck -> P0 (Task 5)
    AgentsMd -> P0 (Task 6)
    ClaudeMdImport -> P0 (Task 6)
    VisionMd -> P0 (Task 6)
    Adr -> P0 (Task 6)
    AdrCurrent -> P0 (Task 6)
    PrTemplate -> P0 (Task 6)
    PropertyTests -> P1
    ArchitectureChecks -> P1
    MutationTesting -> P2

{- | The item is present when its marker holds anywhere in the tree: one
item per repository, so one stack's tool is enough. Markers sit at any depth
unless a tool reads its file at the root only.
-}
marker :: Item -> Marker
marker = \case
    JustfileCheck -> Line justfile (recipe "check")
    Formatter ->
        AnyOf
            [ Line justfile (recipe "fmt")
            , Path
                ( oneOf
                    [ named
                        [ "treefmt.toml"
                        , ".treefmt.toml"
                        , "fourmolu.yaml"
                        , ".ormolu"
                        , "rustfmt.toml"
                        , ".rustfmt.toml"
                        ]
                    , ruffConfig
                    , biomeConfig
                    , nameWith ".prettierrc" ""
                    , nameWith "prettier.config." ""
                    ]
                )
            , Line flake (assigns "formatter")
            , Line flake (contains "treefmt-nix")
            , Line pyproject (exactly "[tool.ruff]")
            , Line pyproject (starts "[tool.ruff.format")
            , Line packageJson (key "prettier")
            , gradleLine (contains "com.diffplug.spotless")
            , gradleLine (contains "ktfmt")
            ]
    Linter ->
        AnyOf
            [ Path
                ( oneOf
                    [ named
                        [ ".hlint.yaml"
                        , "statix.toml"
                        , "clippy.toml"
                        , ".clippy.toml"
                        , "lint-baseline.xml"
                        , "detekt.yml"
                        , ".shellcheckrc"
                        , "pyrightconfig.json"
                        , "mypy.ini"
                        , ".mypy.ini"
                        , ".typos.toml"
                        , "typos.toml"
                        , "_typos.toml"
                        , "lychee.toml"
                        ]
                    , ruffConfig
                    , biomeConfig
                    , nameWith "eslint.config." ""
                    , nameWith ".eslintrc" ""
                    , nameWith ".markdownlint" ""
                    , namedIn ["", ".github"] ["actionlint.yaml", "actionlint.yml"]
                    , namedIn ["", ".github"] ["zizmor.yml", "zizmor.yaml"]
                    ]
                )
            , AnyOf
                [ Line source (command tool)
                | source <- [justfile, flake]
                , tool <- ["hlint", "statix", "shellcheck", "actionlint", "zizmor", "clippy"]
                ]
            , AnyOf
                [ Line pyproject (starts section)
                | section <-
                    ["[tool.ruff.lint", "[tool.basedpyright", "[tool.pyright", "[tool.mypy"]
                ]
            , Line packageJson (key "eslint")
            , Line packageJson (key "@biomejs/biome")
            , Line gradleBuild (starts "lint {")
            , gradleLine (contains "detekt")
            ]
    -- Rust's #[test] starts as a comment would, so only a tests/ directory
    -- shows Rust tests.
    UnitTests ->
        AnyOf
            [ Line cabalFile (starts "test-suite")
            , Path
                ( oneOf
                    [ nameWith "test_" ".py"
                    , nameWith "" "_test.py"
                    , extension [".bats"]
                    , oneOf
                        [ nameWith "" (kind <> language)
                        | kind <- [".test", ".spec"]
                        , language <- [".ts", ".tsx", ".js", ".jsx"]
                        ]
                    , both (extension [".rs"]) (within [(== "tests")])
                    , within [(== "src"), (== "test")]
                    ]
                )
            , Line pyproject (starts "[tool.pytest")
            , Line packageJson (key "vitest")
            , Line packageJson (key "jest")
            , Line flake (assigns "checks")
            ]
    -- The goldens themselves: Paparazzi's, Roborazzi's, Playwright's and
    -- Vitest's, each in its tool's default directory.
    SnapshotTests ->
        AnyOf
            [ Path
                ( oneOf
                    [ within [(== "src"), (== "test"), (== "snapshots")]
                    , within [(== "src"), const True, (== "screenshots")]
                    , within [("-snapshots" `isSuffixOf`)]
                    , within [(== "__screenshots__")]
                    ]
                )
            , gradleLine (contains "paparazzi")
            , gradleLine (contains "roborazzi")
            ]
    CiJustCheck ->
        AnyOf
            [ Line workflow (command "just check")
            , Line workflow (command "nix flake check")
            ]
    AgentsMd -> Path (file "AGENTS.md")
    -- Claude Code reads CLAUDE.md, never AGENTS.md: one line imports it.
    ClaudeMdImport -> Line (file "CLAUDE.md") (exactly "@AGENTS.md")
    VisionMd -> Path (file "VISION.md")
    Adr -> Path adrs
    -- Only the ADRs and the instruction files are scanned for references:
    -- an agent reads those, and a whole-tree scan would read every file.
    AdrCurrent ->
        AllOf
            [ AnyOf [Line rules (contains (Text.pack (toFilePath dir))) | dir <- adrDirs]
            , Files
                (oneOf [rules, file "CLAUDE.md", file "AGENTS.md", adrs])
                (null . checkAdrs adrDirs)
            ]
    PrTemplate ->
        AnyOf
            [ Path (namedIn templateDirs ["pull_request_template.md"])
            , Path (inDirNamed templateDirs "pull_request_template")
            ]
    PropertyTests ->
        AnyOf
            [ AnyOf
                [Line cabalFile (contains tool) | tool <- ["hedgehog", "QuickCheck", "falsify"]]
            , Line pyproject (contains "hypothesis")
            , Line packageJson (key "fast-check")
            , Line cargo (contains "proptest")
            , Line cargo (contains "quickcheck")
            , gradleLine (contains "kotest-property")
            ]
    ArchitectureChecks ->
        AnyOf
            [ Path (directlyIn "deslop/rules" [".yaml", ".yml"])
            , Path (named [".importlinter"])
            , Path (nameWith ".dependency-cruiser." "")
            , Line pyproject (starts "[tool.importlinter")
            , gradleLine (contains "konsist")
            ]
    MutationTesting ->
        AnyOf
            [ Line justfile (recipe "mutation")
            , Line justfile (recipe "mutation-diff")
            , Path
                ( oneOf
                    [ nameWith "stryker.config." ""
                    , nameWith "stryker.conf." ""
                    , file ".cargo/mutants.toml"
                    ]
                )
            , Line pyproject (starts "[tool.mutmut")
            , Line cabalFile (contains "sydtest-mutation")
            , gradleLine (contains "pitest")
            ]

{- | Where ADRs live: Nygard's docs/adr, adr-tools' doc/adr and MADR's docs/decisions.
The review's ADR index keeps its own, wider list in
'Facts.Review.Logic.Adr.fallbackDirs': it finds one ADR directory to index, this
one every directory to scan, and neither program depends on the other.
-}
adrDirs :: [RepoPath]
-- Each name is relative and non-empty, so 'repoPath' drops none.
adrDirs = mapMaybe repoPath ["docs/adr", "docs/decisions", "doc/adr"]

-- | The Markdown files below an ADR directory.
adrs :: Glob
adrs = oneOf [under (toFilePath dir) ".md" | dir <- adrDirs]

-- | Claude Code's rules, which load by path.
rules :: Glob
rules = under ".claude/rules" ".md"

-- | Where just looks for its file at the root, by its names in any case.
justfile :: Glob
justfile = namedIn [""] ["justfile", ".justfile"]

-- | The flake the repository exposes: its outputs are the root's.
flake :: Glob
flake = file "flake.nix"

-- | Ruff's own config files: one tool that both formats and lints.
ruffConfig :: Glob
ruffConfig = named ["ruff.toml", ".ruff.toml"]

-- | Biome's config files: one tool that both formats and lints.
biomeConfig :: Glob
biomeConfig = named ["biome.json", "biome.jsonc"]

-- | Where GitHub looks for a pull request template (docs.github.com).
templateDirs :: [FilePath]
templateDirs = ["", ".github", "docs"]
