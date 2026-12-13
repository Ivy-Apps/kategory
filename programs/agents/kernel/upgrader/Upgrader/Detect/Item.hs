{- | The engineering standard: every item a repository should have, its
priority and the marker that shows it. The single source of the standard:
the report, its verdict and the files the shell reads all derive from here.
-}
module Upgrader.Detect.Item (
    Item (..),
    Priority (..),
    Task (..),
    itemId,
    priority,
    marker,
) where

import Data.Text (Text)
import Upgrader.Detect.Marker (
    Glob,
    Marker (..),
    command,
    directlyIn,
    exactly,
    file,
    inDirNamed,
    namedIn,
    recipe,
    under,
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
    PrTemplate -> P0 (Task 6)
    PropertyTests -> P1
    ArchitectureChecks -> P1
    MutationTesting -> P2

-- | The item is present when its marker holds anywhere in the tree.
marker :: Item -> Marker
marker = \case
    JustfileCheck -> Line justfile (recipe "check")
    Formatter -> AnyOf []
    Linter -> AnyOf []
    UnitTests -> AnyOf []
    SnapshotTests -> AnyOf []
    CiJustCheck ->
        AnyOf
            [ Line workflow (command "just check")
            , Line workflow (command "nix flake check")
            ]
    AgentsMd -> Path (file "AGENTS.md")
    -- Claude Code reads CLAUDE.md, never AGENTS.md: one line imports it.
    ClaudeMdImport -> Line (file "CLAUDE.md") (exactly "@AGENTS.md")
    VisionMd -> Path (file "VISION.md")
    -- adr-tools' doc/adr and MADR's docs/decisions too.
    Adr ->
        AnyOf
            [Path (under dir ".md") | dir <- ["docs/adr", "docs/decisions", "doc/adr"]]
    PrTemplate ->
        AnyOf
            [ Path (namedIn templateDirs ["pull_request_template.md"])
            , Path (inDirNamed templateDirs "pull_request_template")
            ]
    PropertyTests -> AnyOf []
    ArchitectureChecks -> AnyOf []
    MutationTesting -> AnyOf []

-- | Where just looks for its file at the root, by its names in any case.
justfile :: Glob
justfile = namedIn [""] ["justfile", ".justfile"]

-- | GitHub runs only the YAML files directly in the workflows directory.
workflow :: Glob
workflow = directlyIn ".github/workflows" [".yml", ".yaml"]

-- | Where GitHub looks for a pull request template (docs.github.com).
templateDirs :: [FilePath]
templateDirs = ["", ".github", "docs"]
