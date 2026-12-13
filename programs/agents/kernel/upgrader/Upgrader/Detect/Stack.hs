{- | The stacks a repository uses, each with the marker that shows it, and the
marker of a repository with a UI. A stack names the reference file of the
upgrader skill that says what the standard means for it.
-}
module Upgrader.Detect.Stack (
    Stack (..),
    stackId,
    reference,
    stackMarker,
    uiMarker,
) where

import Data.Text (Text)
import Upgrader.Detect.Marker (Marker (..))

data Stack
    = Haskell
    | Nix
    | Shell
    | Python
    | Markdown
    | GithubActions
    | TypeScript
    | Rust
    | Android
    deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The report's id, part of its contract: never rename one.
stackId :: Stack -> Text
stackId = \case
    Haskell -> "haskell"
    Nix -> "nix"
    Shell -> "shell"
    Python -> "python"
    Markdown -> "markdown"
    GithubActions -> "github-actions"
    TypeScript -> "typescript"
    Rust -> "rust"
    Android -> "android"

-- | The skill's file for the stack, relative to the skill's directory.
reference :: Stack -> Text
reference stack = "references/stacks/" <> stackId stack <> ".md"

stackMarker :: Stack -> Marker
stackMarker = \case
    Haskell -> AnyOf []
    Nix -> AnyOf []
    Shell -> AnyOf []
    Python -> AnyOf []
    Markdown -> AnyOf []
    GithubActions -> AnyOf []
    TypeScript -> AnyOf []
    Rust -> AnyOf []
    Android -> AnyOf []

-- | A repository with a UI, which the snapshot-tests item then applies to.
uiMarker :: Marker
uiMarker = AnyOf []
