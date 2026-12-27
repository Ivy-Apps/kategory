{- | The stacks a repository uses, each with the marker that shows it, and the
marker of a repository with a UI. A stack names the reference file of the
upgrader skill that says what the standard means for it.
-}
module Flows.Upgrader.Logic.Detect.Stack (
    Stack (..),
    stackId,
    reference,
    stackMarker,
    uiMarker,

    -- * The files the stacks' tools read
    gradleLine,
    gradleBuild,
    cabalFile,
    cargo,
    packageJson,
    pyproject,
    workflow,
) where

import Data.Text (Text)
import Flows.Upgrader.Logic.Detect.Marker (
    Glob,
    LineMatch,
    Marker (..),
    both,
    contains,
    directlyIn,
    extension,
    key,
    nameWith,
    named,
    oneOf,
    within,
 )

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
    Haskell -> Path (oneOf [cabalFile, named ["cabal.project", "stack.yaml"]])
    Nix -> Path (extension [".nix"])
    -- A shebang is a comment line to every Line marker, so a script without
    -- an extension shows no stack.
    Shell -> Path (extension [".sh", ".bash", ".bats"])
    Python -> Path (oneOf [extension [".py"], pyproject])
    Markdown -> Path (extension [".md"])
    GithubActions -> Path workflow
    TypeScript -> Path (oneOf [extension [".ts", ".tsx"], named ["tsconfig.json"]])
    Rust -> Path cargo
    Android -> android

{- | A Gradle build that applies an Android plugin, by its id or by the
manifest every Android module has. Under AGP 9 the ids sit only in the
version catalog: the build files name them by alias.
-}
android :: Marker
android =
    AllOf
        [ Path (named ["settings.gradle", "settings.gradle.kts"])
        , AnyOf
            [ gradleLine (contains "com.android.application")
            , gradleLine (contains "com.android.library")
            , Path (both (named ["AndroidManifest.xml"]) (within [(== "src"), (== "main")]))
            ]
        ]

{- | A repository with a UI, which the snapshot-tests item then applies to:
an Android app with Compose or a View layout, or a web app on a UI
framework. Test tools such as Playwright or Vitest make no UI.
-}
uiMarker :: Marker
uiMarker =
    AnyOf
        [ AllOf
            [ android
            , AnyOf
                [ gradleLine (contains "org.jetbrains.kotlin.plugin.compose")
                , gradleLine (contains "androidx.compose")
                , Line gradleBuild (contains "compose = true")
                , Line gradleBuild (contains "compose true")
                , Path
                    ( both
                        (extension [".xml"])
                        (within [(== "src"), const True, (== "res"), (== "layout")])
                    )
                ]
            ]
        , AnyOf [Line packageJson (key dependency) | dependency <- webUi]
        ]

-- | The UI frameworks of the web, as package.json names them.
webUi :: [Text]
webUi =
    [ "react"
    , "react-dom"
    , "vue"
    , "svelte"
    , "solid-js"
    , "preact"
    , "@angular/core"
    , "lit"
    , "next"
    , "nuxt"
    , "@sveltejs/kit"
    , "astro"
    ]

-- | A line of a Gradle build file or of the version catalog.
gradleLine :: LineMatch -> Marker
gradleLine match = AnyOf [Line gradleBuild match, Line versionCatalog match]

gradleBuild :: Glob
gradleBuild = oneOf [nameWith "" ".gradle", nameWith "" ".gradle.kts"]

-- | Gradle's version catalogs, @gradle/libs.versions.toml@ by default.
versionCatalog :: Glob
versionCatalog = both (directlyIn "gradle" [".toml"]) (nameWith "" ".versions.toml")

cabalFile :: Glob
cabalFile = extension [".cabal"]

cargo :: Glob
cargo = named ["Cargo.toml"]

packageJson :: Glob
packageJson = named ["package.json"]

pyproject :: Glob
pyproject = named ["pyproject.toml"]

-- | GitHub runs only the YAML files directly in the workflows directory.
workflow :: Glob
workflow = directlyIn ".github/workflows" [".yml", ".yaml"]
