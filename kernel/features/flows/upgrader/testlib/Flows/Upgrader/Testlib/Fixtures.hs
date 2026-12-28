-- | Fixture trees: each a list of paths and contents, never files in the repo.
module Flows.Upgrader.Testlib.Fixtures (
    treeOf,
    pathOf,
    present,
    listed,
    stacksOf,
    uiOf,
    rendered,

    -- * Trees
    androidComposeFresh,
    androidViews,
    androidCatalogOnly,
    atStandard,
    currentAdrs,

    -- * Frozen trees
    kategory,
    frozenTree,
) where

import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Flows.Upgrader.Logic.Detect (
    Finding (..),
    Report,
    detect,
    items,
    stacks,
    ui,
 )
import Flows.Upgrader.Logic.Detect.Item (Item)
import Flows.Upgrader.Logic.Detect.Marker (
    RepoPath,
    Tree,
    repoPath,
    toFilePath,
    treeFrom,
 )
import Flows.Upgrader.Logic.Detect.Stack (Stack)
import Flows.Upgrader.View.Detect (render)
import System.Directory (doesFileExist)
import System.FilePath ((<.>), (</>))

-- | The tree of these tracked files, each read as the shell reads it.
treeOf :: [(FilePath, Text)] -> Tree
treeOf files = treeFrom (map fst parsed) parsed
  where
    parsed = map (bimap pathOf encodeUtf8) files

-- | A fixture's path, which is always a repo path.
pathOf :: FilePath -> RepoPath
pathOf path = fromMaybe (error ("not a repo path: " <> path)) (repoPath path)

-- | Whether the report on these files has the item.
present :: Item -> [(FilePath, Text)] -> Bool
present item =
    elem item . map (.item) . filter (.present) . items . reportOn

-- | The items the report on these files lists, present or not.
listed :: [(FilePath, Text)] -> [Item]
listed = map (.item) . items . reportOn

-- | The stacks the report on these files names.
stacksOf :: [(FilePath, Text)] -> [Stack]
stacksOf = stacks . reportOn

-- | Whether the report on these files says the repository has a UI.
uiOf :: [(FilePath, Text)] -> Bool
uiOf = ui . reportOn

reportOn :: [(FilePath, Text)] -> Report
reportOn = detect . treeOf

-- | The report as @upgrader-detect@ prints it.
rendered :: Report -> Text
rendered = decodeUtf8 . Lazy.toStrict . render

{- | A fresh Android Studio Empty Activity project under AGP 9, its marker
lines verbatim from a generated one: the plugin ids and the Compose groups
sit only in the version catalog, and no Kotlin Android plugin is applied.
-}
androidComposeFresh :: [(FilePath, Text)]
androidComposeFresh =
    [ (".gitignore", "*.iml\n.gradle\n/local.properties\n")
    , ("app/.gitignore", "/build\n")
    ,
        ( "app/build.gradle.kts"
        , "plugins {\n\
          \    alias(libs.plugins.android.application)\n\
          \    alias(libs.plugins.kotlin.compose)\n\
          \}\n\
          \android {\n\
          \    buildFeatures {\n\
          \        compose = true\n\
          \    }\n\
          \}\n\
          \dependencies {\n\
          \    implementation(platform(libs.androidx.compose.bom))\n\
          \    implementation(libs.androidx.compose.ui)\n\
          \}\n"
        )
    , ("app/src/main/AndroidManifest.xml", "<manifest />\n")
    , ("app/src/main/java/com/example/myapplication/MainActivity.kt", "")
    , ("app/src/main/java/com/example/myapplication/ui/theme/Color.kt", "")
    , ("app/src/main/java/com/example/myapplication/ui/theme/Theme.kt", "")
    , ("app/src/main/java/com/example/myapplication/ui/theme/Type.kt", "")
    , ("app/src/main/keepRules/rules.keep", "")
    , ("app/src/main/res/values/themes.xml", "")
    , ("app/src/main/res/values/strings.xml", "")
    , ("app/src/main/res/values/colors.xml", "")
    , ("app/src/test/java/com/example/myapplication/ExampleUnitTest.kt", "")
    ,
        ( "app/src/androidTest/java/com/example/myapplication/ExampleInstrumentedTest.kt"
        , ""
        )
    ,
        ( "build.gradle.kts"
        , "plugins {\n\
          \    alias(libs.plugins.android.application) apply false\n\
          \    alias(libs.plugins.kotlin.compose) apply false\n\
          \}\n"
        )
    , ("gradle.properties", "android.useAndroidX=true\n")
    , ("gradle/gradle-daemon-jvm.properties", "")
    ,
        ( "gradle/libs.versions.toml"
        , "[versions]\n\
          \agp = \"9.2.1\"\n\
          \composeBom = \"2026.02.01\"\n\
          \[libraries]\n\
          \androidx-compose-bom = { group = \"androidx.compose\", name = \"compose-bom\", version.ref = \"composeBom\" }\n\
          \androidx-compose-ui = { group = \"androidx.compose.ui\", name = \"ui\" }\n\
          \[plugins]\n\
          \android-application = { id = \"com.android.application\", version.ref = \"agp\" }\n\
          \kotlin-compose = { id = \"org.jetbrains.kotlin.plugin.compose\", version.ref = \"kotlin\" }\n"
        )
    , ("gradle/wrapper/gradle-wrapper.jar", "")
    , ("gradle/wrapper/gradle-wrapper.properties", "")
    , ("gradlew", "#!/bin/sh\n")
    , ("gradlew.bat", "")
    ,
        ( "settings.gradle.kts"
        , "pluginManagement {\n\
          \    repositories {\n\
          \        google {\n\
          \            content {\n\
          \                includeGroupByRegex(\"com\\\\.android.*\")\n\
          \            }\n\
          \        }\n\
          \    }\n\
          \}\n\
          \plugins {\n\
          \    id(\"org.gradle.toolchains.foojay-resolver-convention\") version \"1.0.0\"\n\
          \}\n\
          \rootProject.name = \"My Application\"\n\
          \include(\":app\")\n"
        )
    ]

-- | An Android app on Views: its plugin by id, a layout, no Compose.
androidViews :: [(FilePath, Text)]
androidViews =
    [ ("settings.gradle.kts", "include(\":app\")\n")
    , ("app/build.gradle.kts", "plugins {\n    id(\"com.android.application\")\n}\n")
    , ("app/src/main/res/layout/activity_main.xml", "<LinearLayout />\n")
    ]

{- | An Android app whose build files name the Android and Compose plugins
only by their catalog aliases.
-}
androidCatalogOnly :: [(FilePath, Text)]
androidCatalogOnly =
    [ ("settings.gradle.kts", "include(\":app\")\n")
    ,
        ( "app/build.gradle.kts"
        , "plugins {\n\
          \    alias(libs.plugins.android.application)\n\
          \    alias(libs.plugins.kotlin.compose)\n\
          \}\n"
        )
    ,
        ( "gradle/libs.versions.toml"
        , "[plugins]\n\
          \android-application = { id = \"com.android.application\", version.ref = \"agp\" }\n\
          \kotlin-compose = { id = \"org.jetbrains.kotlin.plugin.compose\", version.ref = \"kotlin\" }\n"
        )
    ]

-- | An ADR, its index and the rule that loads them: current ADRs.
currentAdrs :: [(FilePath, Text)]
currentAdrs =
    [
        ( "docs/adr/0000-index.md"
        , "- [Record decisions](0001-record-decisions.md)\n\nNext number: 0002.\n"
        )
    , ("docs/adr/0001-record-decisions.md", "# Record decisions\n")
    , (".claude/rules/adr.md", "---\npaths:\n  - \"docs/adr/**\"\n---\n")
    ]

-- | A Haskell library with an Android app that has every item.
atStandard :: [(FilePath, Text)]
atStandard =
    androidComposeFresh
        <> currentAdrs
        <> [ ("AGENTS.md", "# Rules\n")
           , ("CLAUDE.md", "@AGENTS.md\n")
           , ("VISION.md", "# Vision\n")
           , (".github/pull_request_template.md", "## Summary\n")
           ,
               ( ".github/workflows/ci.yml"
               , "    steps:\n      - run: nix develop -c just check\n"
               )
           ,
               ( "Justfile"
               , "check: lint test\n\nfmt:\n    treefmt\n\nmutation:\n    just mutate\n"
               )
           , (".hlint.yaml", "- ignore: {name: Use camelCase}\n")
           , ("lib/lib.cabal", "test-suite lib-test\n  build-depends: hedgehog\n")
           , ("lib/src/Lib.hs", "module Lib where\n")
           , ("deslop/rules/architecture.yaml", "rules: []\n")
           , ("app/src/test/snapshots/images/MainActivityTest_greeting.png", "")
           ]

{- | Kategory's own tree at e9bf949: every path @git ls-tree@ listed there,
each with the bytes of its file when the fixture froze them. Only the files
a marker reads were frozen, each as @<path>.txt@, a suffix no repo tool
formats, lints or loads.
-}
kategory :: IO [(RepoPath, Maybe ByteString)]
kategory = do
    paths <- map pathOf . lines <$> readFile (dir <.> "paths")
    traverse (\path -> (path,) <$> frozen (dir </> toFilePath path <.> "txt")) paths
  where
    dir = "features/flows/upgrader/testlib/fixtures/kategory-e9bf949"
    frozen file =
        doesFileExist file >>= \case
            True -> Just <$> ByteString.readFile file
            False -> pure Nothing

-- | The tree of a frozen list of files, as the shell reads it.
frozenTree :: [(RepoPath, Maybe ByteString)] -> Tree
frozenTree files =
    treeFrom (map fst files) [(path, bytes) | (path, Just bytes) <- files]
