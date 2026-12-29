{- | Raw trees as the shell hands them over, drawn from a pool of files that
trip the markers: random paths would almost never show a stack, and a
property over them could not fail.
-}
module Flows.Upgrader.Testlib.DetectGen (
    RawTree (..),
    fromRaw,
    genRawTree,
    genPermuted,
    genGrowths,
) where

import Data.Bifunctor (bimap)
import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Flows.Upgrader.Logic.Detect.Marker (RepoPath, Tree, treeFrom)
import Flows.Upgrader.Testlib.Fixtures (atStandard, pathOf)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

-- | What 'Flows.Upgrader.Logic.Detect.Marker.treeFrom' takes: git's paths and the bytes read.
data RawTree = RawTree
    { paths :: [RepoPath]
    , contents :: [(RepoPath, ByteString)]
    }
    deriving stock (Show)

-- | The tree the shell would build from what git listed and what it read.
fromRaw :: RawTree -> Tree
fromRaw raw = treeFrom raw.paths raw.contents

{- | Files of the pool, some listed twice as git lists an unmerged path, some
left unread as a file that cannot be read is.
-}
genRawTree :: Gen RawTree
genRawTree = do
    files <- Gen.subsequence pool
    repeated <- Gen.subsequence files
    readable <- Gen.subsequence files
    pure RawTree {paths = map fst (files <> repeated), contents = readable}

-- | The same tree, its paths and its contents each in another order.
genPermuted :: RawTree -> Gen RawTree
genPermuted tree = RawTree <$> Gen.shuffle tree.paths <*> Gen.shuffle tree.contents

{- | A read tree of the pool, and each tree it grows into by one more file
of the pool: always at a fresh path, since new bytes at a listed path can
drop a marker. Every fresh file, not one drawn: a marker that one file
breaks is caught whenever the tree shows it.
-}
genGrowths :: Gen (RawTree, [RawTree])
genGrowths = do
    shuffled <- Gen.shuffle pool
    -- Small trees too: in a large one most stacks show already.
    kept <- Gen.int (Range.linear 0 (length pool))
    let (files, fresh) = splitAt kept shuffled
    pure (readAll files, [readAll (added : files) | added <- fresh])
  where
    readAll files = RawTree {paths = map fst files, contents = files}

{- | One file per path that shows each stack, the UI and every item, beside
files that show nothing.
-}
pool :: [(RepoPath, ByteString)]
pool =
    -- One content per path, as the shell reads each file once.
    map (bimap pathOf encodeUtf8) . Map.toList . Map.fromList $ files
  where
    files :: [(FilePath, Text)]
    files =
        atStandard
            <> [ ("app/src/main/res/layout/activity_main.xml", "<LinearLayout />\n")
               , ("pkg/pkg.cabal", "test-suite pkg-test\n")
               , ("flake.nix", "{ outputs = _: { formatter = 1; }; }\n")
               , ("bin/run.sh", "#!/usr/bin/env bash\necho ok\n")
               , ("pyproject.toml", "[tool.ruff]\n")
               , ("tests/test_mod.py", "")
               , ("README.md", "# Foo\n")
               , ("web/tsconfig.json", "{}\n")
               , ("web/src/index.ts", "")
               , ("web/package.json", "{\"dependencies\": {\"react\": \"19.0.0\"}}\n")
               , ("crates/a/Cargo.toml", "[package]\n")
               , ("notes/todo.txt", "nothing to see\n")
               , ("src/Main.hs", "module Main where\n")
               ]
