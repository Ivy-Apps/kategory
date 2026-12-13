-- | Fixture trees: each a list of paths and contents, never files in the repo.
module Upgrader.Fixtures (
    treeOf,
    pathOf,
    present,
    listed,
    rendered,
) where

import Data.ByteString.Lazy qualified as Lazy
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Upgrader.Detect (Finding (..), Report (..), detect, render)
import Upgrader.Detect.Item (Item)
import Upgrader.Detect.Marker (RepoPath, Tree, repoPath, treeFrom)

-- | The tree of these tracked files, each read as the shell reads it.
treeOf :: [(FilePath, Text)] -> Tree
treeOf files =
    treeFrom
        (map fst parsed)
        [(path, encodeUtf8 content) | (path, content) <- parsed]
  where
    parsed = [(pathOf path, content) | (path, content) <- files]

-- | A fixture's path, which is always a repo path.
pathOf :: FilePath -> RepoPath
pathOf path = fromMaybe (error ("not a repo path: " <> path)) (repoPath path)

-- | Whether the report on these files has the item.
present :: Item -> [(FilePath, Text)] -> Bool
present item files =
    item
        `elem` [finding.item | finding <- (detect (treeOf files)).items, finding.present]

-- | The items the report on these files lists, present or not.
listed :: [(FilePath, Text)] -> [Item]
listed files = [finding.item | finding <- (detect (treeOf files)).items]

-- | The report as @upgrader-detect@ prints it.
rendered :: Report -> Text
rendered = decodeUtf8 . Lazy.toStrict . render
