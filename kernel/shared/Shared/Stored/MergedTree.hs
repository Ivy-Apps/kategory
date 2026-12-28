-- | What merging two trees gives: a git tree, with conflicts in it or none.
module Shared.Stored.MergedTree (TreeId (..), parseTreeId, Merged (..)) where

import Data.Text (Text)
import Shared.Stored.StepArtifact (parseSha, shaText)

-- | A git tree by its id: one content has one id.
newtype TreeId = TreeId Text
    deriving stock (Eq, Show)

-- | A full id only, spelled as a commit's: git names every object alike.
parseTreeId :: Text -> Maybe TreeId
parseTreeId = fmap (TreeId . shaText) . parseSha

{- | A merge's tree. A conflicted one is never what anyone wrote, but it does not
show every conflict: of a file deleted on one side, a binary or a submodule it
holds one side and no marker.
-}
data Merged
    = Clean TreeId
    | -- | With git's report: each conflicted path, then what clashed there.
      Conflicted TreeId Text
    deriving stock (Eq, Show)
