-- | What chief reads when the roadmap holds a merge.
module Facts.Roadmap.View.MergeGuard (
    heldWhyText,
    heldFix,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Data.Derived.Standing (HeldWhy (..))
import Facts.Roadmap.Data.Stored.Item (ItemId, itemIdText)
import Shared.Stored.StepArtifact (Sha, shaText)

-- | Why the item is held, as the middle of a sentence. The map is the item's 'Facts.Roadmap.Logic.Merge.finalHeads'.
heldWhyText :: Map ItemId Sha -> HeldWhy -> Text
heldWhyText heads = \case
    NeedsNotMerged needs ->
        "it merges after "
            <> Text.intercalate ", " (map itemIdText (toList needs))
            <> ", not merged yet"
    LacksHeads lowers -> "its branch lacks the final head of " <> headsText heads lowers

-- | The way out that waiting is not. An order not met has none: it is met once the others merge.
heldFix :: Map ItemId Sha -> HeldWhy -> Maybe Text
heldFix heads = \case
    NeedsNotMerged _ -> Nothing
    LacksHeads lowers ->
        Just
            ( "merge into its branch, never rebase: the final head of "
                <> headsText heads lowers
            )

-- | Each item with its final head.
headsText :: Map ItemId Sha -> NonEmpty ItemId -> Text
headsText heads lowers =
    Text.intercalate ", " . map named . Map.toList . Map.restrictKeys heads $ asked
  where
    asked = Set.fromList (toList lowers)
    named (item, sha) = itemIdText item <> " (" <> shaText sha <> ")"
