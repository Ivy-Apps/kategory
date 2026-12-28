{- | Whether the roadmap holds the merge of a pull request, and what git tells
for it: whether a branch holds the final head of an item it was built on. The
rule itself is 'mergeHeld'.
-}
module Facts.Roadmap.Workflows.MergeGuard (
    itemOfPr,
    mergeGuard,
    branchHolds,
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Foldable (find, for_, toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Facts.Roadmap.Data.Derived.Roadmap (Roadmap, items)
import Facts.Roadmap.Data.Derived.Standing (HeldWhy)
import Facts.Roadmap.Data.Stored.Item (Item (..), ItemId, samePr)
import Facts.Roadmap.Logic.Merge (Holds (..), finalHeads, mergeHeld)
import Shared.Effects.Git (Fetch (ShaOnOrigin), Git, fetchCommit, mergeBase)
import Shared.Stored.StepArtifact (Branch (..), PrAddress, Sha, shaText)

-- | The live item of this pull request. One in no item is outside the roadmap, which holds nothing of it.
itemOfPr :: PrAddress -> Roadmap -> Maybe ItemId
itemOfPr pr = fmap (.id) . find (any (samePr pr) . (.pr)) . items

{- | Why the item must not merge now, if it must not, or why that could not be
read. The first argument reads whether its branch holds a commit. It is asked
for the final heads alone, and only once the order is met: an order that is not
needs no git.
-}
mergeGuard ::
    (Monad m) =>
    (Sha -> m (Either Text Holds)) ->
    Roadmap ->
    ItemId ->
    m (Either Text (Maybe HeldWhy))
mergeGuard readHolds roadmap item = case mergeHeld (const Holds) roadmap item of
    Just why -> pure (Right (Just why))
    Nothing -> runExceptT $ do
        answers <- traverse answered (toList (finalHeads roadmap item))
        -- 'mergeHeld' asks for these heads alone. Another one would hold the merge.
        let branch sha = fromMaybe Lacks (lookup sha answers)
        pure (mergeHeld branch roadmap item)
  where
    answered sha = (sha,) <$> ExceptT (readHolds sha)

{- | Whether the branch at the first commit holds the second one, both fetched
first; or why that could not be read. No shared history is no answer: a shallow
clone looks the same. Any other failure of git throws, as 'mergeBase' does.
-}
branchHolds :: (Git :> es) => Sha -> Sha -> Eff es (Either Text Holds)
branchHolds tip lower = runExceptT $ do
    for_ [tip, lower] $ \sha -> ExceptT (fetchCommit sha ShaOnOrigin)
    lift (mergeBase tip (Branch (shaText lower))) >>= \case
        Nothing -> throwE (shaText tip <> " and " <> shaText lower <> " share no history here")
        Just base
            | base == lower -> pure Holds
            | otherwise -> pure Lacks
