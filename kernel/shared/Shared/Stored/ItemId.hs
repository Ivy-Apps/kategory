{- | A roadmap item's id: what a merge names its item by.
Apart from "Facts.Roadmap.Data.Stored.Item", so a process's log can name an
item without the fact.
-}
module Shared.Stored.ItemId (
    ItemId,
    itemIdText,
    newItemId,
    parseItemId,
) where

import Data.Text (Text)
import Shared.Stored.Id (newPlanWord, planWord)

{- | An item by the id its author gives it. Built by 'newItemId' from a
command's input, or by 'parseItemId' from the log.
-}
newtype ItemId = ItemId Text
    deriving stock (Eq, Ord, Show)

itemIdText :: ItemId -> Text
itemIdText (ItemId item) = item

newItemId :: Text -> Either Text ItemId
newItemId = fmap ItemId . newPlanWord "item"

parseItemId :: Text -> Either Text ItemId
parseItemId = fmap ItemId . planWord "item"
