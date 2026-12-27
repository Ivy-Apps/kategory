-- | What a hand-back names as wrong.
module Engine.Run.Stored.Concern (
    Concern (..),
    concernItems,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

{- | What a reviewer's hand-back says that the kernel did not read, one
item per error, for the lead to raise as findings or drop.
-}
newtype Concern = Concern (NonEmpty Text)
    deriving stock (Eq, Show)

concernItems :: Concern -> NonEmpty Text
concernItems (Concern items) = items
