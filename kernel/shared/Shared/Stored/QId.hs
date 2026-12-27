-- | A question's id, which any run's line may name.
module Shared.Stored.QId (
    QId (..),
    qidText,
    parseQId,
) where

import Data.Ord (Down (..))
import Data.Text (Text)
import GHC.Records (HasField (..))
import Numeric.Natural (Natural)
import Shared.Stored.Id (RunId, numberedText, parseNumbered)

{- | @<asking run>:<n>@. A question keeps it as it climbs, so a parent's and a
child's logs join on it.
-}
data QId = QId RunId Natural
    deriving stock (Eq, Ord, Show)

qidText :: QId -> Text
qidText (QId run n) = numberedText run n

parseQId :: Text -> Maybe QId
parseQId = fmap (uncurry QId) . parseNumbered
