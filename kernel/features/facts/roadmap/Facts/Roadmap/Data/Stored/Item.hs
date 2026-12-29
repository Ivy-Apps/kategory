{- | An item of the roadmap: one pull request to main, who builds it from
which brief, and the items it needs first.
-}
module Facts.Roadmap.Data.Stored.Item (
    Item (..),
    ItemId,
    itemIdText,
    newItemId,
    parseItemId,
    Role (..),
    roleText,
    Until (..),
    untilText,
    Source (..),
    samePr,
) where

import Data.Set (Set)
import Data.Text (Text)
import Shared.Stored.Id (EventRef)
import Shared.Stored.ItemId (ItemId, itemIdText, newItemId, parseItemId)
import Shared.Stored.StepArtifact (PrAddress (..), Url, sameRepo)

data Item = Item
    { id :: ItemId
    , issues :: [Url]
    -- ^ The issues that hold its design.
    , brief :: EventRef
    -- ^ The line that stored its engineer's prompt.
    , role :: Role
    , after :: Set ItemId
    -- ^ The items it needs.
    , until :: Until
    , pr :: Maybe PrAddress
    , source :: Source
    }
    deriving stock (Eq, Show)

-- | The lead that builds the item.
data Role = Engineer | TenXEngineer
    deriving stock (Bounded, Enum, Eq, Show)

-- | The role as a command and the log spell it.
roleText :: Role -> Text
roleText = \case
    Engineer -> "engineer"
    TenXEngineer -> "10x-engineer"

-- | When the item is done: its pull request merged, or its change live on the machine too.
data Until = UntilMerged | UntilLive
    deriving stock (Bounded, Enum, Eq, Show)

-- | The end as a command and the log spell it.
untilText :: Until -> Text
untilText = \case
    UntilMerged -> "merged"
    UntilLive -> "live"

-- | Where the item was first added: in this run, or at a line of the run it was taken from.
data Source = AddedHere | TakenFrom EventRef
    deriving stock (Eq, Show)

-- | Whether both are one pull request. GitHub reads a repo in any letter case, by 'sameRepo'.
samePr :: PrAddress -> PrAddress -> Bool
samePr left right = sameRepo left.repo right.repo && left.number == right.number
