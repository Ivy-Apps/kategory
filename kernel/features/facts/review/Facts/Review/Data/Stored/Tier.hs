-- | A review's tier and the facts of its diff, as the review-lead records them at @review_plan@.
module Facts.Review.Data.Stored.Tier (
    Tier (..),
    Sweep (..),
    tierText,
    tierChoices,
    sweepOf,
    tierNamed,
    DiffFacts (..),
    Tiered (..),
) where

import Data.Text (Text)
import Data.Text qualified as Text

{- | How much a diff risks, as the review-lead judges it. Only a docs-only
diff gets the blockers sweep, so only it carries the sweep's result.
-}
data Tier = DocsOnly Sweep | Code | Sensitive
    deriving stock (Eq, Show)

-- | What the docs-only blockers sweep found.
data Sweep = SweepClean | SweepHit
    deriving stock (Eq, Show, Enum, Bounded)

-- | As @state record review_plan.done@ takes it.
tierText :: Tier -> Text
tierText = \case
    DocsOnly _ -> "docs-only"
    Code -> "code"
    Sensitive -> "sensitive"

-- | Every tier's name, as a usage line offers them: @a|b|c@.
tierChoices :: Text
tierChoices = Text.intercalate "|" . map tierText . tiers $ SweepClean

-- | Every tier at this sweep; only a docs-only diff is swept.
tiers :: Sweep -> [Tier]
tiers sweep = [DocsOnly sweep, Code, Sensitive]

-- | What the tier's sweep found: only a docs-only diff is swept.
sweepOf :: Tier -> Sweep
sweepOf = \case
    DocsOnly sweep -> sweep
    Code -> SweepClean
    Sensitive -> SweepClean

{- | The tier of this name at this sweep, as a log reads it back. A tier
drops what it cannot carry: logs from before 'Facts.Review.Logic.Seed.SweepOffDocs' was refused hold
a sweep hit off docs-only, which the seed rule ignored then too.
-}
tierNamed :: Sweep -> Text -> Maybe Tier
tierNamed sweep raw =
    lookup raw [(tierText tier, tier) | tier <- tiers sweep]

{- | What the review-lead read in the diff, each a fact it judges and the
kernel cannot: the diff changes the data model; it changes tests, or a
mutant survived.
-}
data DiffFacts = DiffFacts
    { changesModel :: Bool
    , changesTests :: Bool
    }
    deriving stock (Eq, Show)

-- | A diff's tier and its facts, as the review-lead records them at @review_plan@.
data Tiered = Tiered {tier :: Tier, facts :: DiffFacts}
    deriving stock (Eq, Show)
