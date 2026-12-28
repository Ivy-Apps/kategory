-- | Generators of reviewers, their slots and the tier that picks them.
module Facts.Review.Testlib.ReviewerGen (
    genReviewer,
    genSlot,
    genPlaced,
    genRepair,
    genTier,
    genFacts,
) where

import Facts.Review.Data.Stored.Repair (Repair (..))
import Facts.Review.Data.Stored.Reviewer (
    LockedReviewer (..),
    Reviewer (..),
    reviewerId,
 )
import Facts.Review.Data.Stored.Slot (Placed (..), Slot (..))
import Facts.Review.Data.Stored.Tier (DiffFacts (..), Tier (..))
import Facts.Review.Testlib.ShardGen (genShardRef)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.IdGen (genRequirementId)
import Shared.Testlib.TextGen (genText)

-- | Any repair, of every case.
genRepair :: Gen Repair
genRepair =
    Gen.choice
        [ PlaceReread <$> genText
        , PlaceUnread <$> genText
        , ExposureUnread <$> genText
        , VerdictReread <$> genText
        ]

-- | A locked reviewer of any lane and depth, or a group of one to three requirements.
genReviewer :: Gen Reviewer
genReviewer =
    Gen.choice
        [ Locked
            <$> Gen.choice
                [ Blockers <$> Gen.enumBounded
                , pure Regressions
                , pure HouseRules
                , pure DataModel
                , pure Scream
                , pure Tests
                ]
        , Grouped
            <$> Gen.integral (Range.linear 1 20)
            <*> Gen.nonEmpty (Range.linear 1 3) genRequirementId
        ]

-- | A reviewer on the whole diff or a planned shard.
genSlot :: Gen Slot
genSlot = Slot . reviewerId <$> genReviewer <*> genShardRef

-- | A reviewer planted on a shard.
genPlaced :: Gen Placed
genPlaced =
    Placed <$> genReviewer <*> genShardRef

-- | Any tier: docs-only, swept clean or hit, or code, or sensitive.
genTier :: Gen Tier
genTier =
    Gen.choice
        [ DocsOnly <$> Gen.enumBounded
        , pure Code
        , pure Sensitive
        ]

genFacts :: Gen DiffFacts
genFacts = DiffFacts <$> Gen.bool <*> Gen.bool
