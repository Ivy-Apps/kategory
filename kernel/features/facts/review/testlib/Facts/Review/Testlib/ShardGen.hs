-- | Generators of a review's shards, and a plan split over them.
module Facts.Review.Testlib.ShardGen (
    Split (..),
    splitPlan,
    plannedShard,
    genSplitRef,
    genShardRef,
    genRaisedIn,
    genRaise,
    genShard,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Facts.Review.Data.Stored.Raise qualified as Log (
    Raise (..),
    RaisedIn (..),
 )
import Facts.Review.Data.Stored.Shard qualified as Log (
    Shard (..),
    ShardScope (..),
 )
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Testlib.FindingGen qualified as Review
import Facts.Review.Testlib.Fixtures qualified as ReviewFixture
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Id (ShardId, SpanId (..))
import Shared.Testlib.IdGen (genShardId)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.Spelled (shardIds, titled)
import Shared.Testlib.TextGen (genNonBlank)

-- | A shard planned under the id: one file.
plannedShard :: ShardId -> Log.Shard
plannedShard shard =
    Log.Shard
        shard
        (titled "a part of the diff")
        (titled "its files change together")
        (ReviewFixture.path "src/Main.hs" :| [])
        []
        []
        Log.Whole

genShardRef :: Gen Log.ShardRef
genShardRef = Gen.choice [pure Log.WholeDiff, Log.Planned <$> genShardId]

genRaisedIn :: Gen Log.RaisedIn
genRaisedIn =
    Gen.choice
        [ Log.ThisRound <$> genShardRef <*> Gen.maybe (SpanId <$> genIJsonNatural)
        , Log.PostedIn <$> Review.genRound
        ]

genRaise :: Gen Log.Raise
genRaise = Gen.choice [Log.At <$> genRaisedIn, Log.FromConcern <$> Review.genFindingNo]

-- | How a review reads the diff: whole, or in the shards the lead plans.
data Split = Whole | Sharded
    deriving stock (Show, Enum, Bounded)

-- | The shards a review of the split plans: none, or every one 'genShardId' draws.
splitPlan :: Split -> [Log.Shard]
splitPlan = \case
    Whole -> []
    Sharded -> map plannedShard shardIds

-- | A shard a review of the split reads a file or raises a finding in.
genSplitRef :: Split -> Gen Log.ShardRef
genSplitRef = \case
    Whole -> pure Log.WholeDiff
    Sharded -> Log.Planned <$> genShardId

-- | A shard of one to three files, reading a few more, porting from none to a few, of either scope.
genShard :: Gen Log.Shard
genShard =
    Log.Shard
        <$> genShardId
        <*> genNonBlank
        <*> genNonBlank
        <*> Gen.nonEmpty (Range.linear 1 3) Review.genPath
        <*> Gen.list (Range.linear 0 2) Review.genPath
        <*> Gen.list (Range.linear 0 2) Review.genPath
        <*> Gen.enumBounded
