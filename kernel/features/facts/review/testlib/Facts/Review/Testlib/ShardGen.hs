-- | Generators of a review's shards, and a plan split over them.
module Facts.Review.Testlib.ShardGen (
    Split (..),
    splitPlan,
    plannedShard,
    shardOver,
    planShard,
    plannedAll,
    withIndex,
    diffOf,
    changed,
    genSplitRef,
    genShardRef,
    genRaisedIn,
    genRaise,
    genShard,
) where

import Control.Monad (foldM)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Facts.Review.Data.Derived.ReviewLog (ReviewLog)
import Facts.Review.Data.Stored.Raise qualified as Log (
    Raise (..),
    RaisedIn (..),
 )
import Facts.Review.Data.Stored.Shard qualified as Log (
    Shard (..),
    ShardScope (..),
 )
import Facts.Review.Data.Stored.Slot qualified as Log (ShardRef (..))
import Facts.Review.Data.Stored.Source (
    Change (Modified),
    Diff (..),
    DiffFile,
    Source (DiffIndex),
    SourceOrigin (Gathered),
 )
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Testlib.FindingGen qualified as Review
import Facts.Review.Testlib.Fixtures qualified as ReviewFixture
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.FilePath (Path)
import Shared.Stored.Id (ShardId, SpanId (..))
import Shared.Testlib.IdGen (genShardId)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.Spelled (fromRight', shardId, shardIds, titled)
import Shared.Testlib.TextGen (genNonBlank)

-- | A shard planned under the id: one file.
plannedShard :: ShardId -> Log.Shard
plannedShard shard = shardOver shard (ReviewFixture.path "src/Main.hs" :| [])

-- | A shard planned under the id, assigning these paths.
shardOver :: ShardId -> NonEmpty Path -> Log.Shard
shardOver shard assigned =
    Log.Shard
        shard
        (titled "a part of the diff")
        (titled "its files change together")
        assigned
        []
        []
        Log.Whole

-- | 'shardOver' of the id and paths as spelled.
planShard :: Text -> [Text] -> Log.Shard
planShard id' = shardOver (shardId id') . fmap ReviewFixture.path . NonEmpty.fromList

-- | The log of a review that planned these shards, in order.
plannedAll :: [Log.Shard] -> ReviewLog
plannedAll = fromRight' . foldM (flip Log.planned) Log.empty

-- | The log with the diff index of these files gathered.
withIndex :: ReviewLog -> [DiffFile] -> ReviewLog
withIndex log' files =
    fromRight' . Log.gathered Gathered (DiffIndex (diffOf files)) $ log'

-- | A diff of these files, after no posted round.
diffOf :: [DiffFile] -> Diff
diffOf files =
    Diff
        { base = Nothing
        , headSha = Nothing
        , lastPosted = Nothing
        , files
        , lines = Nothing
        }

changed :: Text -> DiffFile
changed file = ReviewFixture.diffFile (ReviewFixture.path file) Modified Nothing []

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
