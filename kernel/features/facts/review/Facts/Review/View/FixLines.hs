-- | The commands on shards, causes and concerns as the advice and a fix name them.
module Facts.Review.View.FixLines (
    shardAddUsage,
    shardDropUsage,
    shardDeferUsage,
    shardDeferCommand,
    shardDropCommand,
    causeOwnerCommand,
    causeSettledCommand,
    concernRaiseCommand,
    concernDropFlag,
) where

import Data.Text (Text)
import Shared.FixLine (Slot (..), slot)

-- | @state shard add@ as the advice names it.
shardAddUsage :: Text
shardAddUsage =
    "state shard add <id> --title \"<title>\" --why \"<why>\" --assign <path>... [--context <path>]... [--port <path>]... [--tests]"

shardDropUsage :: Text
shardDropUsage = shardDropCommand "<id>"

shardDeferUsage :: Text
shardDeferUsage = shardDeferCommand "<path>"

-- | @state shard defer@ of a path, already a shell word or a slot, for a reason the agent gives.
shardDeferCommand :: Text -> Text
shardDeferCommand path = "state shard defer " <> path <> " --why " <> slot WhySlot

{- | @state cause@ giving one cause, its id already a shell word or a slot,
a lane's reviewer as its owner.
-}
causeOwnerCommand :: Text -> Text
causeOwnerCommand cid = "state cause " <> cid <> " --owner " <> slot LaneSlot

-- | @state cause@ settling one cause, its id already a shell word or a slot, for a reason the agent gives.
causeSettledCommand :: Text -> Text
causeSettledCommand cid = "state cause " <> cid <> " --settled --why " <> slot WhySlot

-- | @state shard drop@ of one shard, its id already a shell word or a slot.
shardDropCommand :: Text -> Text
shardDropCommand = ("state shard drop " <>)

{- | @state concern raise@ of one concern, its id already a shell word or a
slot: the findings its text holds on stdin, as finding blocks a reviewer
writes under @## Findings@.
-}
concernRaiseCommand :: Text -> Text
concernRaiseCommand cid = "state concern raise " <> cid <> " < " <> slot PathSlot

{- | The @--decide@ flag of @triage.done@ that drops one concern, its id and
reason already shell words or slots: a concern is never kept, only raised.
-}
concernDropFlag :: Text -> Text -> Text
concernDropFlag cid reason = "--decide " <> cid <> "=dropped:" <> reason
