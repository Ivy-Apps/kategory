{- | Why a session started on a run: the harness started it, or the
session's own @state init@ bound it to the run, taking the run over. A
session start stores it under its payload's @source@.
-}
module Shared.Stored.Trigger (
    Trigger (..),
    triggerText,
    parseTrigger,
    StartSource (..),
    startSourceName,
) where

import Data.Text (Text)
import Shared.Stored.Id (AgentId)

{- | A bind by @state init@ names the subagent that ran it: a child run's
lead, so its token rows count to this run. None for a root session's bind,
or a log written before the key existed.
-}
data Trigger = ByHarness StartSource | ByInit (Maybe AgentId)
    deriving stock (Eq, Show)

-- | Why the harness started a session: @vocabulary.json@'s sources, in its order.
data StartSource = Startup | Resumed | Compact | Clear
    deriving stock (Eq, Show, Enum, Bounded)

-- | A trigger's word as stored: the hook's own word, and @init@ for a bind.
triggerText :: Trigger -> Text
triggerText = \case
    ByHarness source -> startSourceName source
    ByInit _ -> "init"

{- | A trigger from its stored word and the agent stored beside it. A
harness start naming an agent is none: only a bind has one.
-}
parseTrigger :: Maybe AgentId -> Text -> Maybe Trigger
parseTrigger agent raw = case (lookup raw harnessWords, agent) of
    (Just source, Nothing) -> Just (ByHarness source)
    (Just _, Just _) -> Nothing
    (Nothing, _)
        | raw == triggerText (ByInit agent) -> Just (ByInit agent)
        | otherwise -> Nothing
  where
    harnessWords = [(startSourceName source, source) | source <- [minBound .. maxBound]]

startSourceName :: StartSource -> Text
startSourceName = \case
    Startup -> "startup"
    Resumed -> "resume"
    Compact -> "compact"
    Clear -> "clear"
