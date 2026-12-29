-- | The context limits as @hooks/context.json@ writes them, and a context as a reader sees it.
module Processes.Handover.View.Context (
    ContextLimits (..),
    limitsFor,
    flowLimits,
    contextLine,
    tokensText,
) where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Numeric.Natural (Natural, minusNaturalMaybe)
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Handover.Logic.Context (Crossing (..), Limits (..), reached)
import Shared.Stored.FlowName (FlowName, flowText)
import Shared.Stored.Words (tshow)

{- | @hooks/context.json@: the main session's limits, a role's own, those of a
flow's top-level session, and any other role's. A table need name no flow. The
context guard reads the same file but not its flows: it sees no run.
-}
data ContextLimits = ContextLimits
    { main :: Limits
    , roles :: Map Text Limits
    , flows :: Map Text Limits
    , other :: Limits
    }
    deriving stock (Eq, Show)

instance FromJSON ContextLimits where
    parseJSON = withObject "context limits" $ \o ->
        ContextLimits
            <$> (o .: "main" >>= limitsOf)
            <*> (o .: "roles" >>= traverse limitsOf)
            <*> (o .:? "flows" .!= mempty >>= traverse limitsOf)
            <*> (o .: "other" >>= limitsOf)
      where
        limitsOf = withObject "limits" $ \l -> Limits <$> tokensAt l "warn" <*> tokensAt l "stop"
        tokensAt l key = Tokens <$> (l .: key :: Parser Natural)

-- | The limits of a caller by its role alone: main for none, else its role's, else other.
limitsFor :: ContextLimits -> Maybe AgentRole -> Limits
limitsFor limits = \case
    Nothing -> limits.main
    Just (AgentRole role) -> fromMaybe limits.other (Map.lookup role limits.roles)

-- | The limits of a top-level session: its run's flow's own, else main.
flowLimits :: ContextLimits -> FlowName -> Limits
flowLimits limits flow = fromMaybe limits.main (Map.lookup (flowText flow) limits.flows)

{- | A lead's context against its limits, as it sees it under a @state@ call.
Below the handover (warn) limit, the room left to it:
@context 77k · handover 300k · room 223k@. From the limit on, where 'reached'
starts the drain, the drain and the hard stop instead:
@context 312k · draining · hard stop 600k@.

Each in whole k (1000 tokens), floored as the context guard shows it, so
context and room add up to the handover. The limits are whole k, as
@hooks/context.json@ sets them, so room below the limit is at least 1k.
-}
contextLine :: Limits -> Tokens -> Text
contextLine limits context
    | WarnCrossed `notElem` reached limits context
    , -- Below the limit the context's k is at most the limit's: always Just.
      Just room <- kilo limits.warn `minusNaturalMaybe` kilo context =
        "context "
            <> k context
            <> " · handover "
            <> k limits.warn
            <> " · room "
            <> tshow room
            <> "k\n"
    | otherwise =
        "context " <> k context <> " · draining · hard stop " <> k limits.stop <> "\n"
  where
    k tokens = tshow (kilo tokens) <> "k"
    kilo (Tokens count) = count `div` 1000

-- | Tokens as the packet prints them: @~850@, @~1.4k@ below 10k, @~18k@ from it, rounded down.
tokensText :: Tokens -> Text
tokensText (Tokens n)
    | n < 1000 = "~" <> tshow n
    | n < 10000 =
        "~" <> tshow (n `div` 1000) <> "." <> tshow ((n `div` 100) `mod` 10) <> "k"
    | otherwise = "~" <> tshow (n `div` 1000) <> "k"
