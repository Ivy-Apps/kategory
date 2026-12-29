-- | The limits of a session's context, and which of them it crossed.
module Processes.Handover.Logic.Context (
    Limits (..),
    Crossing (..),
    reached,
    crossings,
    crossedStep,
) where

import Processes.Handover.Data.Stored.SelfResume (SelfResume (..), Tokens (..))
import Processes.Handover.Logic.Marks (sinceOwnClaim)
import Run.Event (Envelope (..), Event (SelfResumed))
import Shared.Stored.Id (SessionId)

-- | A caller's context limits: hand over from the warn limit, a hard stop past it.
data Limits = Limits {warn :: Tokens, stop :: Tokens}
    deriving stock (Eq, Show)

-- | A limit a lead's context crossed: the warn limit, or the hard stop.
data Crossing = WarnCrossed | StopCrossed
    deriving stock (Eq, Show, Enum, Bounded)

{- | The limits a context is at or past, in order: none below the warn
limit. A hook reads no log below it.
-}
reached :: Limits -> Tokens -> [Crossing]
reached limits tokens =
    [WarnCrossed | tokens >= limits.warn] <> [StopCrossed | tokens >= limits.stop]

{- | The limits a session's context is at or past whose crossing it has not
logged yet, from the run's log: each logged once per session and
takeover by it ('sinceOwnClaim'). Level, not edge, triggered: a call the hook read stale or never saw (a failed tool
runs no after-tool hook) leaves the crossing to the next call past it.
A successor logs its own.
-}
crossings :: Limits -> Tokens -> Maybe SessionId -> [Envelope] -> [Crossing]
crossings limits tokens session logged =
    filter (`notElem` loggedBefore) (reached limits tokens)
  where
    loggedBefore =
        [ crossing
        | envelope <- sinceOwnClaim session logged
        , envelope.session == session
        , SelfResumed step <- [envelope.event]
        , Just crossing <- [crossingOf step]
        ]

-- | The crossing a self-resume step logs, if it logs one ('crossedStep').
crossingOf :: SelfResume -> Maybe Crossing
crossingOf = \case
    DrainStarted _ -> Just WarnCrossed
    HardStopCrossed _ -> Just StopCrossed
    SpawnRefused _ _ -> Nothing
    DrainFinished -> Nothing
    SuccessorLaunched _ -> Nothing
    RelayRefused _ -> Nothing
    PredecessorEnded -> Nothing
    Revived -> Nothing

-- | The step a crossing at this size logs: the warn limit starts the drain.
crossedStep :: Tokens -> Crossing -> SelfResume
crossedStep tokens = \case
    WarnCrossed -> DrainStarted tokens
    StopCrossed -> HardStopCrossed tokens
