-- | The lines of a run's log a self-resume reads back: its handovers, drains and relays.
module Processes.Handover.Logic.Marks (
    Mark (..),
    marksOf,
    sinceHandover,
    restarts,
    draining,
    sinceOwnClaim,
) where

import Data.List (find)
import Numeric.Natural (Natural)
import Processes.Handover.Data.Stored.SelfResume (RelayRefusal, SelfResume (..))
import Processes.Handover.Logic.Handout (takesOver)
import Run.Event (Envelope (..), Event (HandedOver, SelfResumed))
import Shared.Stored.Id (SessionId)

-- | The run's restarts: its handovers, one successor each.
restarts :: [Event] -> Natural
restarts = fromIntegral . length . filter (== Handed) . marksOf

{- | Whether the run's lead drains: a @drain_started@ with no handover
after it. The successor's own drain starts at its own limit.
-}
draining :: [Event] -> Bool
draining events = find (`elem` [Handed, Drain]) (marksOf events) == Just Drain

-- | A line of the log a relay reads.
data Mark = Handed | Drain | Launched | RefusedRelay RelayRefusal | Ended
    deriving stock (Eq)

-- | The log's marks, newest first.
marksOf :: [Event] -> [Mark]
marksOf = reverse . foldMap marks
  where
    marks event =
        [Handed | HandedOver _ <- [event]]
            <> [mark | SelfResumed step <- [event], Just mark <- [markOf step]]
    markOf = \case
        HardStopCrossed _ -> Nothing
        DrainStarted _ -> Just Drain
        SpawnRefused _ _ -> Nothing
        DrainFinished -> Nothing
        SuccessorLaunched _ -> Just Launched
        RelayRefused why -> Just (RefusedRelay why)
        PredecessorEnded -> Just Ended
        Revived -> Nothing

-- | The marks since the newest handover, newest first.
sinceHandover :: [Mark] -> [Mark]
sinceHandover = takeWhile (/= Handed)

{- | The lines since the session last took the run over itself ('takesOver'), by
a bind or a @taken_over@: an earlier lead of the same session drained and
crossed its limits for itself. All lines with no session, or where it never did.
-}
sinceOwnClaim :: Maybe SessionId -> [Envelope] -> [Envelope]
sinceOwnClaim session logged = case session of
    Nothing -> logged
    Just _ -> reverse . takeWhile (not . own) . reverse $ logged
  where
    own envelope = envelope.session == session && takesOver envelope
