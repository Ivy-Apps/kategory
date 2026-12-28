-- | Which page of a handover is due, and to whom, from a run's kept lines, oldest first.
module Processes.Handover.Logic.Handout (
    due,
    takeoverOf,
    takesOver,
) where

import Data.List (find)
import Processes.Handover.Data.Derived.Takeover (PageDue (..), Takeover (..))
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Run.Event (Envelope (..), Event (..))
import Shared.Stored.Id (SessionId)

due :: Maybe SessionId -> [Envelope] -> Maybe PageDue
due caller logged = case takeoverOf logged of
    NotTaken _ -> Nothing
    PagesDue _ page -> Just page
    NothingDue -> Nothing

-- Stub, to see the specs red.
takeoverOf :: [Envelope] -> Takeover
takeoverOf logged = case find takesOver logged of
    Nothing -> NothingDue
    Just taking ->
        PagesDue
            taking.session
            (PageDue taking.seq (1 + fromIntegral (length [() | HandedOut PageOut <- map (.event) logged])) False)

takesOver :: Envelope -> Bool
takesOver envelope = envelope.event == HandedOut TakenOver
