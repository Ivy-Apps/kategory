-- | Which page of a handover is due, and to whom, from a run's kept lines, oldest first.
module Processes.Handover.Logic.Handout (
    due,
    takeoverOf,
    takesOver,
) where

import Data.List (find, genericLength)
import Processes.Handover.Data.Derived.Takeover (PageDue (..), Takeover (..))
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Run.Claim (claims)
import Run.Event (Envelope (..), Event (..))
import Shared.Stored.Id (SessionId)

{- | The page this caller gets next. Only the session that took the run over has
one, and callers with no session are one caller.
-}
due :: Maybe SessionId -> [Envelope] -> Maybe PageDue
due caller logged = case takeoverOf logged of
    NotTaken _ -> Nothing
    PagesDue taker page
        | taker == caller -> Just page
        | otherwise -> Nothing
    NothingDue -> Nothing

{- | Where the run's takeover stands. A handover ends the pages of the takeover
before it, and a new takeover starts them again.
-}
takeoverOf :: [Envelope] -> Takeover
takeoverOf logged = case break handsOver (reverse logged) of
    (since, _ : before)
        | not (any takesOver since) ->
            NotTaken {leader = (.session) =<< find takesOver before}
    (since, _) -> case break (handsOut TakenOver) since of
        (after, taking : _) -> pagesOf taking after
        (_, []) -> NothingDue
  where
    handsOver envelope = not (null [() | HandedOver _ <- [envelope.event]])

-- | What this takeover has left to hand out, from the lines after it, newest first.
pagesOf :: Envelope -> [Envelope] -> Takeover
pagesOf taking after
    | LastPageOut `elem` own = NothingDue
    | otherwise =
        PagesDue
            { taker = taking.session
            , page =
                PageDue
                    { takenAt = taking.seq
                    , number = 1 + genericLength (filter (== PageOut) own)
                    , refused = PageRefused `elem` takeWhile (/= PageOut) own
                    }
            }
  where
    own =
        [ handout
        | envelope <- after
        , envelope.session == taking.session
        , HandedOut handout <- [envelope.event]
        ]

{- | Whether the line takes the run over: a @taken_over@, which needs no hook, or
a bind, as 'claims' reads one.
-}
takesOver :: Envelope -> Bool
takesOver envelope = handsOut TakenOver envelope || not (null (claims [envelope]))

handsOut :: Handout -> Envelope -> Bool
handsOut handout envelope = envelope.event == HandedOut handout
