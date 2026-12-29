-- | Which page of a handover is due, and to whom, from a run's kept lines, oldest first.
module Processes.Handover.Logic.Handout (
    due,
    takeoverOf,
    leaderOf,
    takesOver,
    handsOver,
) where

import Control.Monad ((<=<))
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
            NotTaken {leader = newestTaker before}
    (since, _) -> case break (handsOut TakenOver) since of
        (after, taking : _) -> pagesOf taking after
        (_, []) -> NothingDue

{- | The session that took the run over last ('takesOver'), whether or not a
handover followed: none when nobody did, or when that line names no session.
-}
leaderOf :: [Envelope] -> Maybe SessionId
leaderOf = newestTaker . reverse

-- | 'leaderOf', from lines newest first.
newestTaker :: [Envelope] -> Maybe SessionId
newestTaker = (.session) <=< find takesOver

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

-- | Whether the line hands the run over.
handsOver :: Envelope -> Bool
handsOver envelope = not (null [() | HandedOver _ <- [envelope.event]])

handsOut :: Handout -> Envelope -> Bool
handsOut handout envelope = envelope.event == HandedOut handout
