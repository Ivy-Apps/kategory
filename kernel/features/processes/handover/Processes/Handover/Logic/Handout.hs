-- | Which page of a handover is due, and to whom, from a run's kept lines, oldest first.
module Processes.Handover.Logic.Handout (
    due,
    taking,
    takeoverOf,
    lastTaker,
    takesOver,
    handsOver,
) where

import Control.Monad ((<=<))
import Data.List (find, genericLength)
import Data.Maybe (isJust)
import Processes.Handover.Data.Derived.Takeover (
    PageDue (..),
    Takeover (..),
    Taking (..),
 )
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

{- | What this session's @state init --resume@ does. It goes on only where its own
@taken_over@ is the newest since the last handover, and no other session bound
the run after it. A caller of no known session may be anyone, so it starts over.
-}
taking :: Maybe SessionId -> [Envelope] -> Taking
taking caller logged
    | isJust caller && lastTaker logged == caller && (newest >>= (.session)) == caller =
        Again (due caller logged)
    | otherwise = Anew
  where
    newest = find (handsOut TakenOver) . takeWhile (not . handsOver) . reverse $ logged

{- | Where the run's takeover stands. A handover ends the pages of the takeover
before it, and a new takeover starts them again.
-}
takeoverOf :: [Envelope] -> Takeover
takeoverOf logged = case break handsOver (reverse logged) of
    (since, _ : _)
        | not (any takesOver since) ->
            NotTaken {leader = lastTaker logged}
    (since, _) -> case break (handsOut TakenOver) since of
        (after, takenOver : _) -> pagesOf takenOver after
        (_, []) -> NothingDue

{- | The session that took the run over last ('takesOver'), whether or not a
handover followed: none when nobody did, or when that line names no session.
-}
lastTaker :: [Envelope] -> Maybe SessionId
lastTaker = (.session) <=< find takesOver . reverse

-- | What this takeover has left to hand out, from the lines after it, newest first.
pagesOf :: Envelope -> [Envelope] -> Takeover
pagesOf takenOver after
    | LastPageOut `elem` own = NothingDue
    | otherwise =
        PagesDue
            { taker = takenOver.session
            , page =
                PageDue
                    { takenAt = takenOver.seq
                    , number = 1 + genericLength (filter (== PageOut) own)
                    , refused = PageRefused `elem` takeWhile (/= PageOut) own
                    }
            }
  where
    own =
        [ handout
        | envelope <- after
        , envelope.session == takenOver.session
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
