-- | The sessions a harness runs right now, as its session program told.
module Processes.Chief.Logic.LiveSessions (
    tellOf,
) where

import Processes.Chief.Data.Derived.LiveSessions (
    LiveSessions (..),
 )
import Shared.Stored.Artifact (AbsPath, isBelow)

{- | Whether these would show a session with this transcript if it ran: not one of
another setup or harness, whose transcript lies elsewhere, or that has none.
-}
tellOf :: LiveSessions -> Maybe AbsPath -> Bool
tellOf live = any (`isBelow` live.root)
