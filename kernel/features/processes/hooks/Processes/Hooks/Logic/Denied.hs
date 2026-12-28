-- | Which run logs a blocked call as @tool_denied@, if any: @state-hook denied@'s one decision.
module Processes.Hooks.Logic.Denied (
    Bound (..),
    denialRun,
) where

import Control.Monad (guard)
import Processes.Hooks.Data.Stored.Denial (
    DeniedCall (..),
    Denial (..),
    Denier (..),
    GuardName (..),
 )
import Shared.Stored.Id (RunId)

-- | The run a blocked call belongs to: its caller's own, else the one its session's lead is bound to.
data Bound = OwnRun RunId | SessionRun RunId | Nowhere
    deriving stock (Eq, Show)

{- | The run that logs this denial, by whether its caller leads and the run it
belongs to. None when it belongs to none, or when the kernel's own hook made
the denial and logged it already, as @handback_refused@ or @spawn_refused@.
-}
denialRun :: Bool -> Bound -> Denial -> Maybe RunId
denialRun lead bound denial = case bound of
    OwnRun run -> run <$ guard (not (always || lead && routedSpawn))
    SessionRun run -> run <$ guard (not always)
    Nowhere -> Nothing
  where
    always = loggedByItsHook denial.denier
    routedSpawn = spawnRouted denial.denier denial.denied

-- | The two hooks that log each denial they make, by their names in @kernel/hooks.nix@.
loggedByItsHook :: Denier -> Bool
loggedByItsHook = (`elem` map (Guard . GuardName) ["state-handback", "state-spawn"])

{- | Whether @route@ denied a spawn, for a caller with a run of its own:
there it denies only shell calls and spawns. @spawn@ logs a lead's
as @spawn_refused@, and ignores a worker's.
-}
spawnRouted :: Denier -> DeniedCall -> Bool
spawnRouted denier = \case
    OtherCall _ -> denier == Guard (GuardName "state-route")
    ShellCall _ -> False
