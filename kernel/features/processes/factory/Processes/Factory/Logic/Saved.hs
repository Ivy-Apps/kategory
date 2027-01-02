-- | The set of repositories a bare @start@ opens, and what is left to open.
module Processes.Factory.Logic.Saved (Now (..), afterStart, afterStop, toOpen) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.Set (Set)
import Data.Set qualified as Set
import Processes.Factory.Data.Derived.Request (Scope (..))
import Processes.Factory.Data.Derived.Served (Repository, Served (..))

data Now = Now
    { homes :: Set Repository
    -- ^ Always wanted, so never saved.
    , running :: Set Repository
    , caller :: Set Repository
    }
    deriving stock (Eq, Show)

{- | The named ones join the set. From off they replace it. Off means that no
repository runs but the caller's, which nothing can stop: it stays in the set.
-}
afterStart :: Now -> [Served] -> [Served] -> [Served]
afterStart now named saved
    | null named = saved
    | otherwise =
        nubOrdOn (.repository) (kept <> filter (not . isIn now.homes) named)
  where
    off = (now.running `Set.difference` now.homes) `Set.isSubsetOf` now.caller
    kept
        | off = filter (isIn now.running) saved
        | otherwise = saved

-- | The caller's own goes on running, so it stays in the set.
afterStop :: Now -> Scope -> [Served] -> [Served]
afterStop now = \case
    Everything -> id
    Only named -> filter (not . isIn (named `Set.difference` now.caller))

toOpen :: Now -> [Served] -> [Served]
toOpen now = filter (not . isIn now.running) . nubOrdOn (.repository)

isIn :: Set Repository -> Served -> Bool
isIn repositories = (`Set.member` repositories) . (.repository)
