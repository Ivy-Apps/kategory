-- | The set of repositories a bare @start@ opens, and what is left to open.
module Processes.Factory.Logic.Saved (
    Now (..),
    Saved (..),
    afterStart,
    afterStop,
    toOpen,
) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Processes.Factory.Data.Derived.Request (Scope (..))
import Processes.Factory.Data.Derived.Served (
    Repository,
    Served (..),
    repositoriesOf,
 )

data Now = Now
    { homes :: Set Repository
    -- ^ Always wanted, so never saved.
    , running :: Set Served
    -- ^ The folders that have a server.
    , caller :: Set Repository
    }
    deriving stock (Eq, Show)

data Saved = Saved
    { missing :: [Text]
    -- ^ The paths git does not know now: their disk may be away.
    , placed :: [Served]
    }
    deriving stock (Eq, Show)

{- | A named home changes nothing. The other named ones join the set, and each
replaces another folder of its repository unless that very folder runs. From off
they replace the whole set. Off means that no repository runs but the caller's, which
nothing can stop: it stays in the set.
-}
afterStart :: Now -> [Served] -> Saved -> Saved
afterStart now named saved
    | null repositories = saved
    | off =
        Saved {missing = [], placed = join (filter (isIn running) saved.placed)}
    | otherwise = saved {placed = join saved.placed}
  where
    repositories = filter (not . isIn now.homes) named
    running = repositoriesOf now.running
    off = (running `Set.difference` now.homes) `Set.isSubsetOf` now.caller
    join kept = nubOrdOn (.repository) (filter stays kept <> repositories)
    stays served =
        served `Set.member` (now.running <> Set.fromList repositories)
            || not (isIn (repositoriesOf repositories) served)

-- | The caller's own goes on running, so it stays in the set.
afterStop :: Now -> Scope -> Saved -> Saved
afterStop now scope saved = case scope of
    Everything -> saved
    Only named ->
        saved
            { placed = filter (not . isIn (named `Set.difference` now.caller)) saved.placed
            }

toOpen :: Now -> [Served] -> [Served]
toOpen now = filter (not . isIn (repositoriesOf now.running)) . nubOrdOn (.repository)

isIn :: Set Repository -> Served -> Bool
isIn repositories = (`Set.member` repositories) . (.repository)
