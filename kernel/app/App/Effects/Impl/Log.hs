-- | The run logs in the run store on disk: each operation of "App.Effects.Log" over its rows.
module App.Effects.Impl.Log (runLogIO, runLogWith, appendedIO) where

import App.Effects.Log (Log, appendUsage, overRows, projected)
import Data.List.NonEmpty (NonEmpty)
import Effectful (Eff, IOE, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Error.Static (Error, runErrorNoCallStack)
import Effectful.Exception (throwIO)
import Engine.Store.Effects.Impl.Connection (Durability, OnStale (LeaveStale))
import Engine.Store.Effects.Impl.Log qualified as Store
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Path (runStore)
import Engine.Store.Upcast (Upcasts, shipped)
import Facts.Usage.Api (UsageRow)
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.Impl.Environment (runEnvironmentIO)

{- | The log in the run store the environment names ('runStore'), opened for
each operation at this durability, its stale projections handled as 'OnStale'
says, its rows read through the upcasts this kernel ships. A
file that is not this kernel's store is an 'OpenRefusal'. A busy store is
retried for up to 'patience'. A store error, such as a lock still held past
that, or no store at all, throws an 'IOException': an outage the shell tells.
-}
runLogIO ::
    (Environment :> es, Error OpenRefusal :> es, IOE :> es) =>
    OnStale -> Durability -> Eff (Log : es) a -> Eff es a
runLogIO = runLogWith shipped

{- | 'runLogIO' through these upcasts. The path is read at each operation, never
at the start: a command that never opens the store runs with no @HOME@.
-}
runLogWith ::
    (Environment :> es, Error OpenRefusal :> es, IOE :> es) =>
    Upcasts -> OnStale -> Durability -> Eff (Log : es) a -> Eff es a
runLogWith upcasts onStale durability = interpret $ \_ op -> do
    db <- storePath
    Store.runLogIO db (projected upcasts) onStale durability (overRows upcasts op)

-- | The run store's file, from the environment as it is now.
storePath :: (Environment :> es) => Eff es FilePath
storePath =
    maybe (throwIO noStore) pure
        =<< (runStore <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME")
  where
    noStore = userError "no run store: neither XDG_STATE_HOME nor HOME is an absolute path"

{- | The listener's append. It writes no projection, so it leaves another
kernel's alone. A newer kernel's schema refuses it.
-}
appendedIO :: Durability -> NonEmpty UsageRow -> IO (Either OpenRefusal ())
appendedIO durability =
    runEff
        . runEnvironmentIO
        . runErrorNoCallStack
        . runLogIO LeaveStale durability
        . appendUsage
