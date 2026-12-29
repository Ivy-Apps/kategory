-- | The run log on a store on disk, in a directory of the test's own.
module App.Testlib.RunStore (atStore, atStoreWith, writeLogs, record) where

import App.Effects.Impl.Log (runLogWith)
import App.Effects.Log (Log, locked)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Effectful (Eff, runEff, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Engine.Store.Effects.Impl.Connection (
    Durability (Full),
    OnStale (Refresh),
 )
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Upcast (Upcasts, shipped)
import Run.Event (Envelope (..))
import Shared.Stored.Id (RunId)
import Shared.Testlib.Doubles.Environment (runEnvironmentGiven)

-- | A program on the run store under this @XDG_STATE_HOME@, which it must open.
atStore :: FilePath -> (forall es. (Log :> es) => Eff es a) -> IO a
atStore = atStoreWith shipped

atStoreWith ::
    Upcasts -> FilePath -> (forall es. (Log :> es) => Eff es a) -> IO a
atStoreWith upcasts dir program =
    runEff
        ( runErrorNoCallStack @OpenRefusal
            . runEnvironmentGiven (Map.fromList [("XDG_STATE_HOME", dir)])
            . runLogWith upcasts Refresh Full
            $ program
        )
        >>= either (fail . show) pure

-- | Appends each run's whole log to the store, under that run's lock.
writeLogs :: (Log :> es) => [NonEmpty Envelope] -> Eff es ()
writeLogs logs =
    for_ logs $ \logged -> record (NonEmpty.head logged).run (toList logged)

-- | Appends these lines to the run's log, whatever it holds.
record :: (Log :> es) => RunId -> [Envelope] -> Eff es ()
record ofRun events = locked ofRun (const (events, ()))
