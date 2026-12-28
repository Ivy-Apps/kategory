-- | The variables this process was started with.
module Shared.Effects.Impl.Environment (
    runEnvironmentIO,
) where

import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Shared.Effects.Environment (Environment (..))
import System.Environment qualified as Environment

runEnvironmentIO :: (IOE :> es) => Eff (Environment : es) a -> Eff es a
runEnvironmentIO = interpret $ \_ -> \case
    LookupEnv name -> liftIO (Environment.lookupEnv name)
