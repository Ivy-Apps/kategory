-- | The process environment: the variables the installed wrapper and the session set.
module Shared.Effects.Environment (
    Environment (..),
    lookupEnv,
) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)

data Environment :: Effect where
    LookupEnv :: String -> Environment m (Maybe String)

type instance DispatchOf Environment = Dynamic

lookupEnv :: (Environment :> es) => String -> Eff es (Maybe String)
lookupEnv = send . LookupEnv
