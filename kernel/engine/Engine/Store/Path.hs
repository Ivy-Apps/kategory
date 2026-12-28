-- | Where the run store is.
module Engine.Store.Path (runStore, stateHome) where

import System.FilePath (isAbsolute, (</>))

{- | The kernel's run store, one SQLite database ("Engine.Store.Effects.Impl.Connection"),
in 'stateHome'. @kernel-v2.db@: the store before it, @kernel.db@, is never
opened.
-}
runStore :: Maybe FilePath -> Maybe FilePath -> Maybe FilePath
runStore xdgStateHome home = (</> "kernel-v2.db") <$> stateHome xdgStateHome home

{- | The kernel's directory, @state@, from @XDG_STATE_HOME@ and @HOME@, as the
XDG base directory spec reads them: a relative or empty one is unset. No
root, no store.
-}
stateHome :: Maybe FilePath -> Maybe FilePath -> Maybe FilePath
stateHome xdgStateHome home = (</> "state") <$> base
  where
    base = case (absolute =<< xdgStateHome, absolute =<< home) of
        (Just state, _) -> Just state
        (Nothing, Just h) -> Just (h </> ".local" </> "state")
        (Nothing, Nothing) -> Nothing
    absolute path = if isAbsolute path then Just path else Nothing
