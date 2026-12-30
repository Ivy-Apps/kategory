-- | Which processes are above the relay, and which still run.
module Processes.Relay.Logic.Process (ancestors, alive) where

import Processes.Relay.Data.Derived.Process (
    Facts (..),
    Pid,
    Process (..),
    Standing (..),
 )

{- | The process itself, then each one above it. It ends at the first one whose
facts cannot be read, so it is empty when no facts can be.
-}
ancestors :: (Monad m) => (Pid -> m (Maybe Facts)) -> Pid -> m [Process]
ancestors factsOf pid =
    factsOf pid >>= \case
        Nothing -> pure []
        Just facts ->
            (Process {pid, start = facts.start} :)
                <$> maybe (pure []) (ancestors factsOf) facts.parent

-- | Given what the system says of its id now. A zombie is gone.
alive :: Process -> Maybe Facts -> Bool
alive process = \case
    Nothing -> False
    Just facts -> facts.start == process.start && facts.standing == Living
