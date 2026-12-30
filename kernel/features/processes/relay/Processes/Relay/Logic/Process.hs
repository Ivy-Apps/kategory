-- | Which processes are above the relay, and which still run.
module Processes.Relay.Logic.Process (ancestors, oldAgent, alive) where

import Data.Foldable (find)
import Processes.Relay.Data.Derived.Environment (
    Name,
    RawEnvironment,
    filled,
    utf8Text,
 )
import Processes.Relay.Data.Derived.Process (
    Facts (..),
    Pid,
    Process (..),
    Standing (..),
    parsePid,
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

{- | The old agent, from the variable that holds its id. One that is not above
the relay is another session's, and is never signalled.
-}
oldAgent :: Name -> RawEnvironment -> [Process] -> Maybe Process
oldAgent variable environment above = do
    pid <- parsePid =<< utf8Text =<< filled environment variable
    find ((== pid) . (.pid)) above

-- | Given what the system says of its id now. A zombie is gone.
alive :: Process -> Maybe Facts -> Bool
alive process = \case
    Nothing -> False
    Just facts -> facts.start == process.start && facts.standing == Living
