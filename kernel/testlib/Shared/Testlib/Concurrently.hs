-- | Running test actions at once, for the specs that race writers.
module Shared.Testlib.Concurrently (bothAtOnce, allAtOnce) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (void, (>=>))

-- | Both on threads of their own (the suite runs threaded), a failure of either thrown.
bothAtOnce :: IO () -> IO () -> IO ()
bothAtOnce first second = void (allAtOnce [first, second])

-- | Each on a thread of its own, their results in order once all are done, the first failure thrown.
allAtOnce :: [IO a] -> IO [a]
allAtOnce actions = do
    dones <- traverse started actions
    traverse (takeMVar >=> either throwIO pure) dones
  where
    started action = do
        done <- newEmptyMVar
        _ <- forkIO (try @SomeException action >>= putMVar done)
        pure done
