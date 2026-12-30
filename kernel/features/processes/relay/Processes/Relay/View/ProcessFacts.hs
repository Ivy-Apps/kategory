-- | What Linux and macOS say of one process.
module Processes.Relay.View.ProcessFacts (readProcStat, readPs) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Relay.Data.Derived.Environment (utf8Text)
import Processes.Relay.Data.Derived.Process (
    Facts (..),
    Observed (..),
    Standing (..),
    StartTime (..),
    parsePid,
 )

{- | Linux's @/proc/<pid>/stat@ (proc_pid_stat(5)): the state, the parent and the
start time are fields 3, 4 and 22. Field 2 is the program's name in brackets. It
may hold brackets, blanks and any bytes, so the fields are counted from the last
bracket.
-}
readProcStat :: ByteString -> Observed
readProcStat raw = maybe Unreadable Observed $ case Char8.breakEnd (== ')') raw of
    ("", _) -> Nothing
    (_, afterName) ->
        case Text.words <$> utf8Text afterName of
            Just (state : parent : rest) | start : _ <- drop 17 rest -> factsOf state parent start
            _ -> Nothing

{- | macOS's @ps -o ppid= -o stat= -o lstart= -p <pid>@ under @LC_ALL=C TZ=UTC@,
so that two reads spell one start alike. A start is five words, such as
@Wed Dec 30 12:00:00 2026@.

Given its exit code, its output and its errors. It exits 1 without a word when no
process has the id, and says why when it failed itself.
-}
readPs :: Int -> ByteString -> ByteString -> Observed
readPs code output errors = case (code, Text.words <$> utf8Text output) of
    (0, Just (parent : state : start))
        | length start == 5 ->
            maybe Unreadable Observed (factsOf state parent (Text.unwords start))
    (1, Just []) | errors == "" -> NoProcess
    _ -> Unreadable

factsOf :: Text -> Text -> Text -> Maybe Facts
factsOf state parent start = do
    above <- if parent == "0" then Just Nothing else Just <$> parsePid parent
    pure Facts {parent = above, start = StartTime start, standing}
  where
    standing
        | "Z" `Text.isPrefixOf` state = Zombie
        | otherwise = Living
