-- | What Linux and macOS say of one process.
module Processes.Relay.View.ProcessFacts (readProcStat, readPs) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Relay.Data.Derived.Environment (utf8Text)
import Processes.Relay.Data.Derived.Process (
    Facts (..),
    Standing (..),
    StartTime (..),
    parsePid,
 )

{- | Linux's @/proc/<pid>/stat@ (proc_pid_stat(5)): the state, the parent and the
start time are fields 3, 4 and 22. Field 2 is the program's name in brackets. It
may hold brackets, blanks and any bytes, so the fields are counted from the last
bracket.
-}
readProcStat :: ByteString -> Maybe Facts
readProcStat raw = case Char8.breakEnd (== ')') raw of
    ("", _) -> Nothing
    (_, afterName) ->
        case Text.words <$> utf8Text afterName of
            Just (state : parent : rest) | start : _ <- drop 17 rest -> factsOf state parent start
            _ -> Nothing

{- | macOS's @ps -o ppid= -o stat= -o lstart= -p <pid>@ under @LC_ALL=C TZ=UTC@,
so that two reads spell one start alike. A start is five words, such as
@Wed Dec 30 12:00:00 2026@.
-}
readPs :: ByteString -> Maybe Facts
readPs raw =
    case Text.words <$> utf8Text raw of
        Just (parent : state : start) | length start == 5 -> factsOf state parent (Text.unwords start)
        _ -> Nothing

factsOf :: Text -> Text -> Text -> Maybe Facts
factsOf state parent start = do
    above <- if parent == "0" then Just Nothing else Just <$> parsePid parent
    pure Facts {parent = above, start = StartTime start, standing}
  where
    standing
        | "Z" `Text.isPrefixOf` state = Zombie
        | otherwise = Living
