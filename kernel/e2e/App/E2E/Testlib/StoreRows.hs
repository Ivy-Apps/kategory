-- | The events in a run store's file, read and written by hand, past the kernel.
module App.E2E.Testlib.StoreRows (
    appendByHand,
    replaceByHand,
    storedRows,
    OlderEvent (..),
    olderOf,
    olderEvent,
) where

import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple qualified as SQLite
import Shared.Show (jsonText)

-- | An event row written by hand, at this seq, as another kernel would write it.
appendByHand :: FilePath -> Text -> Int -> OlderEvent -> IO ()
appendByHand store run n (OlderEvent version kind payload) = SQLite.withConnection store $ \c ->
    SQLite.execute
        c
        "INSERT INTO events (run_id, seq, schema_version, type, time, data) VALUES (?, ?, ?, ?, ?, ?)"
        (run, n, version, kind, "2025-11-21T00:00:00.000Z" :: Text, payload)

{- | An event row's payload version rewritten by hand, at this seq, as
another kernel's store would hold it: its append-only trigger dropped first.
-}
replaceByHand :: FilePath -> Text -> Int -> Int -> IO ()
replaceByHand store run n version = SQLite.withConnection store $ \c -> do
    SQLite.execute_ c "DROP TRIGGER events_no_update"
    SQLite.execute
        c
        "UPDATE events SET schema_version = ? WHERE run_id = ? AND seq = ?"
        (version, run, n)

-- | The run's rows as stored, every column but SQLite's position.
storedRows ::
    FilePath ->
    Text ->
    IO [(Int, Int, Text, Text, Maybe Text, Maybe Text, Maybe Text, Text)]
storedRows store run = SQLite.withConnection store $ \c ->
    SQLite.query
        c
        "SELECT seq, schema_version, type, time, session_id, head_sha, hook_digest, data FROM events WHERE run_id = ? ORDER BY seq"
        (SQLite.Only run)

-- | An event row's payload version, type and data.
data OlderEvent = OlderEvent Int Text Text

-- | The version, type and data of a @state dump@ line.
olderOf :: Text -> OlderEvent
olderOf line = case Aeson.decodeStrictText line of
    Just (Object row)
        | Just (Number version) <- KeyMap.lookup "schema_version" row
        , Just (String kind) <- KeyMap.lookup "type" row
        , Just payload <- KeyMap.lookup "data" row ->
            OlderEvent (round version) kind (jsonText payload)
    _ -> error ("not a dump line: " <> Text.unpack line)

-- | An event of payload version 2, which this kernel does not read.
olderEvent :: OlderEvent
olderEvent = OlderEvent 2 "fuel" "{}"
