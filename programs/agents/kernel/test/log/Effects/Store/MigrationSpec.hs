{- | The store's schema as SQLite holds it: each named CHECK refusing its
bad row, each append-only trigger aborting every way to change a row, and
an open that refuses a file not this kernel's. The schema's text is the
@schema-open.sql@ golden of "Effects.Store.ProjectionSpec".
-}
module Effects.Store.MigrationSpec (spec) where

import Control.Exception (try)
import Data.ByteString qualified as BS
import Data.Foldable (for_, traverse_)
import Data.Maybe (fromMaybe)
import Data.Payload.Upcast (shipped)
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple (
    Connection,
    Only (..),
    SQLError (..),
    execute_,
    query_,
    withConnection,
 )
import Database.SQLite.Simple qualified as SQLite
import Effects.Log (projected)
import Effects.Store.Connection (
    Durability (Unsynced),
    Foreign (..),
    OnStale (..),
    OpenRefusal (..),
    Store (..),
    patience,
    withStore,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "Effects.Store.Migration" $ do
    it "marks a new store with the application id and the schema version" $
        withSystemTempDirectory "state-store" $ \dir ->
            onStore
                dir
                (\conn -> (,) <$> pragma conn "application_id" <*> pragma conn "user_version")
                `shouldReturn` (1263685196, 2)

    it "upgrades a version 1 store to version 2, keeping every row" $
        withSystemTempDirectory "state-store" $ \dir -> do
            let counts conn =
                    traverse
                        (\table -> scalar conn ("SELECT count(*) FROM " <> table))
                        ["runs", "events", "blobs"]
            -- Version 1 is version 2 without usage: its index and triggers drop with it.
            before <- onStore dir $ \conn -> do
                seeded conn
                execute_ conn "DROP TABLE usage"
                execute_ conn "PRAGMA user_version = 1"
                counts conn

            onStore
                dir
                ( \conn ->
                    (,,)
                        <$> pragma conn "user_version"
                        <*> counts conn
                        <*> scalar conn "SELECT count(*) FROM usage"
                )
                `shouldReturn` (2, before, 0)
            before `shouldBe` [1, 1, 1]

    it "upgrades a version 1 store at an open that refuses stale projections" $
        withSystemTempDirectory "state-store" $ \dir -> do
            let path = dir </> "kernel-v2.db"
            onStore dir $ \conn -> do
                execute_ conn "DROP TABLE usage"
                execute_ conn "PRAGMA user_version = 1"
            withStore
                patience
                RefuseStale
                Unsynced
                path
                (projected shipped)
                (\store -> pragma store.connection "user_version")
                `shouldReturn` Right 2

    describe "refuses each bad row by its CHECK's name" $
        for_ badRows $ \(name, statement) ->
            it name $ withSystemTempDirectory "state-store" $ \dir -> do
                refused <- onStore dir (\conn -> seeded conn >> try (execute_ conn statement))
                refused
                    `shouldSatisfy` refusedWith ("CHECK constraint failed: " <> Text.pack name)

    describe "aborts every change to a row with its table's trigger" $
        for_ changes $ \(table, how, statement, message) ->
            it (Text.unpack table <> ": " <> how) $ withSystemTempDirectory "state-store" $ \dir -> do
                refused <- onStore dir (\conn -> seeded conn >> try (execute_ conn statement))
                refused `shouldSatisfy` refusedWith message

    describe
        "refuses to open a file that is not this kernel's store, writing nothing to it"
        $ do
            it "another application's database" $
                withSystemTempDirectory "state-store" $ \dir -> do
                    let path = dir </> "other.db"
                    withConnection path (`execute_` "PRAGMA application_id = 42")
                    untouched
                        path
                        (withStore patience Refresh Unsynced path (projected shipped) (const (pure ())))
                        `shouldReturn` Left (NotAStateStore path (ApplicationId 42))

            describe "a newer kernel's store" $
                for_ [Refresh, RefuseStale] $ \onStale ->
                    it (show onStale) $ withSystemTempDirectory "state-store" $ \dir -> do
                        let path = dir </> "newer.db"
                        withConnection path $ \conn ->
                            traverse_
                                (execute_ conn)
                                ["PRAGMA application_id = 1263685196", "PRAGMA user_version = 3"]
                        untouched
                            path
                            (withStore patience onStale Unsynced path (projected shipped) (const (pure ())))
                            `shouldReturn` Left (NewerSchema path 3 2)

            it "a file that is no SQLite database" $
                withSystemTempDirectory "state-store" $ \dir -> do
                    let path = dir </> "notes.txt"
                    BS.writeFile path (BS.replicate 4096 0x61)
                    untouched
                        path
                        (withStore patience Refresh Unsynced path (projected shipped) (const (pure ())))
                        `shouldReturn` Left (NotAStateStore path NotSQLite)

-- | The action's result, failing the example when it changed the file's bytes.
untouched :: FilePath -> IO a -> IO a
untouched path act = do
    before <- BS.readFile path
    result <- act
    after <- BS.readFile path
    if after == before
        then pure result
        else result <$ expectationFailure "the file changed"

-- | An action on a new store's connection, its pragmas set as every open sets them.
onStore :: FilePath -> (Connection -> IO a) -> IO a
onStore dir act =
    withStore
        patience
        Refresh
        Unsynced
        (dir </> "kernel-v2.db")
        (projected shipped)
        (act . (.connection))
        >>= either (fail . show) pure

pragma :: Connection -> Text -> IO Int
pragma conn name = scalar conn ("PRAGMA " <> name)

-- | The one integer this query reads.
scalar :: Connection -> Text -> IO Int
scalar conn q =
    query_ conn (SQLite.Query q) >>= \case
        [Only v] -> pure v
        _ -> fail "no single row"

refusedWith :: Text -> Either SQLError () -> Bool
refusedWith message = \case
    Left e -> message `Text.isInfixOf` e.sqlErrorDetails
    Right () -> False

-- | One good row in each table, for the changes to touch.
seeded :: Connection -> IO ()
seeded conn =
    traverse_
        (execute_ conn)
        [ "INSERT INTO runs (id, flow, notes_dir, created_at) VALUES ('r1', 'engineer', '/n', '2026-11-13T00:00:00.000Z')"
        , "INSERT INTO events (run_id, seq, schema_version, type, time, data) VALUES ('r1', 1, 1, 'started', '2026-11-13T00:00:00.000Z', '{}')"
        , SQLite.Query
            ( "INSERT INTO blobs (sha256, size_bytes, content) VALUES ('"
                <> sha64
                <> "', 1, x'61')"
            )
        , usage [("request_id", "'req1'")]
        ]

{- | A good @usage@ row, these columns' SQL values put in: a hook's request
of 10 input tokens, 2 read from the cache and 3 written, and 5 output.
-}
usage :: [(Text, Text)] -> SQLite.Query
usage overrides =
    SQLite.Query
        ( "INSERT INTO usage ("
            <> Text.intercalate ", " (map fst row)
            <> ") VALUES ("
            <> Text.intercalate ", " (map snd row)
            <> ")"
        )
  where
    row =
        [(column, fromMaybe value (lookup column overrides)) | (column, value) <- good]
    good =
        [ ("source", "'hook'")
        , ("request_id", "'req2'")
        , ("session_id", "'s1'")
        , ("agent_id", "NULL")
        , ("parent_agent_id", "NULL")
        , ("time", "'2026-11-13T00:00:00.000Z'")
        , ("model", "'m'")
        , ("effort", "NULL")
        , ("input_tokens", "10")
        , ("cache_read_input_tokens", "2")
        , ("cache_write_input_tokens", "3")
        , ("cache_write_5m_input_tokens", "NULL")
        , ("cache_write_1h_input_tokens", "NULL")
        , ("output_tokens", "5")
        , ("reasoning_output_tokens", "NULL")
        ]

-- | Each named CHECK of Appendix A's probe and a row it refuses.
badRows :: [(String, SQLite.Query)]
badRows =
    [ ("runs_id_format", run "'r:2'" "NULL" "'2026-11-13T00:00:00.000Z'")
    , ("runs_parent_run_id_not_self", run "'r2'" "'r2'" "'2026-11-13T00:00:00.000Z'")
    , ("runs_created_at_format", run "'r2'" "NULL" "'2026-11-13T00:00:00Z'")
    ,
        ( "events_seq_positive"
        , event "0" "1" "'t'" "'2026-11-13T00:00:00.000Z'" "NULL" "NULL" "NULL" "'{}'"
        )
    ,
        ( "events_schema_version_positive"
        , event "2" "0" "'t'" "'2026-11-13T00:00:00.000Z'" "NULL" "NULL" "NULL" "'{}'"
        )
    ,
        ( "events_type_not_empty"
        , event "2" "1" "''" "'2026-11-13T00:00:00.000Z'" "NULL" "NULL" "NULL" "'{}'"
        )
    ,
        ( "events_time_format"
        , event "2" "1" "'t'" "'2026-11-13T23:59:60.000Z'" "NULL" "NULL" "NULL" "'{}'"
        )
    ,
        ( "events_session_id_not_empty"
        , event "2" "1" "'t'" "'2026-11-13T00:00:00.000Z'" "''" "NULL" "NULL" "'{}'"
        )
    ,
        ( "events_head_sha_format"
        , event "2" "1" "'t'" "'2026-11-13T00:00:00.000Z'" "NULL" "'abc123'" "NULL" "'{}'"
        )
    ,
        ( "events_hook_digest_format"
        , event
            "2"
            "1"
            "'t'"
            "'2026-11-13T00:00:00.000Z'"
            "NULL"
            "NULL"
            "'af63dc4c8601ec8'"
            "'{}'"
        )
    ,
        ( "events_data_json_object"
        , event "2" "1" "'t'" "'2026-11-13T00:00:00.000Z'" "NULL" "NULL" "NULL" "'[1]'"
        )
    ,
        ( "blobs_sha256_format"
        , "INSERT INTO blobs (sha256, size_bytes, content) VALUES ('ABC', 1, x'61')"
        )
    ,
        ( "blobs_size_bytes_matches_content"
        , SQLite.Query
            ( "INSERT INTO blobs (sha256, size_bytes, content) VALUES ('"
                <> sha64
                <> "', 2, x'61')"
            )
        )
    , ("usage_source_known", usage [("source", "'cli'")])
    , ("usage_request_id_not_empty", usage [("request_id", "''")])
    , ("usage_session_id_not_empty", usage [("session_id", "''")])
    , ("usage_agent_id_not_empty", usage [("agent_id", "''")])
    ,
        ( "usage_parent_agent_id_not_empty"
        , usage [("agent_id", "'a1'"), ("parent_agent_id", "''")]
        )
    , ("usage_lead_has_no_parent", usage [("parent_agent_id", "'a1'")])
    ,
        ( "usage_parent_not_self"
        , usage [("agent_id", "'a1'"), ("parent_agent_id", "'a1'")]
        )
    , ("usage_time_format", usage [("time", "'2026-11-13T00:00:00Z'")])
    , ("usage_model_not_empty", usage [("model", "''")])
    , ("usage_effort_not_empty", usage [("effort", "''")])
    ,
        ( "usage_effort_not_plugin"
        , usage [("source", "'plugin'"), ("effort", "'high'")]
        )
    ,
        ( "usage_input_tokens_not_negative"
        , usage
            [ ("input_tokens", "-1")
            , ("cache_read_input_tokens", "0")
            , ("cache_write_input_tokens", "0")
            ]
        )
    ,
        ( "usage_cache_read_input_tokens_not_negative"
        , usage [("cache_read_input_tokens", "-1")]
        )
    ,
        ( "usage_cache_write_input_tokens_not_negative"
        , usage [("cache_write_input_tokens", "-1")]
        )
    ,
        ( "usage_cache_write_5m_input_tokens_not_negative"
        , usage
            [("cache_write_5m_input_tokens", "-1"), ("cache_write_1h_input_tokens", "4")]
        )
    ,
        ( "usage_cache_write_1h_input_tokens_not_negative"
        , usage
            [("cache_write_5m_input_tokens", "4"), ("cache_write_1h_input_tokens", "-1")]
        )
    , ("usage_output_tokens_not_negative", usage [("output_tokens", "-1")])
    ,
        ( "usage_reasoning_output_tokens_not_negative"
        , usage [("reasoning_output_tokens", "-1")]
        )
    ,
        ( "usage_reasoning_not_otel"
        , usage [("source", "'otel'"), ("reasoning_output_tokens", "1")]
        )
    , ("usage_cache_within_input", usage [("input_tokens", "4")])
    ,
        ( "usage_cache_write_split_sums"
        , usage
            [("cache_write_5m_input_tokens", "1"), ("cache_write_1h_input_tokens", "1")]
        )
    , -- A NULL part makes the sum NULL, which passes the sum's CHECK.

        ( "usage_cache_write_split_whole"
        , usage [("cache_write_5m_input_tokens", "3")]
        )
    ,
        ( "usage_cache_write_split_whole"
        , usage [("cache_write_1h_input_tokens", "3")]
        )
    , ("usage_reasoning_within_output", usage [("reasoning_output_tokens", "6")])
    ]
  where
    run i parent at =
        "INSERT INTO runs (id, parent_run_id, flow, notes_dir, created_at) VALUES ("
            <> i
            <> ", "
            <> parent
            <> ", 'engineer', '/n', "
            <> at
            <> ")"
    event n version kind at session sha digest payload =
        "INSERT INTO events (run_id, seq, schema_version, type, time, session_id, head_sha, hook_digest, data) VALUES ('r1', "
            <> SQLite.Query
                (Text.intercalate ", " [n, version, kind, at, session, sha, digest, payload])
            <> ")"

-- | Every way to change a stored row, on each table, and its trigger's message.
changes :: [(Text, String, SQLite.Query, Text)]
changes =
    concat
        [ table
            "runs"
            "id = 'r1'"
            "flow = 'x'"
            "('r1', NULL, 'engineer', '/n', '2026-11-13T00:00:00.000Z')"
            "(id, parent_run_id, flow, notes_dir, created_at)"
            "(id)"
            ("a run never changes", "a run is never deleted")
        , table
            "events"
            "seq = 1"
            "type = 'x'"
            "(1, 'r1', 1, 1, 'started', '2026-11-13T00:00:00.000Z', NULL, NULL, NULL, '{}')"
            "(position, run_id, seq, schema_version, type, time, session_id, head_sha, hook_digest, data)"
            "(position)"
            ("log a new event", "void a line with state void")
        , table
            "blobs"
            "1"
            "size_bytes = 1"
            ("('" <> sha64 <> "', 1, x'61')")
            "(sha256, size_bytes, content)"
            "(sha256)"
            ("new content is a new row", "content is never deleted")
        , table
            "usage"
            "1"
            "output_tokens = 6"
            "('hook', 'req1', 's1', '2026-11-13T00:00:00.000Z', 'm', 10, 2, 3, 5)"
            "(source, request_id, session_id, time, model, input_tokens, cache_read_input_tokens, cache_write_input_tokens, output_tokens)"
            "(request_id, source)"
            ( "the counts of a request never change"
            , "the counts of a request are never deleted"
            )
        ]
  where
    table name at set row columns key (updated, deleted) =
        let q = SQLite.Query
         in [
                ( name
                , "UPDATE"
                , q ("UPDATE " <> name <> " SET " <> set <> " WHERE " <> at)
                , updated
                )
            , (name, "DELETE", q ("DELETE FROM " <> name), deleted)
            ,
                ( name
                , "INSERT OR REPLACE"
                , q ("INSERT OR REPLACE INTO " <> name <> " " <> columns <> " VALUES " <> row)
                , deleted
                )
            ,
                ( name
                , "an upsert"
                , q
                    ( "INSERT INTO "
                        <> name
                        <> " "
                        <> columns
                        <> " VALUES "
                        <> row
                        <> " ON CONFLICT "
                        <> key
                        <> " DO UPDATE SET "
                        <> set
                    )
                , updated
                )
            ]

sha64 :: Text
sha64 = Text.replicate 64 "a"
