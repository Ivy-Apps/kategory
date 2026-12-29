{- | The run stores a comparison works on: the private copy, the cuts of it and
the rows a command left. An error thrown here can quote a row: never print it.
-}
module SameKernel.Store (
    -- * The copy
    copyStore,
    refoldCase,
    keepStore,

    -- * What the log holds
    loggedEvents,
    foldedRuns,
    storedData,

    -- * A moment
    Cut (..),
    OpenSpan (..),
    NoCut (..),
    startAt,
    cut,

    -- * What a command left
    tableStreams,
    shapeStreams,
) where

import Control.Exception (throwIO)
import Control.Monad (when, (>=>))
import Data.Aeson (Object, eitherDecodeStrictText, fromEncoding, toEncoding)
import Data.ByteString (ByteString)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_)
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Database.SQLite.Simple (
    Connection,
    Only (..),
    Query (..),
    SQLData (..),
    execute,
    execute_,
    query,
    query_,
    withConnection,
    withTransaction,
 )
import SameKernel.Hook (workerId)
import SameKernel.Moment (
    Event (..),
    Moment,
    Position (..),
    RunId (..),
    SessionId (..),
    lastPosition,
    momentEvent,
    momentName,
 )
import SameKernel.Sandbox (
    Case (..),
    NoAnswer,
    Ran (..),
    Start (..),
    Stored (..),
    fixtureWorktree,
    noSession,
    storeIn,
 )
import System.Directory (copyFile, doesFileExist)

{- | Copies a store in use to a new file, and marks its projections stale, so
the next kernel makes them again from the log. Throws when the store is busy.
-}
copyStore :: FilePath -> FilePath -> IO ()
copyStore real copy = do
    withConnection (readOnly real) $ \db ->
        execute db "vacuum into ?" (Only copy)
    withConnection copy $ \db -> do
        wholeInOneFile db
        -- No kernel is 998 versions ahead: each one sees a difference.
        execute_ db "update projection_versions set version = version + 998"

{- | The case, by its name, that has a kernel refold a stale store. Its clock is
a second past the log's last event.
-}
refoldCase :: Text -> FilePath -> IO Case
refoldCase name database = do
    last' <- withConnection database $ \db ->
        only =<< query_ db "select max(time) from events"
    time <- iso8601ParseM last'
    pure
        Case
            { name
            , start =
                StoreFile
                    Stored
                        { database
                        , worktree = fixtureWorktree
                        , session = noSession
                        , bindings = Map.empty
                        }
            , clock = addUTCTime 1 time
            , argv = "state" :| ["report", "runs"]
            , stdin = ""
            , stubs = []
            }

-- | Saves the store a command left as one file, for 'Stored'.
keepStore :: Ran -> FilePath -> IO ()
keepStore ran file = do
    withConnection left wholeInOneFile
    copyFile left file
  where
    left = storeIn ran.home

loggedEvents :: FilePath -> IO [Event]
loggedEvents file = withConnection file $ \db ->
    map event
        <$> query_ db "select run_id, seq, position, type, session_id from events"
  where
    event (run, place, position, kind, session) =
        Event (RunId run) place (Position position) kind (SessionId <$> session)

{- | The runs of a refolded store that have a state. No command works on one the
kernel refused to fold.
-}
foldedRuns :: FilePath -> IO (Set RunId)
foldedRuns file = withConnection file $ \db ->
    Set.fromList . map (RunId . fromOnly)
        <$> query_ db "select run_id from run_states"

-- | The payload of an event, in the version it was stored in.
storedData :: FilePath -> Event -> IO Object
storedData file Event {position = Position position} =
    withConnection file $ \db -> do
        text <-
            only
                =<< query
                    db
                    "select data from events where position = ?"
                    (Only position)
        either (throwIO . userError) pure (eitherDecodeStrictText text)

-- | A run at a moment, ready for commands.
data Cut = Cut
    { stored :: Stored
    , clock :: UTCTime
    -- ^ A second past the last event in the cut.
    , openSpan :: Maybe OpenSpan
    }

-- | The agent spawned last that is still at work.
data OpenSpan = OpenSpan
    { span :: Int
    , role :: Text
    }
    deriving stock (Eq, Show)

-- | Why there is no run to compare at a moment.
data NoCut
    = Unanswered NoAnswer
    | -- | The kernel fails on the cut log, or finds no state for its run.
      Refused
    deriving stock (Eq, Show)

{- | Cuts a refolded store at a moment, into a new file. The given function
runs the kernel that refolds the cut: 'SameKernel.Sandbox.withRan' of it.
-}
startAt ::
    (Case -> (Ran -> IO Bool) -> IO (Either NoAnswer Bool)) ->
    FilePath ->
    FilePath ->
    Moment ->
    IO (Either NoCut Cut)
startAt withKernel whole file moment = do
    cut whole file moment
    refold <- refoldCase ("refold " <> momentName moment) file
    refolded <- withKernel refold $ \ran -> do
        let succeeded = ran.exit == 0
        when succeeded (keepStore ran file)
        pure succeeded
    case refolded of
        Left why -> pure (Left (Unanswered why))
        Right False -> pure (Left Refused)
        Right True -> maybe (Left Refused) Right <$> bound refold.clock
  where
    event = momentEvent moment
    bound clock = withConnection file $ \db -> do
        place <- worktreeOf db event.run
        openSpan <- openSpanOf db event.run
        pure $ do
            worktree <- place
            let stored =
                    Stored
                        { database = file
                        , worktree
                        , session = fromMaybe noSession event.session
                        , bindings = bindingsOf event.run openSpan
                        }
            pure Cut {stored, clock, openSpan}

{- | Copies the log of the moment's run and its family, parents and children,
up to the moment into a new store. Positions stay. The projections are empty
and stale: a kernel has to refold them.
-}
cut :: FilePath -> FilePath -> Moment -> IO ()
cut whole file moment = withConnection file $ \db -> do
    execute db "attach ? as whole" (Only whole)
    execute_ db "pragma foreign_keys = on"
    withTransaction db $ do
        copySchema db
        execute
            db
            "create temp table family as with recursive \
            \up(id) as (select ? union select r.parent_run_id \
            \  from whole.runs r join up on r.id = up.id \
            \  where r.parent_run_id is not null), \
            \family(id) as (select id from up union select r.id \
            \  from whole.runs r join family f on r.parent_run_id = f.id) \
            \select id from family"
            (Only run)
        execute
            db
            "insert into main.runs select r.* from whole.runs r \
            \join whole.events e on e.run_id = r.id and e.seq = 1 \
            \where r.id in (select id from family) and e.position <= ? \
            \order by e.position"
            (Only position)
        execute
            db
            "insert into main.events select * from whole.events \
            \where run_id in (select id from family) and position <= ? \
            \order by position"
            (Only position)
        -- An event names a blob by its hash, a session its usage: no foreign
        -- key leads to either.
        execute_
            db
            "insert into main.blobs select * from whole.blobs \
            \where sha256 in (select json_extract(data, '$.location.sha256') \
            \  from main.events where type = 'artifact') order by rowid"
        execute_
            db
            "insert into main.usage select * from whole.usage \
            \where session_id in (select session_id from main.events) \
            \and time <= (select max(time) from main.events) order by rowid"
  where
    RunId run = (momentEvent moment).run
    Position position = lastPosition moment

-- | Makes the tables, indexes, triggers and views of @whole@, with no rows.
copySchema :: Connection -> IO ()
copySchema db = do
    statements <-
        query_
            db
            ( "select sql from whole.sqlite_schema where sql is not null and "
                <> notSqlitesOwn
                <> " order by rowid"
            )
    for_ statements $ \(Only statement) -> execute_ db (Query statement)
    -- The kernel knows its own file, and the schema's version, by these.
    for_ ["application_id", "user_version"] $ \pragma -> do
        value <- only =<< query_ db ("pragma whole." <> pragma)
        execute_ db $
            "pragma main." <> pragma <> " = " <> Query (Text.show @Int value)

{- | Where the run expects its repository, or nothing for a run with no state.
Moves the other runs of that directory away, so that it leads to one run.
-}
worktreeOf :: Connection -> RunId -> IO (Maybe FilePath)
worktreeOf db (RunId run) = do
    found <-
        query db "select worktree from run_states where run_id = ?" (Only run)
    for_ found $ \(Only worktree) ->
        execute
            db
            "update run_states set worktree = '/other/' || run_id \
            \where worktree = ? and run_id <> ?"
            (worktree :: FilePath, run)
    pure (fromOnly <$> listToMaybe found)

openSpanOf :: Connection -> RunId -> IO (Maybe OpenSpan)
openSpanOf db (RunId run) =
    fmap (uncurry OpenSpan) . listToMaybe
        <$> query
            db
            "select seq, json_extract(data, '$.agent_role') from events e \
            \where run_id = ? and type = 'span_started' and not exists \
            \  (select 1 from events x where x.run_id = e.run_id \
            \   and x.type = 'span_ended' \
            \   and json_extract(x.data, '$.span') = e.seq) \
            \order by seq desc limit 1"
            (Only run)

-- | Binds the session's lead and its worker to the run.
bindingsOf :: RunId -> Maybe OpenSpan -> Map FilePath ByteString
bindingsOf (RunId run) openSpan =
    Map.fromList $
        ("span-" <> worker, encodeUtf8 ("span " <> run <> " " <> Text.show at <> "\n"))
            : map (,encodeUtf8 ("run " <> run <> "\n")) ["main", "led-main", worker]
  where
    at = maybe 1 (.span) openSpan
    worker = Text.unpack workerId

{- | The rows of each table of a store, in the order they were written. No
store gives no table. 'shapeStreams' has the projection versions. The function
takes one table at a time, so a whole store need not be in memory at once.
-}
tableStreams :: (ByteString -> IO a) -> FilePath -> IO (Map Text a)
tableStreams use = ifStored $ \db -> do
    names <-
        query_
            db
            ( "select name from sqlite_schema where type = 'table' \
              \and name <> 'projection_versions' and "
                <> notSqlitesOwn
            )
    traverse (rowsOf db >=> use) . Map.fromList $
        [ (name, Query ("select * from \"" <> name <> "\" order by rowid"))
        | Only name <- names
        ]

-- | What makes a kernel refold: the schema and the projections' versions.
shapeStreams :: (ByteString -> IO a) -> FilePath -> IO (Map Text a)
shapeStreams use = ifStored $ \db ->
    traverse (rowsOf db >=> use) . Map.fromList $
        [
            ( "schema"
            , "select type, name, tbl_name, sql from sqlite_schema where "
                <> notSqlitesOwn
                <> " order by type, name"
            )
        ,
            ( "projection versions"
            , "select * from projection_versions order by name"
            )
        ]

-- | The condition on a row of @sqlite_schema@ that SQLite did not make itself.
notSqlitesOwn :: Query
notSqlitesOwn = "name not like 'sqlite\\_%' escape '\\'"

ifStored :: (Monoid a) => (Connection -> IO a) -> FilePath -> IO a
ifStored use file = do
    stored <- doesFileExist file
    if stored then withConnection file use else pure mempty

-- | One line per row. Values of two types never print alike.
rowsOf :: Connection -> Query -> IO ByteString
rowsOf db = fmap (Lazy.toStrict . Builder.toLazyByteString . foldMap line) . query_ db
  where
    line row = mconcat (intersperse "\t" (map value row)) <> "\n"
    value = \case
        SQLInteger n -> Builder.int64Dec n
        SQLFloat n -> Builder.doubleDec n
        SQLText text -> fromEncoding (toEncoding text)
        SQLBlob bytes -> "x" <> Builder.byteStringHex bytes
        SQLNull -> "null"

-- | Leaves no @-wal@ file: one copied file is then the whole store.
wholeInOneFile :: Connection -> IO ()
wholeInOneFile db = do
    mode <- only =<< query_ db "pragma journal_mode = delete"
    when (mode /= ("delete" :: Text)) $
        throwIO (userError "a store stays in WAL mode: it is still open")

-- | The one value of a query that always gives one.
only :: [Only a] -> IO a
only = \case
    [Only value] -> pure value
    rows -> throwIO . userError $ "one row expected, got " <> show (length rows)

-- | A URI that never writes the file. SQLite reads these three as syntax.
readOnly :: FilePath -> String
readOnly path = "file:" <> foldMap escaped path <> "?mode=ro"
  where
    escaped = \case
        '%' -> "%25"
        '?' -> "%3f"
        '#' -> "%23"
        character -> [character]
