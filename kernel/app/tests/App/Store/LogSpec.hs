{- | The log's contract, held by the IO interpreter over a temp run store and
by the in-memory double alike, so the two cannot drift apart; and what only
the store does: hold up under writers at once, link a child to its parent,
and keep each row in the DDL's shape.
-}
module App.Store.LogSpec (spec) where

import App.Store.Log (
    Appending (..),
    Log,
    Logged,
    Unread (Unread),
    appending,
    blob,
    children,
    exists,
    firstEvent,
    inNotes,
    locked,
 )
import App.Store.Log qualified as Log
import App.Testlib.Doubles.Log (runLogInMemory)
import Control.Exception (IOException)
import Control.Exception qualified as Exception
import Control.Monad (replicateM_, void)
import Data.ByteString (ByteString)
import Data.Either (fromRight, isLeft)
import Data.Foldable (for_, traverse_)
import Data.List (isInfixOf, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Database.SQLite.Simple qualified as SQLite
import Effectful (Eff, runPureEff, (:>))
import Effectful.Exception (throwIO, try)
import Effectful.State.Static.Local (evalState, get, put)
import Engine.Run.Stored.Child (Stop (..), StopCause (Gave), StopReason (..))
import Engine.Run.Stored.Event (
    EngineEvent (..),
    Note (..),
    RefusalCode (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Parent (..),
    Principal (..),
 )
import Engine.Store.Batch (Batch (..), Write (Append))
import Engine.Store.Batch qualified as Batch (Write (Start))
import Engine.Store.Blob (BlobRow (..), blobInsert)
import Engine.Store.Effects.Impl.Connection (
    Bound (..),
    Durability (Full),
    OnStale (Refresh),
    patience,
    withStore,
 )
import Engine.Store.Effects.Impl.Events qualified as Store
import Engine.Store.Effects.Log (Position (..))
import Engine.Store.EventRow (EventRow)
import Engine.Store.EventRow qualified as Row
import Engine.Store.RunRow (RunRow (..))
import Engine.Store.Testlib.Doubles.Log (noRuns, written)
import Engine.Store.Upcast (
    Cause (..),
    DropReason (..),
    Upcasts,
    shipped,
    versionOf,
 )
import Facts.Gaps.Api (GapEvent (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Review.Data.Stored.Raise qualified as ReviewLog (
    Raise (..),
    RaisedIn (..),
 )
import Facts.Usage.Testlib.UsageGen (genUsageRow)
import Hedgehog (PropertyT, annotateShow, assert, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Run.Codec (eventRow, runRow)
import Run.Event (Envelope (..), Event (..), Source (..), eventType)
import Run.Fold (Append (..), append, replay)
import Run.State qualified as State
import Run.Testlib.EventGen (genEnvelope)
import Run.Testlib.LogLines (inSession)
import Run.Testlib.Payload.Fixtures (dropping, retiring)
import Run.Testlib.RunGen (g)
import Run.Testlib.SessionGen (genStart, sessionBegun)
import Run.Testlib.Store.Fixtures (atStore, atStoreWith, record)
import Shared.Stored.Artifact (Blob (..), blobKey, sha256Of, sha256Text)
import Shared.Stored.FlowName (LedFlow (..), ReviewedFlow (..))
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    EventRef (EventRef),
    RunId,
    SessionId (..),
    runIdText,
 )
import Shared.Stored.StepArtifact (
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    TaskId (..),
    Url (..),
 )
import Shared.Stored.Trigger (StartSource (..), Trigger (..))
import Shared.Testlib.Concurrently (bothAtOnce)
import Shared.Testlib.IdGen (genTime)
import Shared.Testlib.Spelled (absolutePath, runId)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "App.Store.Log" $ do
    describe "runLogIO" $ contract inStore
    describe "App.Testlib.Doubles.Log" $ contract inMemory
    describe "the run store" $ do
        it "numbers every event of writers at once densely, losing none" $
            withSystemTempDirectory "state-store" $ \dir -> do
                let perWriter = 25 :: Int
                    -- Each append on its own connection, as each process has one.
                    writer = replicateM_ perWriter (atStore dir (locked top appendOne))
                atStore dir (record top [started top])

                bothAtOnce writer writer

                atStore dir (locked top (\logged -> ([], map (.seq) . (.events) <$> logged)))
                    `shouldReturn` Right [1 .. 1 + 2 * fromIntegral perWriter]

        it "throws the store's IOError when a held write lock outlasts the retry bound" $
            withSystemTempDirectory "state-store" $ \dir -> do
                let path = dir </> "state" </> "kernel-v2.db"
                    deciding store = Store.locked store (runIdText top) (const (Nothing, ()))
                atStore dir (record top [started top])

                failed <- SQLite.withConnection path $ \holder -> do
                    SQLite.execute_ holder "BEGIN IMMEDIATE"
                    -- A zero bound gives up at the first busy wait's end.
                    Exception.try @IOException
                        (withStore (Bound 0) Refresh Full path (Log.projected shipped) deciding)

                either (Just . ioeGetErrorString) (const Nothing) failed
                    `shouldSatisfy` any ("the run store: SQLite3 returned ErrorBusy" `isPrefixOf`)

        it "keeps one blobs row for the same content stored twice" $
            withSystemTempDirectory "state-store" $ \dir -> do
                let plan = Blob "the plan"
                atStore dir $ do
                    appending top (const (Appending [started top] [plan], ()))
                    appending top (const (Appending [followed top 2] [plan], ()))

                storeRows
                    dir
                    "SELECT count(*) FROM blobs WHERE sha256 = ?"
                    (SQLite.Only (sha256Text (blobKey plan)))
                    `shouldReturn` [SQLite.Only (1 :: Int)]

        modifyMaxSuccess (const 30) $
            it "keeps one usage row of a request sent twice from one source" . hedgehog $ do
                request <- forAll genUsageRow
                stored <- evalIO . withSystemTempDirectory "state-store" $ \dir -> do
                    atStore dir (Log.appendUsage (request :| []) >> Log.appendUsage (request :| []))
                    storeRows dir "SELECT count(*) FROM usage" ()
                stored === [SQLite.Only (1 :: Int)]

        it "stores no row of a kept batch when a later one breaks a CHECK" $
            withSystemTempDirectory "state-store" $ \dir -> do
                let path = dir </> "state" </> "kernel-v2.db"
                    row digit sizeBytes =
                        blobInsert
                            BlobRow
                                { sha256 = Text.replicate 64 digit
                                , sizeBytes
                                , content = "the plan"
                                }
                    good = row "a" 8
                    missized = row "b" 9
                    keeping store = Store.keep store (good :| [missized])
                atStore dir Log.open

                failed <-
                    Exception.try @IOException
                        (withStore patience Refresh Full path (Log.projected shipped) keeping)

                either (Just . ioeGetErrorString) (const Nothing) failed
                    `shouldSatisfy` any ("blobs_size_bytes_matches_content" `isInfixOf`)
                storeRows dir "SELECT count(*) FROM blobs" ()
                    `shouldReturn` [SQLite.Only (0 :: Int)]

        it "throws on a stored blob whose content does not hash to its key" $
            withSystemTempDirectory "state-store" $ \dir -> do
                let key = blobKey (Blob "the plan")
                atStore dir (record top [started top])
                storeExecute
                    dir
                    "INSERT INTO blobs (sha256, size_bytes, content) VALUES (?, 9, ?)"
                    (sha256Text key, "edited by" :: ByteString)

                atStore dir (try @IOException (blob key)) >>= (`shouldSatisfy` isLeft)

        it "lists the runs started as a run's children" $
            withSystemTempDirectory "state-store" $ \dir -> do
                atStore dir (recordEach [started top, childOf top child, started other])

                atStore dir (traverse children [top, child, other])
                    `shouldReturn` [[child], [], []]

        it "lists two children started in one millisecond in the order they started" $
            withSystemTempDirectory "state-store" $ \dir -> do
                let first = childOf top child
                    second = (childOf top other) {ts = addUTCTime 0.0001 first.ts}
                atStore dir (recordEach [started top, first, second])

                atStore dir (children top) `shouldReturn` [child, other]

        modifyMaxSuccess (const 30) $ do
            it
                "writes each event's row in the DDL's shape: 24-character time, the schema_version the codec ships for its type, 16-hex hook_digest"
                . hedgehog
                $ do
                    events <-
                        forAll
                            (Gen.list (Range.linear 1 8) (Gen.filter (namesNoSpan . (.event)) genEnvelope))
                    let logged = started top : zipWith (\n e -> e {run = top, seq = n}) [2 ..] events
                    stored <- evalIO . withSystemTempDirectory "state-store" $ \dir -> do
                        atStore dir (record top logged)
                        storeRows
                            dir
                            "SELECT time, schema_version, hook_digest FROM events WHERE run_id = ? ORDER BY seq"
                            (SQLite.Only (runIdText top))
                    annotateShow stored
                    for_ (zip logged stored) $ \(e, (time, version, digest)) -> do
                        Text.length time === 24
                        version === versionOf shipped (eventType e.event)
                        case e.source of
                            Cli -> digest === Nothing
                            Hook (Digest hook) -> digest === Just hook
                        assert
                            ( all
                                (\d -> Text.length d == 16 && Text.all (`elem` ['0' .. '9'] <> ['a' .. 'f']) d)
                                digest
                            )

            it
                "writes a run's runs row in its first event's transaction, a function of that event alone"
                . hedgehog
                $ do
                    start <- forAll genStart
                    ts <- forAll genTime
                    let begun = (started top) {ts, event = OfEngine (Started start)}
                        parents = [p.run | ByRole p _ _ <- [start.principal]]
                    -- A run is never its own parent: the shell starts a child under another run.
                    assert (top `notElem` parents)
                    indexed <- evalIO . withSystemTempDirectory "state-store" $ \dir -> do
                        atStore dir (recordEach (map started parents))
                        atStore dir (record top [begun])
                        storeRows
                            dir
                            "SELECT id, parent_run_id, flow, notes_dir, created_at FROM runs WHERE id = ?"
                            (SQLite.Only (runIdText top))
                    indexed
                        === [ (row.id, row.parentRunId, row.flow, row.notesDir, row.createdAt)
                            | Just row <- [runRow begun]
                            ]

{- | Runs a program, read through these upcasts, on a log with these runs,
each its events, then these writes of raw rows as another writer left them,
past the domain's mapping; the program gets nothing else.
-}
type Backend =
    forall a.
    Upcasts ->
    [Envelope] ->
    [Write] ->
    (forall es. (Log :> es) => Eff es a) ->
    IO a

-- | A temp run store, found as the shell finds it: from @XDG_STATE_HOME@.
inStore :: Backend
inStore upcasts seeded byHand program = withSystemTempDirectory "state-log" $ \dir -> do
    atStore dir (recordEach seeded)
    -- Raw rows through the store's own write, past the domain's mapping.
    withStore
        patience
        Refresh
        Full
        (dir </> "state" </> "kernel-v2.db")
        (Log.projected upcasts)
        (for_ byHand . writeRaw)
        >>= either (fail . show) pure
    atStoreWith upcasts dir program
  where
    writeRaw store write = Store.locked store (runOf write) (const (Just (Batch write []), ()))

-- | Appends each line to its own run, one lock a line.
recordEach :: (Log :> es) => [Envelope] -> Eff es ()
recordEach = traverse_ (\e -> record e.run [e])

-- | The rows a query reads from the store under this @XDG_STATE_HOME@.
storeRows ::
    (SQLite.ToRow q, SQLite.FromRow r) => FilePath -> SQLite.Query -> q -> IO [r]
storeRows dir sql params =
    SQLite.withConnection
        (dir </> "state" </> "kernel-v2.db")
        (\c -> SQLite.query c sql params)

-- | A statement run on the store under this @XDG_STATE_HOME@, past the kernel, as an admin edits it.
storeExecute :: (SQLite.ToRow q) => FilePath -> SQLite.Query -> q -> IO ()
storeExecute dir sql params =
    SQLite.withConnection
        (dir </> "state" </> "kernel-v2.db")
        (\c -> SQLite.execute c sql params)

inMemory :: Backend
inMemory upcasts seeded byHand program =
    pure . runPureEff . evalState noRuns . runLogInMemory upcasts $ do
        recordEach seeded
        for_ byHand $ \write ->
            get
                >>= either (throwIO . userError) put
                    . written (runOf write) (Batch write [])
        program

-- | The run a write's rows belong to.
runOf :: Write -> Text.Text
runOf = \case
    Append (row :| _) -> row.runId
    Batch.Start _ (row :| _) -> row.runId

contract :: Backend -> Spec
contract on = do
    let backend :: [Envelope] -> (forall es. (Log :> es) => Eff es a) -> IO a
        backend seeded = on shipped seeded []
    it "starts a run, appends each decision's events and reads them back" $ do
        seen <- backend [] $ do
            before <- exists top
            first <- locked top (([started top],) . eventsOf)
            second <- locked top (([followed top 2],) . eventsOf)
            after <- locked top (([],) . eventsOf)
            line <- firstEvent top
            pure (before, first, second, after, line)

        seen
            `shouldBe` ( False
                       , Right []
                       , Right [started top]
                       , Right [started top, followed top 2]
                       , Just (Right (started top))
                       )

    it "stores a decision's blobs with its events, read back by their keys" $ do
        let plan = Blob "the plan"
            notes = Blob "the notes"
        found <- backend [] $ do
            appending top (const (Appending [started top] [plan, notes], ()))
            traverse blob [blobKey plan, blobKey notes, sha256Of "never stored"]

        found `shouldBe` [Just plan, Just notes, Nothing]

    it "keeps one blob per content, however often a decision carries it" $ do
        let plan = Blob "the plan"
        found <- backend [started top] $ do
            appending top (const (Appending [followed top 2] [plan, plan], ()))
            appending top (const (Appending [followed top 3] [plan], ()))
            blob (blobKey plan)

        found `shouldBe` Just plan

    it "writes no blob of a decision that appends no event" $ do
        let plan = Blob "the plan"
        found <- backend [started top] $ do
            appending top (const (Appending [] [plan], ()))
            blob (blobKey plan)

        found `shouldBe` Nothing

    it "keeps no run that a decision appends nothing to" $ do
        kept <- backend [] (record top [] >> exists top)

        kept `shouldBe` False

    it "reads the first event of a run, and none of an absent one" $ do
        firsts <- backend [started top] (traverse firstEvent [top, other])

        firsts `shouldBe` [Just (Right (started top)), Nothing]

    it "reads the line a ref names past a row it cannot read, or none" $ do
        found <-
            on
                shipped
                [started top]
                [appended unknownRow, appended (eventRow (followed top 3))]
                ( traverse
                    Log.lineAt
                    [ EventRef top 1
                    , EventRef top 2
                    , EventRef top 3
                    , EventRef top 4
                    , EventRef other 1
                    ]
                )

        found
            `shouldBe` [ Just (Right (started top))
                       , Just (Left (Unread 2 "no_such_event" 1 NotReadable))
                       , Just (Right (followed top 3))
                       , Nothing
                       , Nothing
                       ]

    it "reads no line of a retired row" $ do
        found <-
            on
                retiring
                [started top]
                [appended (retiredRow Nothing)]
                (Log.lineAt (EventRef top 2))

        found `shouldBe` Nothing

    it "keeps each run's events apart" $ do
        seen <-
            backend
                [started top, started other]
                (locked other (\logged -> ([], map (.run) <$> eventsOf logged)))

        seen `shouldBe` Right [other]

    it "throws on an event whose seq the log holds already" $ do
        failed <-
            backend
                [started top]
                (try @IOException (record top [followed top 1]))

        failed `shouldSatisfy` isLeft

    it "throws on an event that leaves a gap in the seqs" $ do
        failed <-
            backend
                [started top]
                (try @IOException (record top [followed top 3]))

        failed `shouldSatisfy` isLeft

    it "lists the runs started in a notes dir, oldest first" $ do
        found <-
            backend
                [started top, childOf top child, started other]
                (traverse inNotes ["/notes", "/child", "/none"])

        found `shouldBe` [[top, other], [child], []]

    it "lists the runs with no parent run, in the order they started, and no child" $ do
        found <- backend [started other, childOf other child, started top] Log.roots

        found `shouldBe` [other, top]

    it
        "has no last position while empty, and one that each append to any run raises"
        $ do
            none <- backend [] Log.lastPosition
            moved <- backend [started top, started other] $ do
                before <- Log.lastPosition
                still <- Log.lastPosition
                record top [followed top 2]
                after <- Log.lastPosition
                pure (before == still, before < after)

            (none, moved) `shouldBe` (Nothing, (True, True))

    it
        "lists the roots with an event after a position, a child's at any depth too, in the order they started"
        $ do
            let grandchild = runId "dddd0000"
                movedBy moves = do
                    at <- Log.lastPosition
                    _ <- moves
                    maybe (pure []) Log.rootsMovedSince at
                line ofRun = record ofRun [followed ofRun 2]
            found <-
                backend
                    [started other, started top, childOf top child, childOf child grandchild]
                    ( sequenceA
                        [ movedBy (pure ())
                        , movedBy (line other)
                        , movedBy (line grandchild)
                        , movedBy (line child *> line top)
                        , Log.rootsMovedSince (Position 0)
                        ]
                    )

            found `shouldBe` [[], [other], [top], [top], [other, top]]

    it "lists the active runs with no parent run: no stopped one and no child" $ do
        let stop = envelope top 2 (OfEngine (Stopped (Stop (Gave Blocked) "done")))
        found <-
            backend [started other, childOf other child, started top, stop] Log.activeRoots

        found `shouldBe` [other]

    it "lists a run with no parent run whose log it cannot read" $ do
        found <- on shipped [started top, started other] [appended unknownRow] Log.roots

        found `shouldBe` [top, other]

    it "finds the run placed in a worktree last, not the one started there last" $ do
        let moved run n path = envelope run n (OfEngine (WorktreeMoved (absolutePath path) Nothing))
        found <-
            backend
                [started top, started other, moved top 2 "/away", moved top 3 "/work"]
                (traverse Log.lastAt ["/work", "/away", "/none"])

        found `shouldBe` [Just top, Nothing, Nothing]

    it
        "finds the review run started last on a PR, whatever its id, and none on another"
        $ do
            found <-
                backend
                    [reviewing child pr7, reviewing top pr7, reviewing other pr8]
                    (traverse Log.latestReviewOf [Url pr7, Url "https://github.com/o/r/pull/9"])

            found `shouldBe` [Just top, Nothing]

    it "lists the runs a session started or bound, oldest first, and no other" $ do
        let mine = SessionId "s1"
            theirs = SessionId "s2"
            unbound = runId "dddd0000"
        found <-
            backend
                [ inSession theirs (started other)
                , inSession mine (started top)
                , inSession theirs (started child)
                , inSession theirs (started unbound)
                , inSession mine (envelope child 2 (sessionBegun (ByInit (Just (AgentId "a1")))))
                , inSession mine (envelope top 2 (sessionBegun (ByInit Nothing)))
                , inSession mine (envelope unbound 2 (sessionBegun (ByHarness Startup)))
                , inSession mine (followed other 2)
                ]
                (traverse Log.ofSession [mine, theirs, SessionId "s3"])

        found `shouldBe` [[top, child], [other, child, unbound], []]

    it "lists a session's run whose log holds a row it cannot read" $ do
        found <-
            on
                shipped
                [inSession (SessionId "s1") (started top)]
                [appended unknownRow]
                (Log.ofSession (SessionId "s1"))

        found `shouldBe` [top]

    it "throws on events for a run never started that do not start it" $ do
        failed <-
            backend [] (try @IOException (record top [followed top 1]))

        failed `shouldSatisfy` isLeft

    it
        "gives a gap's link each run holding a link, then each run a link names and the root's, no other"
        $ do
            let unrelated = runId "dddd0000"
            beside <-
                backend
                    [ started top
                    , envelope top 2 (OfGap (GapSame 1 (EventRef other 1)))
                    , started other
                    , started child
                    , started unrelated
                    ]
                    ( Log.appendingBeside
                        (Log.GapLinked child)
                        unrelated
                        (\others _ -> (Appending [] [], map fst others))
                    )

            beside `shouldBe` [top, child, other]

    it "throws on a second row of a hook digest the run holds already" $ do
        failed <- backend [started top] $ do
            record top [hooked {seq = 2}]
            try @IOException (record top [hooked {seq = 3}])

        failed `shouldSatisfy` isLeft

    it "lists a run's children by its runs row, its first row one it cannot read" $ do
        found <-
            on
                shipped
                [started top]
                [ Batch.Start index (unknownStart :| [])
                | Just index <- [runRow (childOf top child)]
                ]
                (children top)

        found `shouldBe` [child]

    modifyMaxSuccess (const 30) $ do
        it
            "only grows: each decision's log holds the one before it, its seqs dense from 1"
            . hedgehog
            $ do
                batches <- forAll (Gen.list (Range.linear 1 5) (Gen.int (Range.linear 1 3)))
                reads' <- evalIO $ backend [started top] $ do
                    let decide size = \case
                            Right logged ->
                                ( [ followed top (fromIntegral logged.rows + k) | k <- [1 .. fromIntegral size]
                                  ]
                                , logged.events
                                )
                            Left _ -> ([], [])
                    before <- traverse (locked top . decide) batches
                    final <- locked top (\logged -> ([], fromRight [] (eventsOf logged)))
                    pure (before <> [final])
                annotateShow reads'
                assertGrows reads'
                map (.seq) (last reads') === [1 .. fromIntegral (1 + sum batches)]

        it "appends a hook's event fired again once" . hedgehog $ do
            fired <- forAll (Gen.int (Range.linear 1 4))
            logged <- evalIO $ backend [started top] $ do
                replicateM_ fired (locked top hookOnce)
                locked top (\logged -> ([], fromRight [] (eventsOf logged)))
            map (.source) logged === [Cli, hooked.source]

        it "takes a request's counts sent again and leaves every run's log as it was"
            . hedgehog
            $ do
                requests <- forAll (Gen.nonEmpty (Range.linear 1 5) genUsageRow)
                logged <- evalIO $ backend [started top, followed top 2] $ do
                    Log.appendUsage requests
                    Log.appendUsage requests
                    locked top (([],) . eventsOf)
                logged === Right [started top, followed top 2]

    it "gives a decision the row it cannot read, naming its seq and type" $ do
        refused <-
            on shipped [started top] [appended unknownRow] $
                locked top $ \case
                    Left unread -> ([], Left unread)
                    Right logged -> ([followed top (fromIntegral logged.rows + 1)], Right ())

        refused
            `shouldBe` Left (Unread 2 "no_such_event" 1 NotReadable)

    it "gives a decision the reason a row's version was dropped, appending nothing" $ do
        (refused, stored) <-
            on dropping [started top] [appended unknownRow] $
                (,)
                    <$> locked top (\logged -> (fst (appendOne logged), void logged))
                    <*> Log.rows top

        refused
            `shouldBe` Left
                (Unread 2 "no_such_event" 1 (DroppedFor (DropReason "its shape held no owner")))
        length stored `shouldBe` 2

    it "appends after a retired row at the next seq, the row skipped" $ do
        logged <- on retiring [started top] [appended (retiredRow Nothing)] $ do
            locked top appendOne
            locked top (\logged -> ([], (.seq) <$> fromRight [] (eventsOf logged)))

        logged `shouldBe` [1, 3]

    it "skips a hook fired again on a retired row of that hook" $ do
        logged <- on retiring [started top] [appended (retiredRow (Just "0123456789abcdef"))] $ do
            locked top hookOnce
            locked top (\logged -> ([], (\l -> (map (.seq) l.events, l.rows)) <$> logged))

        logged `shouldBe` Right ([1], 2)

-- | The log's events, or the row it cannot read.
eventsOf :: Either Unread Logged -> Either Unread [Envelope]
eventsOf = fmap (.events)

-- | A write of this one row, appended.
appended :: EventRow -> Write
appended row = Append (row :| [])

-- | Seq 2 of 'top', of a type no kernel knows.
unknownRow :: EventRow
unknownRow = (eventRow (followed top 2)) {Row.eventType = "no_such_event"}

-- | The first row of 'child' under 'top', of a type no kernel knows.
unknownStart :: EventRow
unknownStart = (eventRow (childOf top child)) {Row.eventType = "no_such_event"}

-- | Seq 2 of 'top', of the type 'retiring' retired, written by this hook if any.
retiredRow :: Maybe Text.Text -> EventRow
retiredRow digest =
    (eventRow (followed top 2))
        { Row.eventType = "legacy.note"
        , Row.hookDigest = digest
        }

-- | Each read holds the one before it as its prefix.
assertGrows :: [[Envelope]] -> PropertyT IO ()
assertGrows reads' =
    for_ (zip reads' (drop 1 reads')) $ \(before, after) -> assert (before `isPrefixOf` after)

{- | A hook's event appended as the shell appends one: unless the replayed
log has its id already ('append'), whose unique key the store holds too.
-}
hookOnce :: Either a Logged -> ([Envelope], ())
hookOnce = \case
    Right logged
        | first : rest <- logged.events
        , Right state <- replay g (first :| rest)
        , let next = hooked {seq = logged.rows + 1}
        , Right (Appended _) <-
            append g state {State.seen = state.seen <> logged.seen} next ->
            ([next], ())
    _ -> ([], ())

-- | A hook's event on 'top', its seq set at append.
hooked :: Envelope
hooked = (followed top 0) {source = Hook (Digest "0123456789abcdef")}

-- | A run's first event.
started :: RunId -> Envelope
started run =
    envelope
        run
        1
        ( OfEngine
            ( Started
                Start
                    { flow = Leads Engineer
                    , notes = "/notes"
                    , principal = ByUser OwnPr
                    , interface = Set.empty
                    , worktree = absolutePath "/work"
                    , repo = Nothing
                    , deadline = Nothing
                    }
            )
        )

-- | A review run's first event, of this PR.
reviewing :: RunId -> Text.Text -> Envelope
reviewing run url =
    envelope
        run
        1
        ( OfEngine
            ( Started
                Start
                    { flow = Reviews Review (ReviewsPr (Url url))
                    , notes = "/review"
                    , principal = ByUser OwnPr
                    , interface = Set.empty
                    , worktree = absolutePath "/work"
                    , repo = Nothing
                    , deadline = Nothing
                    }
            )
        )

pr7, pr8 :: Text.Text
pr7 = "https://github.com/o/r/pull/7"
pr8 = "https://github.com/o/r/pull/8"

-- | A child's first event, under this parent.
childOf :: RunId -> RunId -> Envelope
childOf parent run =
    envelope
        run
        1
        ( OfEngine
            ( Started
                Start
                    { flow = Leads Engineer
                    , notes = "/child"
                    , principal = ByRole (Parent parent (InFan (Tasked (TaskId "t1")))) OwnPr minBound
                    , interface = Set.empty
                    , worktree = absolutePath "/work"
                    , repo = Nothing
                    , deadline = Nothing
                    }
            )
        )

-- | An event past the start, at this seq.
followed :: RunId -> Integer -> Envelope
followed run n =
    envelope run n (OfEngine (Refused (Note (RefusalCode "no_edge") "n" "f")))

-- | One more event after those logged.
appendOne :: Either a Logged -> ([Envelope], ())
appendOne = \case
    Right logged -> ([followed top (fromIntegral logged.rows + 1)], ())
    Left _ -> ([], ())

{- | Whether the event names no worker's span: the span id a generated
finding names is no span of its log, which the findings table's foreign key
refuses.
-}
namesNoSpan :: Event -> Bool
namesNoSpan = \case
    OfReview (FindingRaised (ReviewLog.At (ReviewLog.ThisRound _ (Just _))) _) -> False
    _ -> True

envelope :: RunId -> Integer -> Event -> Envelope
envelope run n event =
    Envelope
        { source = Cli
        , seq = fromIntegral n
        , ts = UTCTime (fromGregorian 2026 11 13) 0
        , run
        , head = Nothing
        , session = Nothing
        , event
        }

top, child, other :: RunId
top = runId "00010203"
child = runId "0a0b0c0d"
other = runId "ffff0000"
