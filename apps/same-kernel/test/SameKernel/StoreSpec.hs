module SameKernel.StoreSpec (spec) where

import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Database.SQLite.Simple (
    Connection,
    Only (..),
    Query,
    execute,
    execute_,
    query_,
    withConnection,
    withTransaction,
 )
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import SameKernel.Moment
import SameKernel.Store
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe, shouldReturn)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the copy of a store in use" $ do
        it "holds what is still in the -wal, and leaves the file as it was" $
            inFolder $ \folder -> do
                let real = folder </> "a store? 100%.db"
                    copy = folder </> "copy.db"
                makeStore real [("parent", "asked")]
                withConnection real $ \db -> do
                    _ <- query_ db "pragma journal_mode = wal" :: IO [Only Text]
                    insertEvent db 2 ("parent", "late")
                    before <- ByteString.readFile real

                    copyStore real copy

                    after <- ByteString.readFile real
                    (after == before) `shouldBe` True
                logOf copy `shouldReturn` [(1, "parent"), (2, "parent")]
                doesFileExist (copy <> "-wal") `shouldReturn` False

    describe "a cut" $
        it "holds the family's events up to the moment and none after" . hedgehog $ do
            logged <- forAll genLogged
            at <- forAll (Gen.int (Range.linear 1 (length logged)))
            let numbered = zip [1 ..] (map fst logged)
                family = ["parent", "child"] :: [Text]
                kept =
                    [ row
                    | row@(position, run) <- numbered
                    , position < at
                    , run `elem` family
                    ]
                moment =
                    JustBefore $
                        Event (RunId "child") 3 (Position at) "asked" Nothing
            cover 30 "a stranger's event is left out" $
                any ((== "stranger") . snd) (take (at - 1) numbered)

            found <- liftIO . inFolder $ \folder -> do
                makeStore (folder </> "whole.db") logged
                cut (folder </> "whole.db") (folder </> "cut.db") moment
                logOf (folder </> "cut.db")

            found === kept

    describe "the streams of a store" $ do
        it "differ in the one table that differs, by type too" $
            inFolder $ \folder -> do
                let one = folder </> "one.db"
                    two = folder </> "two.db"
                for_ [one, two] (`makeStore` [("parent", "asked")])
                equal <- (==) <$> tableStreams pure one <*> tableStreams pure two
                execute' one "insert into blobs values ('1', null)"
                execute' two "insert into blobs values (1, null)"

                left <- tableStreams pure one
                right <- tableStreams pure two

                equal `shouldBe` True
                Map.keys (Map.filter id (Map.intersectionWith (/=) left right))
                    `shouldBe` ["blobs"]

        it "name a changed projection version" $
            inFolder $ \folder -> do
                let file = folder </> "one.db"
                makeStore file []
                before <- shapeStreams pure file

                execute' file "update projection_versions set version = 2"

                after <- shapeStreams pure file
                after `shouldNotBe` before
                Map.lookup "schema" after `shouldBe` Map.lookup "schema" before

        it "are none where no store is" $
            inFolder $ \folder -> do
                tableStreams pure (folder </> "none.db") `shouldReturn` Map.empty
                doesFileExist (folder </> "none.db") `shouldReturn` False
  where
    inFolder = withSystemTempDirectory "store"
    execute' file statement = withConnection file (`execute_` statement)

logOf :: FilePath -> IO [(Int, Text)]
logOf file =
    withConnection
        file
        (`query_` "select position, run_id from events order by position")

{- | A log of a parent, its child and a stranger, as runs and kinds of event.
Each run starts before any other event of it.
-}
genLogged :: Gen [(Text, Text)]
genLogged = do
    rest <- Gen.list (Range.linear 0 20) $ do
        run <- Gen.element ["parent", "child", "stranger"]
        kind <- Gen.element ["asked", "fuel.set"]
        pure (run, kind)
    pure ([(run, "started") | run <- ["stranger", "parent", "child"]] <> rest)

-- | A store with only the columns this package reads. The e2e specs use a real one.
makeStore :: FilePath -> [(Text, Text)] -> IO ()
makeStore file logged = withConnection file $ \db -> withTransaction db $ do
    for_ schema (execute_ db)
    for_ (zip [1 ..] logged) (uncurry (insertEvent db))
  where
    schema :: [Query]
    schema =
        [ "create table runs (id text primary key, parent_run_id text references runs (id))"
        , "create table events (position integer primary key, run_id text references runs (id), seq integer, type text, time text, session_id text, data text)"
        , "create table blobs (sha256, content)"
        , "create table usage (session_id text, time text)"
        , "create table projection_versions (name text, version integer)"
        , "insert into projection_versions values ('run_states', 1)"
        , "insert into runs values ('parent', null), ('child', 'parent'), ('stranger', null)"
        ]

insertEvent :: Connection -> Int -> (Text, Text) -> IO ()
insertEvent db position (run, kind) =
    execute
        db
        "insert into events select ?, ?, 1 + count(*), ?, '2026-01-01T00:00:00.000Z', 's', '{}' from events where run_id = ?"
        (position, run, kind, run)
