{- | The file system's contract, held by the real disk and by the in-memory
double alike, so the two cannot drift apart; and what only the real disk shows:
its temp files, its threads and the children it starts.
-}
module Shared.Effects.FileSystemSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException)
import Control.Exception qualified as Exception
import Data.Either (isLeft)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Exception (try)
import Effectful.State.Static.Local (evalState)
import Shared.Effects.FileSystem (
    RoFileSystem,
    WrFileSystem,
    absolute,
    createDirectory,
    exists,
    inDirectory,
    listDirectory,
    readBytes,
    readContents,
    readText,
    removeFile,
    writeNew,
    writeText,
    writeTextAtomic,
 )
import Shared.Effects.Impl.FileSystem (
    keepDescriptors,
    procHere,
    runFileSystemIO,
 )
import Shared.Testlib.Concurrently (bothAtOnce)
import Shared.Testlib.Doubles.FileSystem (Disk (..), runFileSystemInMemory)
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.IO (hGetContents')
import System.IO.Error (isDoesNotExistError)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO qualified as Posix
import System.Process (
    CreateProcess (std_in),
    StdStream (CreatePipe),
    withCreateProcess,
 )
import System.Timeout (timeout)
import Test.Hspec (Spec, around, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = describe "Shared.Effects.FileSystem" $ do
    describe "runFileSystemIO" $ contract onRealDisk
    describe "Shared.Testlib.Doubles.FileSystem" $ contract inMemory
    describe "the real disk" . around (withSystemTempDirectory "state-fs") $ do
        it "leaves no temp file beside a file it replaces" $ \dir -> do
            let file = dir </> "binding"

            onDisk $ writeText file "old" >> writeTextAtomic file "new"

            Directory.listDirectory dir `shouldReturn` ["binding"]

        it "scopes the directory to its own thread, not the process" $ \dir -> do
            let (dirA, dirB) = (dir </> "a", dir </> "b")
            onDisk $
                createDirectory dirA
                    >> createDirectory dirB
                    >> writeText (dirA </> "marker-a") "x"
            (aIn, bIn, aChecked) <- (,,) <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar

            -- The handshakes hold B inside its directory while A looks, so a
            -- process-wide change of directory fails every run, not by timing.
            bothAtOnce
                ( do
                    found <- onDisk . inDirectory dirA $ do
                        liftIO (putMVar aIn () >> takeMVar bIn)
                        exists "marker-a" <* liftIO (putMVar aChecked ())
                    found `shouldBe` True
                )
                ( do
                    takeMVar aIn
                    onDisk . inDirectory dirB $
                        liftIO (putMVar bIn () >> takeMVar aChecked)
                )

        it "starts a child without the descriptors this process was started with" $ \_ -> do
            (readEnd, writeEnd) <- Posix.createPipe
            keepDescriptors
            child <- onDisk $ procHere "cat" []

            -- The child waits on its stdin, so it outlives this process's own end of
            -- the pipe: the pipe ends at once only when the child has none.
            withCreateProcess child {std_in = CreatePipe} $ \_ _ _ _ -> do
                Posix.closeFd writeEnd
                timeout 10000000 (Posix.fdToHandle readEnd >>= hGetContents')
                    `shouldReturn` Just ""

-- | Runs a program on a file system, given an empty directory of its own.
type Runs =
    forall a.
    (forall es. (WrFileSystem :> es, RoFileSystem :> es) => FilePath -> Eff es a) ->
    IO a

onRealDisk :: Runs
onRealDisk program = withSystemTempDirectory "state-fs" (\dir -> onDisk (program dir))

inMemory :: Runs
inMemory program =
    runEff . evalState disk . runFileSystemInMemory $ program "/work"
  where
    disk = Disk {files = Map.empty, dirs = Set.fromList ["/", "/work"], cwd = "/"}

contract :: Runs -> Spec
contract runs = do
    it "writes a file's text and reads it back" $
        runs
            ( \dir -> do
                writeText (dir </> "pointer") "/notes ünïcode\n"
                readText (dir </> "pointer")
            )
            `shouldReturn` Just "/notes ünïcode\n"

    it "reads no text of an absent file" $
        runs (\dir -> readText (dir </> "absent")) `shouldReturn` Nothing

    it "throws on the bytes of an absent file" $ do
        read' <- Exception.try (runs (\dir -> readBytes (dir </> "absent")))

        either isDoesNotExistError (const False) read' `shouldBe` True

    it "creates a directory and its missing parents" $
        runs
            ( \dir -> do
                let deep = dir </> "a" </> "b"
                createDirectory deep >> createDirectory deep
                writeText (deep </> "f") "x"
                readText (deep </> "f")
            )
            `shouldReturn` Just "x"

    it "replaces a file's text whole" $
        runs
            ( \dir -> do
                let file = dir </> "binding"
                writeText file "old" >> writeTextAtomic file "run ünïcode\n"
                readText file
            )
            `shouldReturn` Just "run ünïcode\n"

    it "removes a file, and one already absent" $
        runs
            ( \dir -> do
                let file = dir </> "stash"
                writeText file "x" >> removeFile file >> removeFile file
                listDirectory dir
            )
            `shouldReturn` []

    it "lists a directory's names, and none of an absent one" $ do
        (names, absent) <- runs $ \dir -> do
            createDirectory (dir </> "s1") >> writeText (dir </> "main") "x"
            (,) <$> listDirectory dir <*> listDirectory (dir </> "absent")

        (sort names, absent) `shouldBe` (["main", "s1"], [])

    it "resolves relative paths against the directory it runs in" $
        runs
            ( \dir -> do
                createDirectory (dir </> "work")
                inDirectory (dir </> "work") $
                    writeText "f" "x" >> readText (dir </> "work" </> "f")
            )
            `shouldReturn` Just "x"

    describe "over a directory" $ do
        it "refuses to write a text" $
            runs (atDirectory (refused . (`writeText` "x"))) `shouldReturn` True

        it "refuses to replace a text whole" $
            runs (atDirectory (refused . (`writeTextAtomic` "x"))) `shouldReturn` True

        it "writes no new file" $
            runs (atDirectory (`writeNew` "x")) `shouldReturn` False

        it "refuses to remove it as a file" $
            runs (atDirectory (refused . removeFile)) `shouldReturn` True

        it "refuses to read its contents" $
            runs (atDirectory (\path -> absolute path >>= refused . readContents))
                `shouldReturn` True

    describe "over a file" $ do
        it "refuses to create a directory" $
            runs (atFile (refused . createDirectory)) `shouldReturn` True

        it "refuses to list it" $
            runs (atFile (refused . listDirectory)) `shouldReturn` True

    describe "below a file" $ do
        it "refuses to create a directory" $
            runs (belowFile (refused . createDirectory)) `shouldReturn` True

        it "refuses to remove a file" $
            runs (belowFile (refused . removeFile)) `shouldReturn` True

        it "refuses to read contents" $
            runs (belowFile (\path -> absolute path >>= refused . readContents))
                `shouldReturn` True

        it "refuses to list a directory" $
            runs (belowFile (refused . listDirectory)) `shouldReturn` True

-- | The act on the path of a directory made in this one.
atDirectory ::
    (WrFileSystem :> es) => (FilePath -> Eff es a) -> FilePath -> Eff es a
atDirectory act dir = createDirectory path >> act path
  where
    path = dir </> "a"

-- | The act on the path of a file written in this directory.
atFile :: (WrFileSystem :> es) => (FilePath -> Eff es a) -> FilePath -> Eff es a
atFile act dir = writeText path "x" >> act path
  where
    path = dir </> "f"

-- | The act on a path that takes a file for its directory.
belowFile ::
    (WrFileSystem :> es) => (FilePath -> Eff es a) -> FilePath -> Eff es a
belowFile act = atFile (act . (</> "g"))

-- | Whether the act throws an 'IOException'; which kind differs by system.
refused :: Eff es a -> Eff es Bool
refused = fmap isLeft . try @IOException

-- | The effects run on the real disk.
onDisk :: Eff '[WrFileSystem, RoFileSystem, IOE] a -> IO a
onDisk = runEff . runFileSystemIO
