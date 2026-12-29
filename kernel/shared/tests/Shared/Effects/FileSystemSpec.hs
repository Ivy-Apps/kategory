module Shared.Effects.FileSystemSpec (spec) where

import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (try)
import Data.List (sort)
import Effectful (Eff, IOE, liftIO, runEff)
import Shared.Effects.FileSystem (
    RoFileSystem,
    WrFileSystem,
    createDirectory,
    exists,
    inDirectory,
    listDirectory,
    readBytes,
    readText,
    removeFile,
    writeText,
    writeTextAtomic,
 )
import Shared.Effects.Impl.FileSystem (
    keepDescriptors,
    procHere,
    runFileSystemIO,
 )
import Shared.Testlib.Concurrently (bothAtOnce)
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
spec = describe "Shared.Effects.FileSystem" $ around (withSystemTempDirectory "state-fs") $ do
    it "writes a file's text and reads it back" $ \dir -> do
        let file = dir </> "pointer"

        text <-
            onDisk $ writeText file "/notes ünïcode\n" >> readText file

        text `shouldBe` Just "/notes ünïcode\n"

    it "reads no text of an absent file" $ \dir ->
        onDisk (readText (dir </> "absent")) `shouldReturn` Nothing

    it "throws on the bytes of an absent file" $ \dir -> do
        read' <- try (onDisk $ readBytes (dir </> "absent"))

        either isDoesNotExistError (const False) read' `shouldBe` True

    it "creates a directory and its missing parents" $ \dir -> do
        let deep = dir </> "a" </> "b"

        onDisk $
            createDirectory deep >> createDirectory deep >> writeText (deep </> "f") "x"

        onDisk (readText (deep </> "f")) `shouldReturn` Just "x"

    it "replaces a file's text whole, leaving no temp file beside it" $ \dir -> do
        let file = dir </> "binding"

        text <-
            onDisk $
                writeText file "old" >> writeTextAtomic file "run ünïcode\n" >> readText file

        text `shouldBe` Just "run ünïcode\n"
        Directory.listDirectory dir `shouldReturn` ["binding"]

    it "removes a file, and one already absent" $ \dir -> do
        let file = dir </> "stash"

        onDisk $
            writeText file "x" >> removeFile file >> removeFile file

        Directory.listDirectory dir `shouldReturn` []

    it "lists a directory's names, and none of an absent one" $ \dir -> do
        names <-
            onDisk $
                createDirectory (dir </> "s1")
                    >> writeText (dir </> "main") "x"
                    >> listDirectory dir
        absent <- onDisk $ listDirectory (dir </> "absent")

        (sort names, absent) `shouldBe` (["main", "s1"], [])

    it "resolves relative paths against the directory it runs in" $ \dir -> do
        onDisk $ createDirectory (dir </> "work")

        text <-
            onDisk . inDirectory (dir </> "work") $
                writeText "f" "x" >> readText (dir </> "work" </> "f")

        text `shouldBe` Just "x"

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

-- | The effects run on the real disk.
onDisk :: Eff '[WrFileSystem, RoFileSystem, IOE] a -> IO a
onDisk = runEff . runFileSystemIO
