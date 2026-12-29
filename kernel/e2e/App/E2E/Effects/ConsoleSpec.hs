module App.E2E.Effects.ConsoleSpec (spec) where

import Control.Exception (bracket)
import Effectful (runEff)
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Shared.Effects.Console (StdoutKind (..), out, stdoutKind)
import Shared.Effects.Impl.Console (runConsoleIO)
import System.Directory (getFileSize)
import System.IO (
    BufferMode (BlockBuffering),
    Handle,
    hClose,
    hSetBuffering,
    stdout,
 )
import System.IO.Temp (withSystemTempFile)
import System.Process (createPipe)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Shared.Effects.Console" $ do
    it "has the text out before it goes on, as the process may be killed next" $
        withSystemTempFile "stdout" $ \path file -> do
            -- As the runtime buffers a stdout that is no terminal.
            hSetBuffering file (BlockBuffering Nothing)

            written <- stdoutTo file $ do
                runEff (runConsoleIO (out "closed r1\n"))
                getFileSize path

            written `shouldBe` 10

    it "tells a stdout that is a pipe from one that is a file" $ do
        piped <-
            bracket createPipe (\(from, to) -> hClose from *> hClose to) (kindTo . snd)
        filed <- withSystemTempFile "stdout" (const kindTo)

        (piped, filed) `shouldBe` (Fifo, NotFifo)
  where
    kindTo to = stdoutTo to (runEff (runConsoleIO stdoutKind))

{- | The action's result, this process's stdout being that file until it is
done. Only for the serial e2e suite: an item or a report line running beside it
would write to the file too.
-}
stdoutTo :: Handle -> IO a -> IO a
stdoutTo file act =
    bracket (hDuplicate stdout) restored (const (hDuplicateTo file stdout *> act))
  where
    restored saved = hDuplicateTo saved stdout *> hClose saved
