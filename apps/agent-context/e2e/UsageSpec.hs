-- | The built @agent-context@ called wrongly.
module UsageSpec (spec) where

import Data.Foldable (for_)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose)
import System.Process (
    CreateProcess (std_err, std_out),
    StdStream (UseHandle),
    createPipe,
    proc,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import Testlib (agentContext, binary, withFiles)

spec :: Spec
spec = describe "agent-context" $ do
    it "exits 2 on a usage error, printing nothing on stdout" $ do
        results <- withFiles $ \dir -> do
            -- So that only the missing capture is at fault.
            writeFile (dir </> "expected.json") "{\"notCaptured\": {}, \"deviations\": {}}"
            traverse
                agentContext
                [ []
                , ["nope"]
                , ["--nope"]
                , ["split", dir </> "manifest.json", dir </> "expected.json"]
                ]
        [(code, out) | (code, out, _) <- results]
            `shouldBe` replicate 4 (ExitFailure 2, "")

    for_
        [ ("a lock that cannot be written out", \dir -> ["lock", dir </> "manifest.json"])
        , ("a help text that cannot be written out", const ["--help"])
        , ("a file that is not there", \dir -> ["lock", dir </> "gone.json"])
        , ("a usage error", const ["nope"])
        ]
        $ \(what, args) ->
            it ("exits 2 on " <> what <> ", with no one to read the reason") $
                withFiles (unread . args) `shouldReturn` ExitFailure 2

    for_
        [ ("stdout", ">&-", "manifest.json")
        , ("stderr", "2>&-", "gone.json")
        , ("both", ">&- 2>&-", "manifest.json")
        ]
        $ \(what, closing, file) ->
            it ("exits 2, and does not hang, with " <> what <> " closed") $ do
                bin <- binary
                code <- withFiles $ \dir ->
                    timeout 10_000_000 $
                        withCreateProcess
                            (proc "sh" ["-c", "exec \"$0\" \"$@\" " <> closing, bin, "lock", dir </> file])
                            (\_ _ _ process -> waitForProcess process)
                code `shouldBe` Just (ExitFailure 2)

-- | The exit code when stdout and stderr are a pipe nobody reads.
unread :: [String] -> IO ExitCode
unread args = do
    bin <- binary
    (readEnd, writeEnd) <- createPipe
    hClose readEnd
    withCreateProcess
        (proc bin args) {std_out = UseHandle writeEnd, std_err = UseHandle writeEnd}
        (\_ _ _ process -> waitForProcess process)
