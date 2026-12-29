-- | The whole command, on a store of the real @state@.
module CompareSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isDigit)
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf)
import Database.SQLite.Simple (
    Only (..),
    execute,
    execute_,
    query_,
    withConnection,
 )
import Harness (makeStore, theKernel, withFixture)
import SameKernel.Sandbox
import System.Directory
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process
import System.Timeout (timeout)
import Test.Hspec (
    Spec,
    around,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldNotContain,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "same-kernel" . around withHome $ do
    it "says same for a kernel and itself, and no text of the store" $ \home -> do
        Kernel kernel <- theKernel

        (exit, out, err) <- sameKernel home [kernel, kernel]

        (exit, takeWhile (/= ':') out) `shouldBe` (ExitSuccess, "same")
        out `shouldSatisfy` isInfixOf "1 of 1 write commands wrote their event"
        (out <> err) `shouldNotContain` secret

    it "names each case whose output has another word" $ \home -> do
        Kernel kernel <- theKernel
        faulty <-
            planted
                home
                "case \"${0##*/} $1 $2\" in \
                \state-hook*|*' show '*|*' brief '*|*' init --notes'|*' report runs') echo word;; esac"

        (exit, out, _) <- sameKernel home [kernel, faulty]

        exit `shouldBe` ExitFailure 1
        [ name
          | name <-
                [ "refold"
                , "empty home / init-engineer"
                , "newest run 1 / show"
                , "newest run 1 / brief-engineer"
                , "newest run 1 / hook-resume"
                , "before fuel.set / brief-engineer"
                , "before fuel.set / hook-resume"
                ]
          , ("different: " <> name <> ": stdout") `notElem` lines out
          ]
            `shouldBe` []
        out `shouldNotContain` "/ next:"

    it "names what it left out, and the write commands that wrote nothing" $ \home -> do
        logMore home
        idle <- planted home "[ \"$2\" != fuel.set ] || exit 0"

        (exit, out, _) <- sameKernel home [idle, idle]

        exit `shouldBe` ExitSuccess
        out `shouldSatisfy` isInfixOf ", 0 of 1 write commands wrote their event"
        drop 1 (lines out)
            `shouldBe` [ "write commands that wrote nothing: before fuel.set / write"
                       , "runs left out, the base kernel has no state for them: 1"
                       , "kinds of event not written again: instructed, started, unheard_of"
                       , "kinds of event whose payload lacks a word: gone"
                       , "moments the base kernel has no state for: before voided"
                       ]

    it "names the case that wrote another row, and shows it on request" $ \home -> do
        Kernel kernel <- theKernel
        faulty <-
            planted home "[ \"$2\" != fuel.set ] || set -- record fuel.set Balanced"

        (exit, out, _) <- sameKernel home [kernel, faulty]
        (_, one, _) <-
            sameKernel home ["--show", "before fuel.set / write", kernel, faulty]

        exit `shouldBe` ExitFailure 1
        [ line | line <- lines out, "different: before fuel.set / write" `isPrefixOf` line
          ]
            `shouldSatisfy` any (isInfixOf "table events")
        out `shouldNotContain` "balanced"
        one `shouldSatisfy` isInfixOf "balanced"

    it "gives no verdict without two kernels, a store or a kernel that starts" $ \home -> do
        Kernel kernel <- theKernel
        createDirectory (home </> "empty")

        (words', _, _) <- sameKernel home [kernel]
        (store, _, _) <- sameKernel (home </> "empty") [kernel, kernel]
        (missing, _, _) <- sameKernel home [kernel, home </> "empty"]

        [words', store, missing] `shouldBe` replicate 3 (ExitFailure 2)

    it "leaves no process and no copy when it is killed" $ \home -> do
        let hang = ["sh", "-c", "sleep 60; :", home]
            temporary = home </> "tmp"
        createDirectory temporary
        hanging <-
            planted
                home
                ("[ \"$1\" != show ] || exec " <> showCommandForUser "sh" (drop 1 hang))
        run <- command home [hanging, hanging]
        withCreateProcess
            (withVariable "TMPDIR" temporary run) {std_err = CreatePipe, std_out = NoStream}
            $ \_ _ _ process -> do
                within20s "a case runs" (elem hang <$> processes)
                Just pid <- getPid process
                callProcess "kill" ["-KILL", show pid]
                -- Each names the home: as a kernel's path, or in the hang.
                within20s "no process is left" $
                    not . any (any (home `isInfixOf`)) <$> processes

        shared <- listDirectory "/dev/shm"
        filter ("same-kernel" `isPrefixOf`) shared `shouldBe` []
        -- The outer sandbox's exit code goes there, and no copy.
        left <- traverse (listDirectory . (temporary </>)) =<< listDirectory temporary
        left `shouldBe` [["status"]]

sameKernel :: FilePath -> [String] -> IO (ExitCode, String, String)
sameKernel home arguments = do
    run <- command home arguments
    readCreateProcessWithExitCode run ""

command :: FilePath -> [String] -> IO CreateProcess
command home arguments = do
    program <- getEnv "SAME_KERNEL_BIN"
    inherited <- getEnvironment
    pure . withVariable "XDG_STATE_HOME" home $
        (proc program arguments) {env = Just inherited}

withVariable :: String -> String -> CreateProcess -> CreateProcess
withVariable name value run =
    run {env = ((name, value) :) . filter ((/= name) . fst) <$> run.env}

-- | The words of each process of this machine.
processes :: IO [[String]]
processes =
    listDirectory "/proc" >>= traverse wordsOf . filter (all isDigit)
  where
    -- A process can end while we look.
    wordsOf pid =
        either
            (\(_ :: IOException) -> [])
            (map Char8.unpack . Char8.split '\0' . Char8.dropWhileEnd (== '\0'))
            <$> try (Char8.readFile ("/proc" </> pid </> "cmdline"))

within20s :: String -> IO Bool -> IO ()
within20s what holds =
    timeout 20_000_000 look
        >>= maybe (expectationFailure ("not in time: " <> what)) pure
  where
    look =
        holds >>= \case
            True -> pure ()
            False -> threadDelay 50_000 *> look

-- | The real kernel, each program behind a script that runs this line first.
planted :: FilePath -> String -> IO FilePath
planted home line = do
    Kernel kernel <- theKernel
    let bin = home </> "planted/bin"
    createDirectoryIfMissing True bin
    for_ ["state", "state-hook"] $ \program -> do
        writeFile (bin </> program) $
            "#!/bin/sh\n" <> line <> "\nexec " <> kernel
                </> "bin"
                </> program <> " \"$@\"\n"
        setPermissions (bin </> program) . setOwnerExecutable True
            =<< getPermissions (bin </> program)
    pure (takeDirectory bin)

{- | Adds to the run an event whose payload names no command, voided by the
next one: between the two the kernel has no state for it. And adds a run it
has none for at all.
-}
logMore :: FilePath -> IO ()
logMore home = withConnection (storeIn home) $ \db -> do
    run <-
        query_ db "select id from runs" >>= \case
            [Only run] -> pure run
            _ -> fail "expected one run"
    execute_
        db
        "insert into runs select 'other', null, flow, notes_dir, created_at from runs"
    for_ (rows run) . execute db $
        "insert into events (run_id, seq, schema_version, type, time, data) \
        \values (?, ?, 1, ?, '2026-01-02T03:04:06.000Z', ?)"
  where
    rows :: String -> [(String, Int, String, String)]
    rows run =
        [
            ( run
            , 4
            , "gone"
            , "{\"child\":\"c1\",\"kind\":\"handed_over\",\"handover\":\"context\"}"
            )
        , (run, 5, "voided", "{\"seq\":4,\"reason\":\"x\"}")
        , ("other", 1, "unheard_of", "{}")
        ]

secret :: String
secret = "zebra"

-- | A state home whose store holds one run.
withHome :: (FilePath -> IO ()) -> IO ()
withHome use = withFixture $ \fixture ->
    withSystemTempDirectory "home" $ \home -> do
        createDirectory (home </> "state")
        makeStore fixture secret (storeIn home)
        use home
