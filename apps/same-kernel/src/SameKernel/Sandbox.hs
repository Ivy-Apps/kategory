{- | The one place a kernel runs. A case sees no network, no host path but
@/nix/store@, a fixed clock and fixed random bytes, so two equal kernels give
equal output.
-}
module SameKernel.Sandbox (
    Case (..),
    Start (..),
    Stored (..),
    Kernel (..),
    Ran (..),
    NoAnswer (..),
    withRan,
    inPrivateMemory,
    bindingsLeft,
    storeIn,
    noSession,
    fixtureWorktree,
) where

import Control.Concurrent.Async (wait, withAsyncBound)
import Control.Monad (void)
import Data.Aeson (decodeStrict)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, defaultTimeLocale, formatTime)
import SameKernel.Fixture (Fixture (..), Tools (..))
import SameKernel.Moment (SessionId (..))
import System.Directory (
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    listDirectory,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    callProcess,
    proc,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)

-- | One command, and all that can change what it does beside the kernel.
data Case = Case
    { name :: Text
    -- ^ Printed in public: a kind of event or a number, never a run id.
    , start :: Start
    , clock :: UTCTime
    -- ^ The command's time, to the second. It stands still.
    , argv :: NonEmpty String
    -- ^ Its program is looked up as in a session: @state@, @state-hook@.
    , stdin :: ByteString
    , stubs :: [FilePath]
    {- ^ Files the command reads, by their absolute path in the sandbox. Each
    holds the same short text.
    -}
    }

-- | The home a command starts from.
data Start
    = -- | No store yet. The repository is at 'fixtureWorktree'.
      EmptyHome
    | StoreFile Stored

data Stored = Stored
    { database :: FilePath
    {- ^ A store that is whole in this one file: no @-wal@ beside it. The
    command gets a copy.
    -}
    , worktree :: FilePath
    -- ^ Where the run expects its repository, and the command's directory.
    , session :: SessionId
    , bindings :: Map FilePath ByteString
    -- ^ The session's binding files, by file name.
    }

-- | The folder nix gives for @state@: its wrappers are in @bin@.
newtype Kernel = Kernel FilePath

data Ran = Ran
    { exit :: Int
    , stdout :: ByteString
    , stderr :: ByteString
    , home :: FilePath
    -- ^ What the command left: its store ('storeIn') and @state/bindings/@.
    }

-- | Why a case says nothing about its kernel.
data NoAnswer
    = -- | bubblewrap's own words. They can hold a path.
      NotStarted ByteString
    | TimedOut
    deriving stock (Eq, Show)

-- | Where a command keeps its store, from its home.
storeIn :: FilePath -> FilePath
storeIn = (</> "state/kernel-v2.db")

-- | The session of a command that needs one of no meaning.
noSession :: SessionId
noSession = SessionId "00000000-0000-4000-8000-000000000001"

-- | Where the repository is for a command that works on no run.
fixtureWorktree :: FilePath
fixtureWorktree = "/repo"

{- | Runs a case on its own copy of its start, for at most the given time. The
copy is gone when the last argument returns, so read 'home' inside it.
-}
withRan ::
    NominalDiffTime ->
    Fixture ->
    Kernel ->
    Case ->
    (Ran -> IO a) ->
    IO (Either NoAnswer a)
withRan limit fixture kernel this use =
    withSystemTempDirectory "same-kernel" $ \scratch -> do
        let home = scratch </> "home"
        layOut fixture this.start scratch
        ByteString.writeFile (scratch </> "stdin") this.stdin
        ended <-
            timeout (truncate (limit * 1_000_000)) $
                bubblewrap
                    fixture.tools
                    scratch
                    "<\"$0/stdin\" >\"$0/stdout\" 2>\"$0/stderr\""
                    (boxed fixture kernel this scratch)
        case ended of
            Nothing -> pure (Left TimedOut)
            Just code -> do
                stdout <- ByteString.readFile (scratch </> "stdout")
                stderr <- ByteString.readFile (scratch </> "stderr")
                case code of
                    Nothing -> pure (Left (NotStarted stderr))
                    Just exit -> Right <$> use Ran {exit, stdout, stderr, home}

{- | Runs a program of this machine in a mount of its own: @/dev/shm@ is empty,
no other user's, and the temporary folder. It goes with the program, however
that ends. Gives the exit code, or nothing when bubblewrap did not start.
-}
inPrivateMemory :: Tools -> [String] -> IO (Maybe Int)
inPrivateMemory tools program =
    withSystemTempDirectory "same-kernel" $ \folder ->
        bubblewrap tools folder "" $
            concat
                [ ["--dev-bind", "/", "/", "--perms", "0700", "--tmpfs", "/dev/shm"]
                , ["--unshare-pid", "--proc", "/proc", "--die-with-parent"]
                , ["--setenv", "TMPDIR", "/dev/shm"]
                , ["--setenv", "SQLITE_TMPDIR", "/dev/shm"]
                , program
                ]

-- | The binding files of all sessions in a home, by their path below it.
bindingsLeft :: FilePath -> IO (Map FilePath ByteString)
bindingsLeft home = do
    -- A command that starts from no store may bind nothing.
    some <- doesDirectoryExist (home </> "state/bindings")
    if some then below "state/bindings" else pure Map.empty
  where
    below path = do
        isFolder <- doesDirectoryExist (home </> path)
        if isFolder
            then foldMap (below . (path </>)) =<< listDirectory (home </> path)
            else Map.singleton path <$> ByteString.readFile (home </> path)

-- | Makes @home@ and @repo@ in the scratch folder.
layOut :: Fixture -> Start -> FilePath -> IO ()
layOut Fixture {tools = Tools tools, folder} start scratch = do
    createDirectoryIfMissing True state
    callProcess
        (tools </> "bin/cp")
        ["-a", folder </> "repo", scratch </> "repo"]
    case start of
        EmptyHome -> pure ()
        StoreFile stored -> do
            let SessionId session = stored.session
                bound = state </> "bindings" </> Text.unpack session
            copyFile stored.database (storeIn (scratch </> "home"))
            createDirectoryIfMissing True bound
            for_ (Map.toList stored.bindings) $ \(file, text) ->
                ByteString.writeFile (bound </> file) text
  where
    state = scratch </> "home/state"

{- | Runs bubblewrap with these arguments. Gives the command's exit code, or
nothing when it did not run. A shell opens the streams, by redirections in which
@$0@ is the given folder: process hands on no other descriptor than the first
three, and the status needs one. On an OS thread of its own: @--die-with-parent@
kills when the thread that started bubblewrap ends, and GHC ends a spare one at
any time.
-}
bubblewrap :: Tools -> FilePath -> String -> [String] -> IO (Maybe Int)
bubblewrap (Tools tools) folder redirections arguments = do
    withAsyncBound
        ( withCreateProcess
            (proc (tools </> "bin/bash") shell)
            (\_ _ _ running -> void (waitForProcess running))
        )
        wait
    exitCode <$> ByteString.readFile (folder </> "status")
  where
    shell =
        ["-c", "exec \"$@\" 3>\"$0/status\" " <> redirections, folder]
            <> [tools </> "bin/bwrap", "--json-status-fd", "3"]
            <> arguments

{- | The command's exit code. bubblewrap exits 1 on its own failures too: only
its @exit-code@ line says that the command ran.
-}
exitCode :: ByteString -> Maybe Int
exitCode = listToMaybe . mapMaybe code . Char8.lines
  where
    code line = Map.lookup ("exit-code" :: Text) =<< decodeStrict line

-- | The sandbox around the command, as bubblewrap's arguments.
boxed :: Fixture -> Kernel -> Case -> FilePath -> [String]
boxed fixture (Kernel kernel) this scratch =
    concat
        [ ["--unshare-all", "--die-with-parent", "--new-session", "--clearenv"]
        , ["--proc", "/proc", "--dev", "/dev", "--tmpfs", "/tmp"]
        , -- Not all of /nix: the socket of the Nix daemon is in it.
          readOnly "/nix/store" "/nix/store"
        , readOnly (given "random") "/dev/urandom"
        , ["--symlink", tools </> "bin/bash", "/bin/sh"]
        , -- One path for every kernel: a program can print its own.
          readOnly (kernel </> "bin") "/kernel"
        , readOnly (given "bin") "/fake"
        , readOnly (given "origin.git") "/origin.git"
        , ["--bind", scratch </> "home", "/st"]
        , ["--bind", scratch </> "repo", worktree, "--chdir", worktree]
        , foldMap (readOnly (given "stub")) this.stubs
        , foldMap (\(key, value) -> ["--setenv", key, value]) environment
        , NonEmpty.toList this.argv
        ]
  where
    Tools tools = fixture.tools
    given = (fixture.folder </>)
    readOnly from to = ["--ro-bind", from, to]
    (worktree, SessionId session) = case this.start of
        EmptyHome -> (fixtureWorktree, noSession)
        StoreFile stored -> (stored.worktree, stored.session)
    environment =
        [ ("HOME", "/st")
        , ("XDG_STATE_HOME", "/st")
        , ("PATH", "/fake:/kernel:" <> tools </> "bin")
        , ("LANG", "C.UTF-8")
        , ("TZ", "UTC")
        , ("LD_PRELOAD", tools </> "lib/libfaketime.so.1")
        , ("FAKETIME", formatTime defaultTimeLocale "%F %T" this.clock)
        , -- GHC's timers wait on the monotonic clock.
          ("FAKETIME_DONT_FAKE_MONOTONIC", "1")
        ]
            -- A hook reads its session on stdin.
            <> [ ("STATE_SESSION", Text.unpack session)
               | NonEmpty.head this.argv /= "state-hook"
               ]
