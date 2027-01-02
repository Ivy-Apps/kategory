{- | The effects of @claude-kategory-relay@. What to do next, and what an answer
means, is decided in "Processes.Relay.Api".

@--data FILE RUN RESTART PROMPT@: opens the next agent of the run in a new tab.
Run by the old agent, in the run's folder.

@--data FILE inside@: whether it could, by its exit code alone.

@tab FILE TICKET@: what that tab runs. It starts the agent, and ends the old one
once the new one has the run.

FILE is the backend's data file. The exit codes: 'endingExit', 'insideExit', and
for a tab its agent's own. 2 for bad arguments and for a crash.
-}
module App.Relay.Shell (runRelay) where

import Control.Concurrent.Async (
    concurrently,
    mapConcurrently,
    wait,
    waitCatch,
    waitEitherCatch,
    withAsync,
 )
import Control.Exception (
    IOException,
    SomeException,
    bracket,
    fromException,
    onException,
    throwIO,
    try,
    tryJust,
 )
import Control.Monad (guard, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isRight)
import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TextIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import GHC.IO.Exception (ioe_errno)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hTryLock)
import Network.Socket (
    Family (AF_UNIX),
    SockAddr (SockAddrUnix),
    Socket,
    SocketType (Stream),
    close,
    connect,
    defaultProtocol,
    socket,
 )
import Network.Socket.ByteString (recv, sendAll)
import Numeric.Natural (Natural)
import Processes.Relay.Api
import Shared.Effects.Impl.Clock (sleepIO)
import Shared.Effects.Impl.Console (useUtf8)
import Shared.Effects.Impl.PrivateDirectory (createPrivateDirectory)
import Shared.Stored.Artifact (AbsPath, absPath, absPathText, pathText)
import Shared.Stored.Id (RunId, parseRunId, runIdText)
import Shared.Stored.Words (parsePositive, tshow)
import System.Directory (XdgDirectory (XdgState), getXdgDirectory)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), exitSuccess, exitWith)
import System.FilePath (takeBaseName, takeDirectory, (</>))
import System.IO (IOMode (ReadWriteMode), hClose, openFile, stderr)
import System.IO.Error (isDoesNotExistError)
import System.Info (os)
import System.Posix.Directory (changeWorkingDirectory)
import System.Posix.Directory.ByteString (getWorkingDirectory)
import System.Posix.Env.ByteString (getArgs, getEnvironment, setEnvironment)
import System.Posix.Files (
    getSymbolicLinkStatus,
    ownerReadMode,
    ownerWriteMode,
    removeLink,
    rename,
    unionFileModes,
 )
import System.Posix.IO (
    OpenFileFlags (..),
    OpenMode (ReadWrite, WriteOnly),
    defaultFileFlags,
    fdToHandle,
    openFd,
 )
import System.Posix.Process (getProcessID)
import System.Posix.Signals (
    Handler (Catch),
    installHandler,
    keyboardSignal,
    keyboardStop,
    sigINT,
    sigTERM,
    signalProcess,
 )
import System.Posix.Types (CPid (..))
import System.Process (
    CreateProcess (..),
    StdStream (..),
    proc,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)

{- | A crash prints one fixed line, as an exception's own text could hold a
value. An 'ExitCode' is an exception too, and is no crash.
-}
runRelay :: IO ()
runRelay =
    try @SomeException (useUtf8 *> dispatch) >>= \case
        Right () -> pure ()
        Left failure -> case fromException @ExitCode failure of
            Just code -> throwIO code
            Nothing -> refuse crashText

dispatch :: IO ()
dispatch = do
    arguments <- getArgs
    case traverse utf8Text arguments of
        Just ["--data", file, "inside"] -> tellInside =<< backendIn file
        Just ["--data", file, run, restart, prompt]
            | Just dataFile <- absPath (Text.unpack file)
            , Just runId <- parseRunId run
            , Just number <- parsePositive restart -> do
                backend <- backendIn file
                openNext dataFile backend runId number prompt
        Just ["tab", file, ticket]
            | Just path <- absPath (Text.unpack ticket)
            , Just name <- parseLaunchName (Text.pack (takeBaseName (absPathText path))) -> do
                backend <- backendIn file
                runTab backend.limits (filesOf (takeDirectory (absPathText path)) name)
        _ -> refuse usage
  where
    usage =
        "usage: claude-kategory-relay --data <file> (<run> <restart> <prompt> | inside)"

backendIn :: Text -> IO Backend
backendIn file =
    maybe (refuse "the relay's data file cannot be read") pure . readBackend
        =<< ByteString.readFile (Text.unpack file)

refuse :: Text -> IO a
refuse why = printError why *> exitNumber 2

{- | An error nobody can be told of is passed over: the exit code still tells, and
an exception here would change it to 1.
-}
printError :: Text -> IO ()
printError = void . try @IOException . TextIO.hPutStrLn stderr

exitNumber :: Int -> IO a
exitNumber = \case
    0 -> exitSuccess
    n -> exitWith (ExitFailure n)

numberOf :: ExitCode -> Int
numberOf = \case
    ExitSuccess -> 0
    ExitFailure n -> n

-- The files of one launch.

data Files = Files {ticket, taken, lock, log :: FilePath}

filesOf :: FilePath -> LaunchName -> Files
filesOf folder name =
    Files
        { ticket = folder </> ticketFile name
        , taken = folder </> takenFile name
        , lock = folder </> lockFile name
        , log = folder </> logFile name
        }

{- | One line, which holds no value from outside. A log that cannot be written is
passed over: a full disk must not end the agent beside the wait.
-}
note :: Files -> Text -> IO ()
note files line = do
    now <- formatTime defaultTimeLocale "%FT%TZ" <$> getCurrentTime
    void . try @IOException . ByteString.appendFile files.log . encodeUtf8 $
        Text.pack now <> " " <> line <> "\n"

-- | O_EXCL: it never writes over a ticket. False when it is not there whole.
writeTicket :: FilePath -> ByteString -> IO Bool
writeTicket path bytes =
    fmap isRight . try @IOException $
        bracket
            (fdToHandle =<< openFd path WriteOnly ownFile {exclusive = True})
            hClose
            (`ByteString.hPut` bytes)

{- | Runs the rest with the lock, or with False when another process has it. The
system releases it when this process ends, however it does.
-}
withLock :: FilePath -> (Bool -> IO a) -> IO a
withLock path act =
    bracket (fdToHandle =<< openFd path ReadWrite ownFile) hClose $ \file ->
        act =<< hTryLock file ExclusiveLock

-- | Closed in each child: one that outlives the relay would keep the lock.
ownFile :: OpenFileFlags
ownFile =
    defaultFileFlags
        { creat = Just (unionFileModes ownerReadMode ownerWriteMode)
        , cloexec = True
        }

deleteTicket :: Files -> IO ()
deleteTicket files = void (found (removeLink files.ticket))

look :: FilePath -> IO Found
look = found . getSymbolicLinkStatus

found :: IO a -> IO Found
found call =
    try call >>= \case
        Right _ -> pure There
        Left failure
            | isDoesNotExistError failure -> pure Absent
            | otherwise -> pure Unsure

-- The old side.

-- | What the old side reads once, before it does anything.
data Old = Old
    { environment :: RawEnvironment
    , places :: [Place]
    -- ^ One for each app whose variables are there.
    , above :: [Process]
    }

readOld :: IO Old
readOld = do
    environment <- getEnvironment
    own <- pidOf . fromIntegral <$> getProcessID
    above <- foldMap (ancestors observe) own
    pure
        Old
            { environment
            , places = mapMaybe (`placeOf` environment) [minBound ..]
            , above
            }

tellInside :: Backend -> IO ()
tellInside backend = do
    old <- readOld
    answer <- askInside (secondsOf backend.limits).answer old
    case answer of
        Unknown doubt -> printError (doubtText doubt)
        Inside _ -> pure ()
        Outside -> pure ()
    exitNumber (insideExit answer)

-- | Both apps at once: 'limitsOf' has room for one answer here.
askInside :: Natural -> Old -> IO (Inside Place)
askInside seconds old = nearest old.above <$> mapConcurrently withRoot old.places
  where
    withRoot place =
        (place,) <$> askAt seconds place (\host -> host.rootPid place.pane)

openNext :: AbsPath -> Backend -> RunId -> Natural -> Text -> IO ()
openNext dataFile backend run restart prompt = case launchName run restart of
    Nothing -> finish (NoAgent RunUnfit)
    Just name -> do
        folder <- getXdgDirectory XdgState "claude-kategory-relay"
        createPrivateDirectory folder
        let files = filesOf folder name
        program <- maybe (refuse crashText) pure . absPath =<< getExecutablePath
        old <- readOld
        let sent = carried backend.drops old.environment
            order =
                Order
                    { run
                    , environment = sent.kept
                    , agent = agentCommand backend old.environment prompt
                    , tabCommand =
                        Command
                            { program
                            , arguments = ["tab", pathText dataFile, Text.pack files.ticket]
                            }
                    }
        unless (null sent.leftOut) . note files $
            "variables left out, as they are not UTF-8: " <> Text.unwords sent.leftOut
        ending <-
            runLaunch
                OldSide {backend, files, old, name, environment = sent.kept, prompt}
                (launch order)
        note files (endingLogText ending)
        finish ending
  where
    finish ending = do
        say ending (Text.stripEnd (endingText prompt ending))
        exitNumber (endingExit ending)
    say = \case
        Started _ -> TextIO.putStrLn
        AlreadyStarted -> printError
        NoAgent _ -> printError
        StateRefused _ -> printError
        MayHaveStarted -> printError

data OldSide = OldSide
    { backend :: Backend
    , files :: Files
    , old :: Old
    , name :: LaunchName
    , environment :: Map Name Text
    -- ^ The next agent's.
    , prompt :: Text
    }

runLaunch :: OldSide -> LaunchAction -> IO Ending
runLaunch side = go
  where
    go = \case
        TakeLock next -> withLock side.files.lock (go . next)
        FindRunFolder next -> go . next . utf8Path =<< getWorkingDirectory
        FindOld next ->
            go . next $
                oldAgent side.backend.pidVariable side.old.environment side.old.above
        AskInside next -> go . next =<< askInside (secondsOf side.backend.limits).answer side.old
        AskWorkspace place next -> go . next =<< ask place (\host -> host.workspace place.pane)
        CheckLogin next -> go . next =<< loggedIn side.backend side.environment
        RemoveTicket next -> deleteTicket side.files *> go next
        FindTicket next -> go . next =<< look side.files.ticket
        FindTaken next -> go . next =<< look side.files.taken
        AskState next -> go . next =<< askState side.name
        Trust folder next -> go . next =<< trusts side.backend.trust folder (resumeText side.prompt)
        WriteTicket ticket next ->
            go . next =<< writeTicket side.files.ticket (ticketBytes ticket)
        OpenTab place tab' next -> go . next =<< ask place (\host -> host.openTab tab')
        AwaitTaken next -> do
            pollUntil
                (secondsOf side.backend.limits).open
                ((== Absent) <$> look side.files.ticket)
            go next
        End ending -> pure ending
    ask :: Place -> (Host -> Request a) -> IO (Answer a)
    ask place requestTo = do
        answer <- askAt (secondsOf side.backend.limits).answer place requestTo
        case answer of
            Unclear report -> note side.files (reportText report)
            Refused code -> note side.files (doubtText (RefusedWith code))
            Clear _ -> pure ()
            Gone -> pure ()
        pure answer

-- | In the next agent's exact environment, not the old one's.
loggedIn :: Backend -> Map Name Text -> IO Check
loggedIn backend environment = do
    check <- apart (commandProcess backend.command {arguments = arguments})
    passes check {env = Just (map variable (Map.toList environment))}
  where
    variable (name, value) = (Text.unpack (nameText name), Text.unpack value)
    arguments = backend.command.arguments <> foldMap pure backend.login

-- | Its errors tell the user why not, and the fix.
trusts :: AbsPath -> AbsPath -> Text -> IO Check
trusts program folder next = do
    check <-
        apart (commandProcess Command {program, arguments = [pathText folder, next]})
    passes check {std_err = Inherit}

passes :: CreateProcess -> IO Check
passes check = maybe NoVerdict verdict <$> within childSeconds (runs check)
  where
    verdict = \case
        ExitSuccess -> Passed
        ExitFailure _ -> Failed

{- | In the old agent's own environment: @state@ knows by @STATE_SESSION@ who
hands over.
-}
askState :: LaunchName -> IO Asked
askState name =
    maybe NoAnswer (\(code, out, err) -> readAsked (numberOf code) out err)
        <$> within childSeconds (captured (stateProcess arguments))
  where
    arguments =
        ["successor", "--tmux-session", launchNameText name, "--platform", Text.pack os]

-- The tab.

runTab :: Limits -> Files -> IO ()
runTab limits files = do
    read' <- try @IOException (ByteString.readFile files.ticket)
    case either (const Nothing) readTicket read' of
        Nothing -> stop unreadableTicketText
        Just ticket -> go ticket (tab ticket)
  where
    go ticket = \case
        EnterFolder folder next -> go ticket . next =<< succeeds (changeWorkingDirectory (absPathText folder))
        DeleteTicket next -> deleteTicket files *> go ticket next
        -- No fsync: a power cut ends the host and both sides too.
        TakeTicket next -> go ticket . next =<< succeeds (rename files.ticket files.taken)
        StartAgent command sent waiting -> do
            setEnvironment . forAgent sent =<< getEnvironment
            code <-
                runAgent limits files ticket.run command waiting
                    `onException` note files "the tab crashed"
            exitWith code
        Stop why -> stop (notTakenText why)
    stop why = note files why *> exitNumber 1
    succeeds = fmap isRight . try @IOException

{- | The agent is a child in our own process group, so a closed tab's SIGHUP
reaches both. The terminal's keys reach both too: ours are caught, not ignored,
as a child inherits an ignored signal.
-}
runAgent :: Limits -> Files -> RunId -> Command -> Wait -> IO ExitCode
runAgent limits files run command waiting = do
    traverse_
        (\signal -> installHandler signal (Catch (pure ())) Nothing)
        [keyboardSignal, keyboardStop]
    withCreateProcess (commandProcess command) $ \_ _ _ agent ->
        withAsync (waitForProcess agent) $ \ending -> do
            withAsync (runWait limits files run waiting) (waitEitherCatch ending) >>= \case
                Left _ -> pure ()
                Right (Left _) -> failed
                Right (Right end) ->
                    withAsync (runEnd limits files end) waitCatch
                        >>= either (const failed) (note files . outcomeText)
            wait ending
  where
    failed = note files "the wait for the old agent's end failed: it may still run"

runWait :: Limits -> Files -> RunId -> Wait -> IO EndOld
runWait limits files run = go
  where
    go = \case
        AwaitBound next -> go . next =<< await "bound" (secondsOf limits).poll
        Sleep seconds next -> sleepIO (fromIntegral seconds) *> go next
        AwaitIdle next -> do
            noteFailure files "await idle" =<< await "idle" (secondsOf limits).idle
            go next
        Waited end -> pure end
    -- By its id, as the run may leave its folder, and the folder go, while this waits.
    await what seconds =
        stateExit "/" ["await", what, "--seconds", tshow seconds, "--run", runIdText run]

runEnd :: Limits -> Files -> EndOld -> IO Outcome
runEnd limits files = go
  where
    go = \case
        ReadFacts pid next -> go . next =<< observe pid
        Send signal pid next -> do
            let (name, number) = case signal of
                    Interrupt -> ("SIGINT", sigINT)
                    Terminate -> ("SIGTERM", sigTERM)
            note files ("the old agent gets " <> name)
            -- One that ended since we looked needs no signal.
            void . tryJust (guard . isDoesNotExistError) $
                signalProcess number (CPid (pidNumber pid))
            go next
        AwaitGone process next -> do
            pollUntil (secondsOf limits).end (gone process <$> observe process.pid)
            go next
        RecordEnded run next -> do
            noteFailure files "ended" =<< stateExit "/" ["ended", runIdText run]
            go next
        Finished outcome -> pure outcome

-- | Given the @state relay@ command and its exit code.
noteFailure :: Files -> Text -> Int -> IO ()
noteFailure files command code =
    when (code /= 0) . note files $
        "state relay " <> command <> " exited " <> tshow code

-- Processes.

commandProcess :: Command -> CreateProcess
commandProcess command =
    proc (absPathText command.program) (map Text.unpack command.arguments)

-- | The exit code of one @state relay@ command, run in this folder.
stateExit :: FilePath -> [Text] -> IO Int
stateExit folder arguments = do
    process <- apart (stateProcess arguments)
    numberOf <$> runs process {cwd = Just folder}

-- | The @state@ of the PATH: the one this session already works with.
stateProcess :: [Text] -> CreateProcess
stateProcess arguments = proc "state" (map Text.unpack ("relay" : arguments))

-- | It reads no key and draws nothing over the agent that has the terminal.
apart :: CreateProcess -> IO CreateProcess
apart process = do
    nothing <- openFile "/dev/null" ReadWriteMode
    pure
        process
            { std_in = UseHandle nothing
            , std_out = UseHandle nothing
            , std_err = UseHandle nothing
            }

runs :: CreateProcess -> IO ExitCode
runs process = withCreateProcess process $ \_ _ _ child -> waitForProcess child

-- | Its exit code, output and errors.
captured :: CreateProcess -> IO (ExitCode, ByteString, ByteString)
captured process = do
    quiet <- apart process
    withCreateProcess quiet {std_out = CreatePipe, std_err = CreatePipe} $ \_ out err child -> do
        (output, errors) <- concurrently (contents out) (contents err)
        code <- waitForProcess child
        pure (code, output, errors)
  where
    contents = foldMap ByteString.hGetContents

observe :: Pid -> IO Observed
observe pid
    | os == "darwin" =
        -- A @ps@ that cannot run says nothing of the process, not even that it is gone.
        either (const Unreadable) (\(code, out, err) -> readPs (numberOf code) out err)
            <$> try @IOException
                (captured (proc "/bin/ps" ps) {env = Just [("LC_ALL", "C"), ("TZ", "UTC")]})
    | otherwise =
        either unread readProcStat
            <$> try (ByteString.readFile ("/proc/" <> number <> "/stat"))
  where
    unread failure
        | isDoesNotExistError failure = NoProcess
        | otherwise = Unreadable
    number = show (pidNumber pid)
    ps = ["-o", "ppid=", "-o", "stat=", "-o", "lstart=", "-p", number]

-- The host's socket.

-- | The request is made for the place's own app, so no app gets the other's.
askAt :: Natural -> Place -> (Host -> Request a) -> IO (Answer a)
askAt seconds place requestTo =
    readReply host request
        <$> exchange seconds place.socket (requestLine host request)
  where
    host = hostOf place.app
    request = requestTo host

hostOf :: App -> Host
hostOf = \case
    TerminalApp -> herdr
    DesktopApp -> desktop

-- | One connection, and one limit over all of it: bytes that trickle in end too.
exchange :: Natural -> ByteString -> ByteString -> IO Reply
exchange seconds path line =
    fromMaybe (NoReply TimedOut)
        <$> within seconds (bracket (socket AF_UNIX Stream defaultProtocol) close talk)
  where
    talk connection =
        -- The library sends each Char as one byte, so this keeps the path's own.
        try (connect connection (SockAddrUnix (Char8.unpack path))) >>= \case
            Left failure -> pure (connectFailure (ioe_errno failure))
            Right () ->
                either broken id <$> try (sendAll connection line *> readLine connection)
    broken :: IOException -> Reply
    broken _ = NoReply Broken

readLine :: Socket -> IO Reply
readLine connection = go ""
  where
    go before = do
        chunk <- recv connection 65536
        let (end, rest) = Char8.break (== '\n') chunk
            line = before <> end
        case () of
            _
                | ByteString.length line > mostBytes -> pure (NoReply TooLong)
                | ByteString.null chunk || not (ByteString.null rest) -> pure (Line line)
                | otherwise -> go line
    mostBytes = 1024 * 1024

-- Time.

-- | Looks every fifth of a second, until it holds or the time is over.
pollUntil :: Natural -> IO Bool -> IO ()
pollUntil seconds holds = void (within seconds go)
  where
    go = holds >>= \done -> unless done (sleepIO 0.2 *> go)

within :: Natural -> IO a -> IO (Maybe a)
within seconds = timeout (fromIntegral seconds * 1000000)
