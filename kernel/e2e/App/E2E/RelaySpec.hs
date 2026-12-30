{- | @claude-kategory-relay@ as an old agent runs it: the real relay and the real
@state@, a small fake of each HERDR app's server, and shell scripts that stand in for
both agents. The test itself takes the run for the next agent, when a scenario
wants it taken.
-}
module App.E2E.RelaySpec (spec) where

import App.E2E.Drive (handedOverLaunchedApart)
import App.E2E.Harness (
    Ran (..),
    Repo (..),
    column,
    dumpOf,
    exporting,
    ranToFile,
    resumedBy,
    runOf,
    shPath,
    stateSpec,
    writeExecutable,
 )
import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar)
import Control.Exception (bracket, finally, mask_, tryJust)
import Control.Monad (forever, guard, unless, void)
import Data.Aeson (
    Value (Null, String),
    eitherDecodeStrict,
    encode,
    encodeFile,
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef)
import Data.List (find, isPrefixOf, isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import Network.Socket (
    Family (AF_UNIX),
    SockAddr (SockAddrUnix),
    Socket,
    SocketType (Stream),
    accept,
    bind,
    close,
    defaultProtocol,
    listen,
    socket,
    socketToHandle,
 )
import Shared.Effects.Impl.Clock (sleepIO)
import System.Directory (
    doesDirectoryExist,
    doesFileExist,
    listDirectory,
    removeDirectoryRecursive,
 )
import System.Environment (getEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (
    IOMode (AppendMode, ReadMode, ReadWriteMode),
    hClose,
    openFile,
 )
import System.IO.Error (isDoesNotExistError)
import System.Posix.Process (getParentProcessID, getProcessID)
import System.Posix.Signals (
    Signal,
    nullSignal,
    sigHUP,
    sigKILL,
    sigTERM,
    signalProcess,
    signalProcessGroup,
 )
import System.Posix.Types (CPid (..))
import System.Process (
    CreateProcess (..),
    ProcessHandle,
    StdStream (CreatePipe, UseHandle),
    createProcess,
    getPid,
    getProcessExitCode,
    proc,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)
import Test.Hspec (
    Spec,
    describe,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldNotContain,
    shouldNotSatisfy,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin hookBin -> describe "the product relay" $ do
    relayBin <- runIO (getEnv "RELAY_BIN")
    own <- runIO getProcessID
    aboveOwn <- runIO getParentProcessID
    let programs = Programs {bin, hookBin, relayBin}
        world = inWorld programs
        ours = given . Answers own
        insideIn repo seconds = insideCode relayBin repo =<< dataFile repo seconds

    describe "in a HERDR tab" $ do
        it "ends the old agent by SIGINT, with exit 0, once the next one has the run" $
            world (ours Opens) $ \old -> do
                waitedInVain old
                livesOn old

                old.taken

                ended old.agent `shouldReturn` ExitSuccess
                boundWhenInterrupted old `shouldReturn` "0\n"

        it "logs the end of the old agent" $
            world (ours Opens) $ \old -> do
                void (nextAgent old)

                old.taken

                endLogged old

        it "logs that end when the old agent takes its folder with it" $
            world (ours Opens) {lastAct = \folder -> "rm -rf '" <> folder <> "'"} $ \old -> do
                void (nextAgent old)

                old.taken

                ended old.agent `shouldReturn` ExitSuccess
                doesDirectoryExist old.folder `shouldReturn` False
                endLogged old

        it "starts the next agent where the lead was launched, with the prompt last" $
            world (ours Opens) $ \old -> do
                next <- nextAgent old

                next.folder `shouldBe` old.launchedIn
                take 2 next.arguments `shouldBe` ["--settings", "s"]
                next.arguments `shouldSatisfy` elem "--name"
                last next.arguments `shouldBe` promptOf old.run

        it "refuses a second launch of the handover, with no resume command" $
            world (ours Opens) {launches = Twice} refusesTheSecond

        it "refuses a second launch while the first still checks the login" $
            world (ours Opens) {launches = TwiceAtOnce} refusesTheSecond

        it
            "sends SIGTERM to one that SIGINT did not end, also when the next agent is gone"
            $ world (ours Opens) {lastAct = const "return 0", endSeconds = 3}
            $ \old -> do
                tab <- openedTab old
                void (nextAgent old)

                old.taken
                void (eventually "SIGINT arrives" (contentOf (old.root </> "interrupted")))
                quitNextAgent old

                ended old.agent `shouldReturn` ExitFailure (negate (fromIntegral sigTERM))
                ended tab `shouldReturn` ExitFailure 7
                endLogged old

        it "names a variable that is not UTF-8 in the log, without its value" $
            world (ours Opens) $ \old -> do
                void (launch old 1)

                logs <- traverse TextIO.readFile . filter (isSuffixOf ".log") =<< relayFiles old
                logs `shouldSatisfy` any (Text.isInfixOf "NOT_UTF8")
                logs `shouldNotSatisfy` any (Text.isInfixOf "odd-value")

        it "hands a provider's variable to the login check and to the next agent" $
            world (ours Opens) $ \old -> do
                next <- nextAgent old

                login <- loginEnvironment old
                login `shouldSatisfy` elem provider
                next.environment `shouldSatisfy` elem provider

        it "hands on no dropped variable, and none that only the server has" $
            world (ours Opens) $ \old -> do
                next <- nextAgent old

                login <- loginEnvironment old
                for_ [login, next.environment] $ \variables ->
                    filter (`elem` ["STATE_SESSION", serverOnly]) (map nameIn variables)
                        `shouldBe` []

        it "leaves no trace of a token that HERDR's answer echoes" $
            world (ours OpensAndEchoes) $ \old -> do
                next <- nextAgent old
                launched <- launch old 1

                -- The token was in the request, and the answer was logged.
                next.environment `shouldSatisfy` elem ("USER_TOKEN=" <> token)
                launched.code `shouldBe` 0
                written <- traverse TextIO.readFile =<< relayFiles old
                written `shouldSatisfy` any (Text.isInfixOf "unclear answer")
                written `shouldSatisfy` any (Text.isInfixOf "\"sent\"")
                tabOutput <- TextIO.readFile (old.root </> "tab.out")
                for_
                    (tabOutput : launched.out <> launched.err <> written)
                    (`shouldNotSatisfy` Text.isInfixOf token)

    describe
        "in a tab of the desktop app, with the variables of a dead terminal app"
        $ it "opens the next agent in our space, and ends the old one once it has the run"
        $ world (given (AnswersAsCore own))
        $ \old -> do
            next <- nextAgent old
            last next.arguments `shouldBe` promptOf old.run
            next.environment `shouldSatisfy` elem "HC_TERMINAL_ID=t4"
            waitedInVain old
            livesOn old

            old.taken

            ended old.agent `shouldReturn` ExitSuccess
            boundWhenInterrupted old `shouldReturn` "0\n"
            length <$> old.tabs `shouldReturn` 1

    describe "in a tab of the terminal app that runs in a tab of the desktop app" $
        it "asks both at once, and opens the next agent in the nearer one" $
            world (given (BothAnswer own aboveOwn)) $ \old -> do
                next <- nextAgent old

                next.environment `shouldSatisfy` elem "HERDR_PANE_ID=w2:p2"
                length <$> old.tabs `shouldReturn` 1

    describe "when the next agent never takes the run" $ do
        it "leaves the old agent alive, and no waiter, when its tab is closed" $
            world (ours Opens) $ \old -> do
                tab <- openedTab old
                waitedInVain old

                traverse_ (signalled tab) [sigHUP, sigTERM]

                void (ended tab)
                nothingLeft old
                livesOn old

        it "leaves the old agent alive, and no waiter, when it ends by itself" $
            world (ours Opens) $ \old -> do
                tab <- openedTab old
                waitedInVain old

                quitNextAgent old

                ended tab `shouldReturn` ExitFailure 7
                nothingLeft old
                livesOn old

    describe "when the tab starts no agent" $ do
        it "gives the resume command when the next agent's folder is gone" $
            world (ours FindsNoFolder) $ \old -> do
                launched <- launch old 1

                launched `handsBackTo` old
                void (ended =<< openedTab old)
                noNextAgent old

        it "gives the resume command when the tab never starts its program" $
            world (ours StartsNothing) {openSeconds = 1} $ \old -> do
                launched <- launch old 1

                launched `handsBackTo` old
                noNextAgent old

    describe "outside HERDR" $ do
        it "gives the resume command, and logs no launch, when HERDR is gone" $
            world (given Stopped) $ \old -> do
                launched <- launch old 1

                launched `handsBackTo` old
                neverLaunched old

        it "gives the resume command, and logs no launch, when the variables leaked" $ \repo ->
            strangerPid $ \stranger ->
                flip (world (given (Answers stranger Opens))) repo $ \old -> do
                    launched <- launch old 1

                    launched `handsBackTo` old
                    neverLaunched old
                    length <$> old.tabs `shouldReturn` 0

    describe "inside" $ do
        it "answers 0 in a HERDR tab" $ \repo ->
            withHerdr (Answers own Opens) repo $ \_ ->
                insideIn (inPane repo) 10 `shouldReturn` 0

        it "answers 1 without HERDR's variables" $ \repo ->
            insideIn (outsideHerdr repo) 10 `shouldReturn` 1

        it "answers 2 when HERDR says nothing" $ \repo ->
            withHerdr Silent repo $ \_ ->
                insideIn (inPane repo) 1 `shouldReturn` 2

        it "answers 2 when its data file is broken" $ \repo -> do
            let broken = repo.root </> "broken.json"
            writeFile broken "{}"
            withHerdr (Answers own Opens) repo $ \_ ->
                insideCode relayBin (inPane repo) broken `shouldReturn` 2

        it "answers 2 when it crashes, with a fixed text and none of the exception's" $ \repo -> do
            ran <- insideRan relayBin (inPane repo) (repo.root </> "missing.json")

            ran.code `shouldBe` 2
            ran.err
                `shouldBe` ["the relay crashed: look for a new tab before you resume the run by hand"]

        it "answers 2 when it crashes and cannot write its errors" $ \repo -> do
            sh <- shPath
            let program = repo.root </> "mute"
            -- Open for reading only: each write to it fails.
            writeExecutable program . unlines $
                ["#!" <> sh, "exec '" <> relayBin <> "' \"$@\" 2</dev/null"]

            insideCode program (inPane repo) (repo.root </> "missing.json") `shouldReturn` 2

-- What a scenario starts from.

data Programs = Programs {bin, hookBin, relayBin :: FilePath}

data Given = Given
    { herdr :: Herdr
    , openSeconds :: Int
    -- ^ How long the relay waits for the tab to take over.
    , endSeconds :: Int
    -- ^ How long the tab waits for the old agent's end after a signal.
    , launches :: Launches
    , lastAct :: FilePath -> String
    -- ^ What it runs when interrupted, given its folder.
    }

-- | How the old agent runs the relay.
data Launches
    = Once
    | Twice
    | -- | The second while the first one's login check has not ended.
      TwiceAtOnce

given :: Herdr -> Given
given herdr =
    Given
        { herdr
        , openSeconds = 20
        , endSeconds = 20
        , launches = Once
        , lastAct = const ":"
        }

-- | An old agent that runs the relay in a handed over run's worktree.
data Old = Old
    { agent :: Session
    , run :: Text
    , root :: FilePath
    , folder :: FilePath
    -- ^ The run's worktree, which it runs in.
    , launchedIn :: FilePath
    -- ^ Where its session was launched: another worktree.
    , taken :: IO ()
    -- ^ The next agent takes the run.
    , tabs :: IO [Session]
    , events :: IO [Text]
    -- ^ The types the run's log holds.
    }

inWorld :: Programs -> Given -> (Old -> IO ()) -> Repo -> IO ()
inWorld programs start act bare = do
    let repo = inTabOf start.herdr bare
        everywhere = repo {work = repo.root}
    launchedIn <- handedOverLaunchedApart programs.bin programs.hookBin repo
    run <- runOf programs.bin repo
    file <- dataFileOf start.openSeconds start.endSeconds repo 10
    onPath repo programs.bin
    old <- oldAgent programs.relayBin start repo file run
    withHerdr start.herdr repo $ \tabs ->
        bracket (startSession old) killSession $ \agent ->
            act
                Old
                    { agent
                    , run
                    , root = repo.root
                    , folder = repo.work
                    , launchedIn = launchedIn.work
                    , taken = void (resumedBy "s2" programs.bin programs.hookBin repo run)
                    , tabs
                    , events =
                        foldMap (foldMap typeName . column "type")
                            <$> dumpOf programs.bin everywhere run
                    }
  where
    typeName = \case
        String name -> [name]
        _ -> []

inTabOf :: Herdr -> Repo -> Repo
inTabOf = \case
    Answers _ _ -> inPane
    Silent -> inPane
    Stopped -> inPane
    AnswersAsCore _ -> inDesktopTab
    BothAnswer _ _ -> inDesktopTab

-- | The desktop app was started from a pane of the terminal app.
inDesktopTab :: Repo -> Repo
inDesktopTab repo =
    foldr
        (uncurry exporting)
        (inPane repo)
        [("HC_TERMINAL_ID", "t3"), ("HC_TERMINAL_SOCKET", coreSocketOf repo)]

{- | What the old agent has: HERDR's variables, a provider's, a token of the
user's and its session's id.
-}
inPane :: Repo -> Repo
inPane repo =
    foldr
        (uncurry exporting)
        (outsideHerdr repo)
        [ ("HERDR_ENV", "1")
        , ("HERDR_SOCKET_PATH", socketOf repo)
        , ("HERDR_PANE_ID", "w1:p1")
        , ("HERDR_WORKSPACE_ID", "w1")
        , ("CLAUDE_CODE_USE_BEDROCK", "1")
        , ("USER_TOKEN", Text.unpack token)
        , ("STATE_SESSION", "s1")
        ]

-- | Without what a session that runs this suite in a HERDR tab has.
outsideHerdr :: Repo -> Repo
outsideHerdr Repo {root, work, notes, prJson, env} =
    Repo {root, work, notes, prJson, env = filter (not . ofSession . fst) env}
  where
    ofSession name = any (`isPrefixOf` name) ["HERDR_", "HC_", "CLAUDE_"]

provider, token, serverOnly :: Text
provider = "CLAUDE_CODE_USE_BEDROCK=1"
token = "e2e-not-a-real-token"
serverOnly = "ONLY_THE_SERVER_HAS_IT"

promptOf :: Text -> Text
promptOf run = "/engineer resume " <> run

-- The files of a scenario, all in the repo's root.

socketOf :: Repo -> FilePath
socketOf repo = repo.root </> "herdr.sock"

-- | The desktop app's.
coreSocketOf :: Repo -> FilePath
coreSocketOf repo = repo.root </> "core.sock"

-- | The backend's data file, with this limit in seconds on each answer.
dataFile :: Repo -> Int -> IO FilePath
dataFile = dataFileOf 20 20

dataFileOf :: Int -> Int -> Repo -> Int -> IO FilePath
dataFileOf open end repo each = do
    sh <- shPath
    script sh "agent" (nextAgentScript repo.root)
    script sh "trust" ["exit 0"]
    encodeFile file $
        object
            [ "command" .= [repo.root </> "agent", "--settings", "s"]
            , "login" .= ["auth", "status" :: Text]
            , "pidVariable" .= String "CLAUDE_PID"
            , "drop" .= ["CLAUDE_PID", "STATE_SESSION" :: Text]
            , "flags"
                .= [ object
                        [ "when" .= String "always"
                        , "flag" .= String "--name"
                        , "value" .= String "session-name"
                        ]
                   ]
            , "trust" .= (repo.root </> "trust")
            , "seconds"
                .= object
                    [ "open" .= open
                    , "answer" .= each
                    , "idle" .= (30 :: Int)
                    , "end" .= end
                    , "poll" .= (1 :: Int)
                    ]
            ]
    pure file
  where
    file = repo.root </> "relay.json"
    script sh name body =
        writeExecutable (repo.root </> name) (unlines (("#!" <> sh) : body))

{- | @state@ on the PATH, as the relay calls it. Each call adds its process id
and its arguments to the file @calls@.
-}
onPath :: Repo -> FilePath -> IO ()
onPath repo bin = do
    sh <- shPath
    writeExecutable (repo.root </> "bin" </> "state") . unlines $
        [ "#!" <> sh
        , "echo \"$$ $*\" >>'" <> repo.root </> "calls" <> "'"
        , "exec '" <> bin <> "' --store-durability unsynced \"$@\""
        ]

{- | It runs the relay as a tool call, ends its turn, and lives until a signal. At
SIGINT it writes down whether the run was taken by then.
-}
oldAgent :: FilePath -> Given -> Repo -> FilePath -> Text -> IO CreateProcess
oldAgent relayBin start repo file run = do
    sh <- shPath
    writeExecutable (at "old") . unlines $
        [ "#!" <> sh
        , "exec </dev/null >'" <> at "old.out" <> "' 2>&1"
        , "interrupted() {"
        , "    state relay await bound --seconds 0"
        , "    echo $? >'" <> at "interrupted" <> "'"
        , "    " <> start.lastAct repo.work
        , "    exit 0"
        , "}"
        , "trap interrupted INT"
        , "export CLAUDE_PID=$$"
        , "export NOT_UTF8=$(printf 'odd-value\\377')"
        ]
            <> launching start.launches
            <> ["state wake arm", "while :; do sleep 0.1; done"]
    pure (proc (at "old") []) {cwd = Just repo.work, env = Just repo.env}
  where
    at = (repo.root </>)
    launching = \case
        Once -> relayed "1"
        Twice -> relayed "1" <> relayed "2"
        TwiceAtOnce ->
            [": >'" <> at "login.wait" <> "'", "{"]
                <> relayed "1"
                <> ["} &", "while [ ! -e '" <> at "login.env" <> "' ]; do sleep 0.1; done"]
                <> relayed "2"
                <> ["rm '" <> at "login.wait" <> "'"]
    -- The code comes last and whole: a reader waits for it.
    relayed n =
        [ unwords
            [ "'" <> relayBin <> "' --data '" <> file <> "'"
            , "'" <> Text.unpack run <> "' 1 '" <> Text.unpack (promptOf run) <> "'"
            , ">'" <> at ("launch.out" <> n) <> "' 2>'" <> at ("launch.err" <> n) <> "'"
            ]
        , "echo $? >'" <> at ("code" <> n) <> "'"
        , "mv '" <> at ("code" <> n) <> "' '" <> at ("launch.code" <> n) <> "'"
        ]

{- | Logged in, once no file @login.wait@ is there, and an agent that lives until
the test lets it quit.
-}
nextAgentScript :: FilePath -> [String]
nextAgentScript root =
    [ "case \"$*\" in *' auth status')"
    , "    env >'" <> at "login.env" <> "'"
    , "    while [ -e '" <> at "login.wait" <> "' ]; do sleep 0.1; done"
    , "    exit 0 ;;"
    , "esac"
    , "echo \"$$ agent\" >>'" <> at "calls" <> "'"
    , "pwd >'" <> at "agent.folder" <> "'"
    , "printf '%s\\n' \"$@\" >'" <> at "agent.arguments" <> "'"
    , "env >'" <> at "agent.part" <> "'"
    , "mv '" <> at "agent.part" <> "' '" <> at "agent.env" <> "'"
    , "while [ ! -e '" <> at "agent.quit" <> "' ]; do sleep 0.1; done"
    , "exit 7"
    ]
  where
    at = (root </>)

-- What a scenario sees.

-- | What the old agent's relay, the first or a later one, printed.
launch :: Old -> Int -> IO Ran
launch old n = do
    code <- eventually "the relay ends" (contentOf (file "code"))
    Ran (read (Text.unpack code)) <$> linesOf (file "out") <*> linesOf (file "err")
  where
    file kind = old.root </> "launch." <> kind <> show n

-- | No agent can start, and the user is told how to go on by hand.
handsBackTo :: Ran -> Old -> IO ()
ran `handsBackTo` old = do
    ran.code `shouldBe` 1
    ran.out `shouldBe` []
    Text.unlines ran.err `shouldSatisfy` Text.isInfixOf (promptOf old.run)

-- | One tab, and the user is not told to start another agent.
refusesTheSecond :: Old -> IO ()
refusesTheSecond old = do
    second <- launch old 2
    first <- launch old 1

    first.code `shouldBe` 0
    second.code `shouldBe` 2
    second.out `shouldBe` []
    Text.unlines second.err `shouldSatisfy` Text.isInfixOf "already has its tab"
    Text.unlines second.err `shouldNotSatisfy` Text.isInfixOf (promptOf old.run)
    length <$> old.tabs `shouldReturn` 1

data Next = Next {folder :: FilePath, arguments, environment :: [Text]}

nextAgent :: Old -> IO Next
nextAgent old = do
    environment <- eventually "the next agent starts" (contentOf (at "agent.env"))
    folder <- Text.unpack . Text.strip <$> TextIO.readFile (at "agent.folder")
    arguments <- linesOf (at "agent.arguments")
    pure Next {folder, arguments, environment = Text.lines environment}
  where
    at = (old.root </>)

quitNextAgent :: Old -> IO ()
quitNextAgent old = writeFile (old.root </> "agent.quit") ""

loginEnvironment :: Old -> IO [Text]
loginEnvironment old = linesOf (old.root </> "login.env")

nameIn :: Text -> Text
nameIn = Text.takeWhile (/= '=')

noNextAgent :: Old -> IO ()
noNextAgent old = doesFileExist (old.root </> "agent.env") `shouldReturn` False

openedTab :: Old -> IO Session
openedTab old = eventually "HERDR opens a tab" (listToMaybe <$> old.tabs)

{- | The tab has asked for the bind twice: so once in vain, and it goes on. An
early signal would have been sent by then.
-}
waitedInVain :: Old -> IO ()
waitedInVain old =
    eventually "the tab waits for the bind twice" $
        (\calls -> guard (length (filter forBound calls) > 1)) <$> callsOf old
  where
    forBound = Text.isInfixOf "relay await bound"

livesOn :: Old -> IO ()
livesOn old = do
    getProcessExitCode old.agent.handle `shouldReturn` Nothing
    doesFileExist (old.root </> "interrupted") `shouldReturn` False

-- | The exit code of @state relay await bound@ in the old agent's last act.
boundWhenInterrupted :: Old -> IO String
boundWhenInterrupted old = readFile (old.root </> "interrupted")

endLogged :: Old -> IO ()
endLogged old =
    eventually
        "the end is logged"
        (find (== "predecessor_ended") <$> old.events)
        `shouldReturn` "predecessor_ended"

neverLaunched :: Old -> IO ()
neverLaunched old = do
    events <- old.events
    -- Without the first, a log that cannot be read would pass.
    map Text.unpack events `shouldContain` ["session_started"]
    map Text.unpack events `shouldNotContain` ["successor_launched"]

-- | Each agent and each @state@ the relay started is gone.
nothingLeft :: Old -> IO ()
nothingLeft old = do
    calls <- callsOf old
    eventually "every process of the tab ends" $
        guard . and
            <$> traverse (gone . read . Text.unpack . Text.takeWhile (/= ' ')) calls
  where
    gone = fmap (== Left ()) . reached . signalProcess nullSignal . CPid

callsOf :: Old -> IO [Text]
callsOf old = foldMap Text.lines <$> contentOf (old.root </> "calls")

-- | The relay's log and ticket.
relayFiles :: Old -> IO [FilePath]
relayFiles old = map (folder </>) <$> listDirectory folder
  where
    folder = old.root </> ".local" </> "state" </> "claude-kategory-relay"

-- | The answer of @inside@: its exit code.
insideCode :: FilePath -> Repo -> FilePath -> IO Int
insideCode relayBin repo = fmap (.code) . insideRan relayBin repo

insideRan :: FilePath -> Repo -> FilePath -> IO Ran
insideRan relayBin repo file =
    ranToFile repo.work repo.env "" relayBin ["--data", file, "inside"]

-- | Nothing while the file is not there.
contentOf :: FilePath -> IO (Maybe Text)
contentOf file =
    either (const Nothing) Just
        <$> tryJust (guard . isDoesNotExistError) (TextIO.readFile file)

linesOf :: FilePath -> IO [Text]
linesOf = fmap Text.lines . TextIO.readFile

-- | Looks until there is one. The bound is far above any wait, for a busy machine.
eventually :: String -> IO (Maybe a) -> IO a
eventually what look =
    timeout (60 * 1000000) go >>= maybe (fail ("not in 60 seconds: " <> what)) pure
  where
    go = look >>= maybe (sleepIO 0.05 *> go) pure

-- Processes.

-- | A process that leads a session of its own, and all it started there.
data Session = Session {handle :: ProcessHandle, leader :: CPid}

startSession :: CreateProcess -> IO Session
startSession process = do
    (_, _, _, handle) <- createProcess process {new_session = True}
    leader <- maybe (fail "it ended at once") pure =<< getPid handle
    pure Session {handle, leader}

{- | HERDR signals each process of the tab's session. This reaches its process
group: a relay that gave a child a group of its own would leave it alive here.
-}
signalled :: Session -> Signal -> IO ()
signalled session signal = void (reached (signalProcessGroup signal session.leader))

killSession :: Session -> IO ()
killSession session = signalled session sigKILL *> void (waitForProcess session.handle)

-- | Left when there is no such process.
reached :: IO a -> IO (Either () a)
reached = tryJust (guard . isDoesNotExistError)

ended :: Session -> IO ExitCode
ended session = eventually "the process ends" (getProcessExitCode session.handle)

-- | A live process that is none of the relay's ancestors.
strangerPid :: (CPid -> IO a) -> IO a
strangerPid act =
    withCreateProcess (proc "cat" []) {std_in = CreatePipe} $ \_ _ _ handle ->
        act =<< maybe (fail "cat ended at once") pure =<< getPid handle

-- The fake of the HERDR server, by what HERDR 0.9.5 was seen to do.

data Herdr
    = -- | The pane's first process, and what a request for a tab leads to.
      Answers CPid Opening
    | -- | It takes connections and says nothing.
      Silent
    | -- | It left its socket file, and nobody listens there.
      Stopped
    | {- | The first process of the desktop app's terminal. The terminal app is
      as in 'Stopped'.
      -}
      AnswersAsCore CPid
    | {- | The first process of the terminal app's pane, then of the desktop app's
      terminal. Neither app answers before both were asked.
      -}
      BothAnswer CPid CPid

data Opening
    = Opens
    | -- | The answer is no clear one, and quotes the environment it was sent.
      OpensAndEchoes
    | -- | The folder goes just before the tab opens.
      FindsNoFolder
    | -- | HERDR gives a result too when it cannot start the program.
      StartsNothing

data Asked
    = ProcessInfo Text
    | PaneGet Text
    | LayoutApply Text NewTab

data NewTab = NewTab
    { startIn :: FilePath
    , command :: [String]
    , variables :: Map String String
    }

-- | The server on the repo's socket. The action also gets the tabs it opened.
withHerdr :: Herdr -> Repo -> (IO [Session] -> IO a) -> IO a
withHerdr herdr repo act = case herdr of
    Stopped -> stopped *> act (pure [])
    Silent -> listening (socketOf repo) (const (act (pure [])))
    Answers root opening -> terminalApp root opening (pure ()) act
    AnswersAsCore root -> stopped *> desktopApp root (pure ()) act
    BothAnswer pane terminal -> do
        terminalAsked <- newEmptyMVar
        desktopAsked <- newEmptyMVar
        let meet asked other = tryPutMVar asked () *> readMVar other
        terminalApp pane Opens (meet terminalAsked desktopAsked) $ \tabs ->
            desktopApp terminal (meet desktopAsked terminalAsked) $ \others ->
                act ((<>) <$> tabs <*> others)
  where
    -- Each runs 'ready' before it answers.
    terminalApp root opening ready =
        answering (socketOf repo) $ \tabs request ->
            ready *> (answer root opening repo tabs =<< parsed askedOf request)
    desktopApp root ready =
        answering (coreSocketOf repo) $ \tabs request ->
            ready *> (coreAnswer root repo tabs =<< parsed coreAskedOf request)
    stopped = listening (socketOf repo) (const (pure ()))
    listening path inner =
        bracket (socket AF_UNIX Stream defaultProtocol) close $ \server ->
            bind server (SockAddrUnix path) *> listen server 8 *> inner server
    answering path respond inner =
        listening path $ \server -> do
            tabs <- newIORef []
            withAsync
                (forever (serve server (respond tabs)))
                (\server' -> link server' *> inner (readIORef tabs))
                `finally` (traverse_ killSession =<< readIORef tabs)
    parsed parser = either fail pure . parseEither parser

-- | One request a connection: a line each way, then the end.
serve :: Socket -> (Value -> IO Value) -> IO ()
serve server respond =
    bracket (flip socketToHandle ReadWriteMode . fst =<< accept server) hClose $ \connection -> do
        line <- BS8.hGetLine connection
        asked <- either fail pure (eitherDecodeStrict line)
        BS8.hPutStrLn connection . Lazy.toStrict . encode =<< respond asked

-- | A request HERDR would not know fails, and the test with it.
askedOf :: Value -> Parser (Text, Asked)
askedOf = withObject "request" $ \request -> do
    params <- request .: "params"
    asked <-
        request .: "method" >>= \case
            "pane.process_info" -> ProcessInfo <$> params .: "pane_id"
            "pane.get" -> PaneGet <$> params .: "pane_id"
            "layout.apply" -> do
                root <- params .: "root"
                LayoutApply
                    <$> params .: "workspace_id"
                    <*> (NewTab <$> root .: "cwd" <*> root .: "command" <*> root .: "env")
            other -> fail ("unknown method " <> Text.unpack other)
    id' <- request .: "id"
    pure (id', asked)

{- | The user moved the pane since it opened: HERDR_WORKSPACE_ID names a workspace
that is gone.
-}
answer ::
    CPid -> Opening -> Repo -> IORef [Session] -> (Text, Asked) -> IO Value
answer (CPid root) opening repo tabs (id', asked) = case asked of
    ProcessInfo "w1:p1" ->
        result
            ["process_info" .= object ["pane_id" .= pane, "shell_pid" .= toInteger root]]
    PaneGet "w1:p1" ->
        result ["pane" .= object ["pane_id" .= pane, "workspace_id" .= String "w2"]]
    ProcessInfo _ -> refused "pane_not_found"
    PaneGet _ -> refused "pane_not_found"
    LayoutApply "w2" tab -> case opening of
        Opens -> opened tab *> laidOut
        OpensAndEchoes -> opened tab *> echoing tab
        FindsNoFolder ->
            removeDirectoryRecursive tab.startIn *> opened tab *> laidOut
        StartsNothing -> laidOut
    LayoutApply _ _ -> refused "workspace_not_found"
  where
    pane = String "w2:p1"
    opened = openTab repo (paneOwn repo) tabs
    laidOut =
        result
            [ "layout"
                .= object ["tab_id" .= String "w2:t2", "focused_pane_id" .= String "w2:p2"]
            ]
    result fields = pure (object ["id" .= id', "result" .= object fields])
    refused code = failed id' code "not found"
    echoing tab =
        let echoed = Text.unwords (map (Text.pack . snd) (Map.toList tab.variables))
         in failed "" echoed echoed
    failed :: Text -> Text -> Text -> IO Value
    failed to code message =
        pure
            (object ["id" .= to, "error" .= object ["code" .= code, "message" .= message]])

-- The fake of the desktop app's core, by what herdr-core 0.1.23 was seen to do.

data CoreAsked
    = TerminalGet Text
    | TerminalRun Text NewTab

{- | It fails, and the test with it, on what the relay must not send: a @name@
can refuse the tab, and with a parent the tab could end with the old agent.
-}
coreAskedOf :: Value -> Parser (Text, CoreAsked)
coreAskedOf = withObject "request" $ \request -> do
    version <- request .: "jsonrpc"
    unless (version == ("2.0" :: Text)) (fail "no JSON-RPC 2.0")
    params <- request .: "params"
    asked <-
        request .: "method" >>= \case
            "terminal.get" -> TerminalGet <$> params .: "terminal"
            "terminal.run" -> do
                noParent <- params .: "no_parent"
                unless noParent (fail "a tab with a parent")
                traverse_ (\name -> fail ("a tab with the name " <> name)) =<< params .:? "name"
                labels <- params .: "labels"
                TerminalRun
                    <$> labels .: "herdr.space"
                    <*> (NewTab <$> params .: "cwd" <*> params .: "argv" <*> params .: "env")
            other -> fail ("unknown method " <> Text.unpack other)
    id' <- request .: "id"
    pure (id', asked)

-- | The real core opens a tab in any space. Here one that is not ours fails the test.
coreAnswer :: CPid -> Repo -> IORef [Session] -> (Text, CoreAsked) -> IO Value
coreAnswer (CPid root) repo tabs (id', asked) = case asked of
    TerminalGet "t3" -> terminal "t3" (Just (toInteger root))
    TerminalGet other ->
        reply $
            "error"
                .= object
                    [ "code" .= (-32000 :: Int)
                    , "message" .= ("no terminal \"" <> other <> "\"")
                    , "data"
                        .= object
                            ["kind" .= String "not_found", "hint" .= String "see `hc ls --all`"]
                    ]
    -- No process id yet: the start is pending.
    TerminalRun "spa1" tab -> openTab repo (coreOwn repo) tabs tab *> terminal "t4" Nothing
    TerminalRun space _ -> fail ("a tab in the space " <> Text.unpack space)
  where
    terminal :: Text -> Maybe Integer -> IO Value
    terminal address pid =
        reply $
            "result"
                .= object
                    [ "address" .= address
                    , "labels" .= object ["herdr.space" .= String "spa1"]
                    , "name" .= Null
                    , "parent" .= Null
                    , "pid" .= pid
                    , "state" .= String "live"
                    ]
    reply outcome = pure (object ["jsonrpc" .= String "2.0", "id" .= id', outcome])

-- What both apps do.

{- | The tab's program leads a session, in HOME when its folder is gone. It has
the server's environment, ours over it, and the app's own for the tab over both.
-}
openTab :: Repo -> Map String String -> IORef [Session] -> NewTab -> IO ()
openTab repo ofTab tabs tab = do
    there <- doesDirectoryExist tab.startIn
    nothing <- openFile "/dev/null" ReadMode
    output <- openFile (repo.root </> "tab.out") AppendMode
    let server = Map.fromList ((Text.unpack serverOnly, "1") : (outsideHerdr repo).env)
        process program arguments =
            (proc program arguments)
                { cwd = Just (if there then tab.startIn else repo.root)
                , env = Just (Map.toList (Map.unions [ofTab, tab.variables, server]))
                , std_in = UseHandle nothing
                , std_out = UseHandle output
                , std_err = UseHandle output
                }
    case tab.command of
        [] -> fail "a tab with no command"
        program : arguments ->
            mask_
                (startSession (process program arguments) >>= \new -> modifyIORef tabs (new :))

-- | What the terminal app sets in the tab it opens.
paneOwn :: Repo -> Map String String
paneOwn repo =
    Map.fromList
        [ ("HERDR_ENV", "1")
        , ("HERDR_SOCKET_PATH", socketOf repo)
        , ("HERDR_PANE_ID", "w2:p2")
        , ("HERDR_WORKSPACE_ID", "w2")
        , ("HERDR_TAB_ID", "w2:t2")
        ]

-- | What the desktop app sets in the tab it opens.
coreOwn :: Repo -> Map String String
coreOwn repo =
    Map.fromList
        [("HC_TERMINAL_ID", "t4"), ("HC_TERMINAL_SOCKET", coreSocketOf repo)]
