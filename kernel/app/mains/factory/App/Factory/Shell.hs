{- | The effects of @kategory-factory@. What to open, end and save is decided in
"Processes.Factory.Api".

@--data FILE --self PROGRAM start|stop|restart|status|add|update@, FILE being the
backend's data file and PROGRAM the one the user ran. All but @add@ run in a tab
of HERDR only, and call the running HERDR's own program.

Exit codes: 0 done or nothing to do, 1 refused or not all done, 2 wrong usage.
-}
module App.Factory.Shell (runFactory) where

import Control.Monad (filterM, guard, unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isControl)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (partitionEithers)
import Data.Foldable (find, for_, traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.IO qualified as TextIO
import Data.Traversable (for)
import Processes.Factory.Api
import Processes.Relay.Api (
    Command (..),
    Pid,
    Signal (..),
    WorkspaceId,
    commandWords,
    parsePid,
    pidNumber,
 )
import Shared.Effects.Impl.Child (apart, captured, numberOf, pollUntil, runs)
import Shared.Effects.Impl.Clock (sleepIO)
import Shared.Effects.Impl.Console (useUtf8)
import Shared.Effects.Impl.Lock (withLock)
import Shared.Effects.Impl.PrivateDirectory (createPrivateDirectory)
import Shared.Stored.Artifact (absPath, absPathText, pathText)
import Shared.Stored.Words (tshow)
import System.Directory (
    canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getCurrentDirectory,
    getHomeDirectory,
    listDirectory,
    makeAbsolute,
    renameFile,
 )
import System.Environment (getArgs, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)
import System.IO.Error (catchIOError, isDoesNotExistError, isPermissionError)
import System.Posix.Process (executeFile)
import System.Posix.Signals (sigINT, sigTERM, signalProcess, signalProcessGroup)
import System.Posix.Types (CPid (..))
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), StdStream (Inherit), proc)

runFactory :: IO ()
runFactory = do
    useUtf8
    arguments <- map Text.pack <$> getArgs
    case arguments of
        "--data" : file : "--self" : self : words' | Just asks <- readAsks words' -> do
            done <- obey (Text.unpack file) (Text.unpack self) asks
            exitWith (if done then ExitSuccess else ExitFailure 1)
        _ -> say usageText *> exitWith (ExitFailure 2)

obey :: FilePath -> FilePath -> Asks -> IO Bool
obey file self = \case
    AskAdd url -> add url
    AskStatus -> True <$ (status =<< entered)
    AskUpdate -> changing (const (update self))
    AskStart folders -> changing $ \world -> start world =<< traverse placeNamed folders
    AskStop folders -> changing $ \world -> stop world =<< scopeOf folders
    AskRestart spare folders -> changing $ \world -> restart world spare =<< scopeOf folders
  where
    entered =
        enter
            =<< maybe (refuse "its data file cannot be read") pure . readSetup
            =<< ByteString.readFile file
    changing act = entered >>= \world -> alone world (act world)
    scopeOf [] = pure Everything
    scopeOf named = Only . Set.fromList . map (.repository) <$> traverse placeNamed named

-- | What stays the same while a command runs.
data World = World
    { setup :: Setup
    , herdr :: FilePath
    , pane :: PaneId
    , workspace :: WorkspaceId
    , folder :: FilePath
    -- ^ The factory's own.
    , chief :: Served
    , admin :: Served
    }

enter :: Setup -> IO World
enter setup = do
    inside <- exitOf (absPathText setup.inside.program) setup.inside.arguments
    case inside of
        0 -> pure ()
        1 -> refuse "start HERDR first, then run this in one of its tabs."
        _ -> refuse "HERDR gave no clear answer, so nothing was done. Try again."
    herdr <- variable "HERDR_BIN_PATH"
    here <- variable "HERDR_PANE_ID"
    (pane, workspace) <-
        answerOf readHere =<< called herdr (getPane (Text.pack here))
    folder <- (</> ".kategory-factory") <$> (canonicalizePath =<< getHomeDirectory)
    chief <- home (folder </> "chief")
    admin <- home (folder </> "admin")
    pure World {setup, herdr, pane, workspace, folder, chief, admin}
  where
    variable name =
        maybe (refuse ("HERDR did not set " <> Text.pack name)) pure =<< lookupEnv name
    home folder = do
        common <- path (folder </> ".git")
        top <- path folder
        pure Served {repository = Repository common, folder = top}
    path = maybe (refuse "the home folder is no absolute path") pure . absPath

homesOf :: World -> [Served]
homesOf world = [world.chief, world.admin]

-- | Around all that reads, decides and writes, so no two commands mix.
alone :: World -> IO Bool -> IO Bool
alone world act = do
    createPrivateDirectory world.folder
    withLock (world.folder </> "lock") $ \case
        True -> act
        False ->
            refuse "another kategory-factory command runs now. Try again once it is done."

-- The commands.

start :: World -> [Served] -> IO Bool
start world named = do
    (_, now) <- look world
    saved <- readSaved world
    (missing, placed) <- partitionEithers <$> traverse place saved
    let wanted = afterStart now named placed
        opening = toOpen now (homesOf world <> wanted)
    for_ missing $ \gone ->
        say
            ( gone
                <> " is no git repository now. Delete its line in "
                <> Text.pack (savedFile world)
                <> " if it is gone for good."
            )
    -- Also with nothing to open: the homes get this version's files.
    ready <- prepared world opening
    up <-
        if ready
            then do
                traverse_ (open world) opening
                writeSaved world wanted missing
                allUp world opening
            else pure False
    pure (up && null missing)

stop :: World -> Scope -> IO Bool
stop world scope = do
    (before, now) <- look world
    (missing, placed) <- partitionEithers <$> (traverse place =<< readSaved world)
    writeSaved world (afterStop now scope placed) missing
    ended <- end world now.caller (Stop scope)
    (seen', _) <- look world
    tellSpared before now.caller scope
    for_
        [place' | Users place' <- map snd seen', inScope scope place']
        (say . usersText)
    pure ended

{- | One after the other, so a command that is cut leaves most of them running.
The new server starts only once the old one is gone: two in one folder refuse
each other. What could stop a new one is checked before any old one ends.
-}
restart :: World -> Spare -> Scope -> IO Bool
restart world spare scope = do
    (seen', now) <- look world
    let spared = case spare of
            SpareNobody -> now.caller
            SpareAdmin -> Set.insert world.admin.repository now.caller
        ours = [program | (_, Ours program) <- seen']
        planned = concat (plan world spared (Restart scope) ours)
        servers =
            nubOrdOn (.repository)
                . mapMaybe (\program -> (.place) =<< findTarget program.target ours)
                $ planned
    tellSpared seen' spared scope
    ready <- prepared world servers
    done <- for (if ready then servers else []) $ \server -> do
        ended <- end world spared (Restart (Only (Set.singleton server.repository)))
        if ended then open world server *> allUp world [server] else pure False
    for_
        [ program
        | program <- ours
        , program.kind `elem` [Relayed, Detached]
        , inScope scope program.place
        ]
        $ say . (<> ", on the old version") . leftText
    pure (ready && and done)
  where
    findTarget target = find ((== target) . (.target))

status :: World -> IO ()
status world = do
    (seen', _) <- look world
    saved <- partitionEithers <$> (traverse place =<< readSaved world)
    let running =
            [ (served, program.kind)
            | (_, Ours program) <- seen'
            , Just served <- [program.place]
            ]
        kindsIn served = [kind | (other, kind) <- running, other.repository == served.repository]
        serving = [served | (served, kind) <- running, kind `elem` [Server, Waiting]]
    for_ (nubOrdOn (.repository) (homesOf world <> serving <> snd saved)) $ \served ->
        TextIO.putStrLn (statusText (kindsIn served) served)
    for_ (fst saved) $ \gone -> TextIO.putStrLn ("no git repository     " <> gone)
    free <- foundAnswer "df" ["-Pk", Text.pack (takeDirectory world.folder)]
    TextIO.putStrLn (freeText (fromMaybe "" free))
    -- Only macOS has these two.
    power <- foundAnswer "pmset" ["-g", "batt"]
    when (any onBattery power) (say batteryText)
    updates <-
        foundAnswer
            "defaults"
            [ "read"
            , "/Library/Preferences/com.apple.SoftwareUpdate"
            , "AutomaticallyInstallMacOSUpdates"
            ]
    when (any updatesItself updates) (say updatesText)

-- | Git has the terminal: it may ask for a passphrase, and its errors are ours.
add :: Text -> IO Bool
add url = (== ExitSuccess) <$> runs (proc "git" ["clone", "--", Text.unpack url])

{- | It comes back only when nothing is newer. Else this process becomes the new
version's program, which frees the lock and restarts the servers.
-}
update :: FilePath -> IO Bool
update self = do
    running <- canonicalizePath self
    before <- installed
    case [name | (name, programs) <- Map.toList before, running `elem` programs] of
        [name] -> do
            code <- exitOf "nix" (nixWords ["profile", "upgrade", "--refresh", name.text])
            unless (code == 0) $
                refuse "Nix could not upgrade it, so nothing was restarted."
            now <- Map.lookup name <$> installed
            case now of
                Just [program]
                    | program == running ->
                        True <$ say "no newer version, so nothing was restarted."
                    | otherwise -> executeFile program False ["restart", "--spare-admin"] Nothing
                _ -> refuse "the new version has no kategory-factory, so nothing was restarted."
        _ ->
            refuse
                "no entry of your Nix profile holds this program, so it cannot update itself. \
                \Update it where you installed it, such as in your NixOS configuration. \
                \Then run: kategory-factory restart --spare-admin"

-- | The @kategory-factory@ of each entry in the user's Nix profile.
installed :: IO (Map EntryName [FilePath])
installed = do
    (code, out, errors) <- called "nix" (nixWords ["profile", "list", "--json"])
    case readProfile out of
        Just entries | code == 0 -> traverse programsIn entries
        _ ->
            refuse
                ( "Nix gave no clear answer about your profile. It must be 2.20 or newer. "
                    <> decodeUtf8Lenient errors
                )
  where
    programsIn paths =
        traverse canonicalizePath
            =<< filterM
                doesFileExist
                [Text.unpack (pathText path) </> "bin/kategory-factory" | path <- paths]

-- | The user's Nix may have neither feature on.
nixWords :: [Text] -> [Text]
nixWords = (["--extra-experimental-features", "nix-command flakes"] <>)

tellSpared :: [Sight] -> Set Repository -> Scope -> IO ()
tellSpared sights spared scope =
    for_ (nubOrdOn (.repository) servers) $ \served ->
        say
            ( "left running, as you may reach this machine through it: "
                <> pathText served.folder
            )
  where
    servers =
        [ served
        | (_, Ours Found {kind, place = Just served}) <- sights
        , kind `elem` [Server, Waiting]
        , Set.member served.repository spared
        , inScope scope (Just served)
        ]

inScope :: Scope -> Maybe Served -> Bool
inScope scope served = case scope of
    Everything -> True
    Only named -> any ((`Set.member` named) . (.repository)) served

-- Looking.

type Sight = (Maybe PaneId, Seen (Maybe Served))

-- | All agents now, and what the sets of "Processes.Factory.Api" need of them.
look :: World -> IO ([Sight], Now)
look world = do
    panes <- answerOf readPanes =<< called world.herdr listPanes
    inPanes <- catMaybes <$> traverse inPane panes
    detached <- inTmux world.setup.tmux
    sights <- traverse (traverse (traverse placeMaybe)) (inPanes <> detached)
    own <- placeMaybe . Just . Text.pack =<< getCurrentDirectory
    let repositoryOf = fmap (.repository)
        here = [placeOfSeen seen' | (Just pane, seen') <- sights, pane == world.pane]
        running =
            Set.fromList
                [ served.repository
                | (_, Ours Found {kind, place = Just served}) <- sights
                , kind `elem` [Server, Waiting]
                ]
    pure
        ( sights
        , Now
            { homes = Set.fromList (map (.repository) (homesOf world))
            , running
            , caller = Set.fromList (mapMaybe repositoryOf (own : here))
            }
        )
  where
    inPane pane = do
        answer@(code, _, errors) <- called world.herdr (processesOf pane)
        if code /= 0 && isPaneGone errors
            then pure Nothing
            else
                fmap (Just pane,) . (seen world.setup.names =<<) <$> answerOf readPane answer
    placeOfSeen = \case
        Ours program -> program.place
        Users place' -> place'

-- | A socket that does not answer is an old file: tmux leaves it behind.
inTmux :: Tmux -> IO [(Maybe PaneId, Seen (Maybe Text))]
inTmux tmux = do
    base <- fromMaybe "/tmp" <$> lookupEnv "TMUX_TMPDIR"
    folder <- (\user -> base </> ("tmux-" <> show user)) <$> getEffectiveUserID
    there <- doesDirectoryExist folder
    sockets <- if there then filter ours <$> listDirectory folder else pure []
    concat <$> traverse (agentsAt . (folder </>)) sockets
  where
    ours file =
        any (`Text.isPrefixOf` Text.pack file) tmux.prefixes
            && Text.pack file `notElem` tmux.except
    agentsAt socket = do
        (code, out, _) <-
            called
                (absPathText tmux.program)
                [ "-S"
                , Text.pack socket
                , "list-panes"
                , "-a"
                , "-F"
                , "#{pane_pid} #{pane_current_path}"
                ]
        pure $
            if code == 0 then mapMaybe agent (Text.lines (decodeUtf8Lenient out)) else []
    agent line = do
        let (number, rest) = Text.breakOn " " line
        pid <- parsePid number
        pure
            ( Nothing
            , Ours
                Found
                    { kind = Detached
                    , pane = Nothing
                    , target = Single pid
                    , place = Just (Text.drop 1 rest)
                    }
            )

placeNamed :: Text -> IO Served
placeNamed folder = either (refuse . (<> " is no git repository")) pure =<< place folder

-- | Left when no git repository is there, or its path cannot be typed into a tab.
place :: Text -> IO (Either Text Served)
place folder = do
    whole <- makeAbsolute (Text.unpack folder)
    (code, out, _) <-
        called
            "git"
            [ "-C"
            , Text.pack whole
            , "rev-parse"
            , "--path-format=absolute"
            , "--show-toplevel"
            , "--git-common-dir"
            ]
    pure $ case (code, map (absPath . Text.unpack) (Text.lines (decodeUtf8Lenient out))) of
        (0, [Just top, Just common])
            | not (Text.any isControl (pathText top)) ->
                Right Served {repository = Repository common, folder = top}
        _ -> Left (Text.pack whole)

placeMaybe :: Maybe Text -> IO (Maybe Served)
placeMaybe = fmap (either (const Nothing) Just =<<) . traverse place

-- Opening and ending.

-- | False when the backend says that a server may not start in one of these.
prepared :: World -> [Served] -> IO Bool
prepared world servers = do
    for_ (homesOf world) $ \home -> do
        createPrivateDirectory (absPathText home.folder)
        code <- exitOf "git" ["init", "-q", pathText home.folder]
        unless (code == 0) . refuse $ "git could not set up " <> pathText home.folder
    (== 0)
        <$> exitOf
            (absPathText world.setup.prepare)
            (map (pathText . (.folder)) servers)

open :: World -> Served -> IO ()
open world server = do
    root <-
        answerOf readRoot
            =<< called world.herdr (createTab world.workspace server.folder name)
    void . answerOf (const (Just ()))
        =<< called
            world.herdr
            ( runIn
                root
                launcher {arguments = launcher.arguments <> ["--name", name] <> flags}
            )
  where
    name = nameOfFolder server.folder
    launcher = world.setup.launcher
    flags = if server `elem` homesOf world then world.setup.homeFlags else []

-- | Seen, and still there some seconds later. Tells which are not.
allUp :: World -> [Served] -> IO Bool
allUp _ [] = pure True
allUp world servers = do
    pollUntil world.setup.seconds.up (null <$> down)
    sleepIO (fromIntegral world.setup.seconds.steady)
    left <- down
    for_ left $ \(server, kinds) ->
        say
            ( "did not come up: "
                <> statusText kinds server
                <> ". Its tab may say why. Or run there: "
                <> Text.unwords (commandWords world.setup.launcher)
            )
    pure (null left)
  where
    down = do
        (sights, _) <- look world
        pure
            [ (server, kinds)
            | server <- servers
            , let kinds =
                    [ program.kind
                    | (_, Ours program) <- sights
                    , fmap (.repository) program.place == Just server.repository
                    ]
            , Server `notElem` kinds
            ]

plan ::
    World ->
    Set Repository ->
    Request ->
    [Found (Maybe Served)] ->
    [[Found (Maybe Repository)]]
plan world protected request =
    ends
        world.chief.repository
        Caller {pane = world.pane, repositories = protected}
        request
        . map (fmap (fmap (.repository)))

-- | Looks again after each signal: a handover can open a tab meanwhile.
end :: World -> Set Repository -> Request -> IO Bool
end world protected request = go (0 :: Int) mempty
  where
    go ticks asked = do
        (sights, now) <- look world
        let ours = [program | (_, Ours program) <- sights]
            planned = plan world (protected <> now.caller) request ours
        -- Two looks a second, or fewer: a slow HERDR only makes the waits longer.
        case step world.setup.seconds.end (fromIntegral (ticks `div` 2)) asked planned of
            Send due asked' -> traverse_ (uncurry send) due *> sleepIO 0.5 *> go (ticks + 1) asked'
            Done left -> do
                let targets = map (.target) left
                    still = filter ((`elem` targets) . (.target)) ours
                null still <$ traverse_ (say . leftText) still

-- | The whole group of a server: its loop alone would leave the server behind.
send :: Signal -> Target -> IO ()
send signal target = case target of
    Group pid -> quietly (signalProcessGroup number (raw pid))
    Single pid -> quietly (signalProcess number (raw pid))
  where
    number = case signal of
        Interrupt -> sigINT
        Terminate -> sigTERM
    raw :: Pid -> CPid
    raw = CPid . pidNumber
    -- One that ended since we looked needs no signal. macOS answers "not permitted"
    -- for a group whose programs all ended. The next look tells what still runs.
    quietly act = catchIOError act $ \failure ->
        unless
            (isDoesNotExistError failure || isPermissionError failure)
            (ioError failure)

-- The saved set: a path a line.

savedFile :: World -> FilePath
savedFile world = world.folder </> "repos"

readSaved :: World -> IO [Text]
readSaved world = do
    there <- doesFileExist (savedFile world)
    if there
        then
            filter (not . Text.null) . Text.lines . decodeUtf8Lenient
                <$> ByteString.readFile (savedFile world)
        else pure []

-- | Whole or not at all. The ones git does not know now stay: their disk may be away.
writeSaved :: World -> [Served] -> [Text] -> IO ()
writeSaved world saved missing = do
    ByteString.writeFile new . encodeUtf8 . Text.unlines $
        map (pathText . (.folder)) saved <> missing
    renameFile new (savedFile world)
  where
    new = savedFile world <> ".new"

-- Programs.

called :: FilePath -> [Text] -> IO (Int, ByteString, ByteString)
called program arguments =
    (\(code, out, err) -> (numberOf code, out, err))
        <$> captured (proc program (map Text.unpack arguments))

-- | What it prints, where this computer has the program and it succeeds.
foundAnswer :: FilePath -> [Text] -> IO (Maybe ByteString)
foundAnswer program arguments =
    findExecutable program >>= \case
        Nothing -> pure Nothing
        Just found -> do
            (code, out, _) <- called found arguments
            pure (out <$ guard (code == 0))

answerOf :: (ByteString -> Maybe a) -> (Int, ByteString, ByteString) -> IO a
answerOf parse (code, out, errors)
    | code == 0, Just answer <- parse out = pure answer
    | otherwise =
        refuse
            ( "HERDR gave no clear answer (exit code "
                <> tshow code
                <> "): "
                <> decodeUtf8Lenient errors
            )

-- | Its errors reach the user.
exitOf :: FilePath -> [Text] -> IO Int
exitOf program arguments = do
    process <- apart (proc program (map Text.unpack arguments))
    numberOf <$> runs process {std_err = Inherit}

refuse :: Text -> IO a
refuse why = say why *> exitWith (ExitFailure 1)

say :: Text -> IO ()
say = TextIO.hPutStrLn stderr . ("kategory-factory: " <>)
