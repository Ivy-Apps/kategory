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
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.Foldable (for_, toList, traverse_)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO qualified as TextIO
import Data.Traversable (for)
import Processes.Factory.Api
import Processes.Relay.Api (
    Command (..),
    PaneId,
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
import Shared.Effects.Impl.FileSystem (replaceWhole)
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
    changing act = entered >>= \world -> alone world.folder (act world)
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
    folder <-
        (</> Text.unpack setup.ownFolders.folder)
            <$> (canonicalizePath =<< getHomeDirectory)
    chief <- home (folder </> Text.unpack setup.ownFolders.chief)
    admin <- home (folder </> Text.unpack setup.ownFolders.admin)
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
alone :: FilePath -> IO Bool -> IO Bool
alone folder act = do
    createPrivateDirectory folder
    withLock (folder </> "lock") $ \case
        True -> act
        False ->
            refuse "another kategory-factory command runs now. Try again once it is done."

-- The commands.

start :: World -> [Served] -> IO Bool
start world named = do
    (_, now) <- look world
    wanted <- afterStart now named <$> readSaved world.folder
    let opening = toOpen now (homesOf world <> wanted.placed)
    for_ wanted.missing $ \gone ->
        say
            ( gone
                <> " is no git repository now. Delete its line in "
                <> Text.pack (savedFile world.folder)
                <> " if it is gone for good."
            )
    -- Also with nothing to open: the homes get this version's files.
    ready <- prepared world opening
    up <-
        if ready
            then do
                -- Before the tabs: HERDR may fail after the first of them.
                writeSaved world.folder wanted
                traverse_ (open world) opening
                allUp world opening
            else pure False
    pure (up && null wanted.missing)

stop :: World -> Scope -> IO Bool
stop world scope = do
    (_, now) <- look world
    writeSaved world.folder . afterStop now scope =<< readSaved world.folder
    (sights, left) <- end world now.caller (Stop scope)
    traverse_ say (leftByStop now.caller scope (map snd sights))
    pure (null left && not (leavesLost scope (oursIn sights)))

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
        servers =
            nubOrdOn (.folder) . foldMap (mapMaybe (.place)) $
                plan world spared (Restart scope) seen'
        (serving, agents) =
            partition
                (isServing . (.kind))
                [program | program <- oursIn seen', inScope scope program.place]
    traverse_ (say . sparedText) (filter (isSpared spared) serving)
    ready <- prepared world servers
    done <- for (if ready then nubOrd (map (.repository) servers) else []) $ \repository -> do
        (_, left) <- end world spared (Restart (Only (Set.singleton repository)))
        traverse_ (say . leftText) left
        let folders = filter ((== repository) . (.repository)) servers
        if null left
            then traverse_ (open world) folders *> allUp world folders
            else pure False
    traverse_
        (say . (<> ", on the old version") . leftText)
        (filter isLost (oursIn seen') <> agents)
    pure (ready && and done && not (leavesLost scope (oursIn seen')))

status :: World -> IO ()
status world = do
    (seen', _) <- look world
    saved <- readSaved world.folder
    for_ (nubOrdOn (.repository) (homesOf world <> serversIn seen' <> saved.placed)) $ \served ->
        TextIO.putStrLn
            (statusText (kindsIn ((== served.repository) . (.repository)) seen') served)
    for_ saved.missing (TextIO.putStrLn . statusRow "no git repository")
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
                "your Nix profile did not get this program from a flake, so it cannot update itself. \
                \Update it where you installed it, such as in your NixOS or Home Manager configuration. \
                \Then run: kategory-factory restart --spare-admin"

-- | The @kategory-factory@ of each entry Nix can upgrade in the user's profile.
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

-- Looking.

type Sight = (Maybe PaneId, Seen (Maybe Served))

oursIn :: [Sight] -> [Found (Maybe Served)]
oursIn sights = [program | (_, Ours program) <- sights]

-- | The folders that have a server.
serversIn :: [Sight] -> [Served]
serversIn sights =
    [served | Found {kind, place = Just served} <- oursIn sights, isServing kind]

-- | What runs where this holds.
kindsIn :: (Served -> Bool) -> [Sight] -> [Kind]
kindsIn holds sights =
    [program.kind | program <- oursIn sights, any holds program.place]

-- | All agents now, and what the sets of "Processes.Factory.Api" need of them.
look :: World -> IO ([Sight], Now)
look world = do
    panes <- answerOf readPanes =<< called world.herdr listPanes
    inPanes <- catMaybes <$> traverse inPane panes
    detached <- inTmux world.setup.tmux
    sights <- traverse (traverse (traverse placeMaybe)) (inPanes <> detached)
    own <- placeMaybe . Just . Text.pack =<< getCurrentDirectory
    let here =
            [ served
            | (Just pane, seen') <- sights
            , pane == world.pane
            , Just served <- toList seen'
            ]
    pure
        ( sights
        , Now
            { homes = repositoriesOf (homesOf world)
            , running = Set.fromList (serversIn sights)
            , caller = repositoriesOf (toList own <> here)
            }
        )
  where
    inPane pane = do
        answer@(code, _, errors) <- called world.herdr (processesOf pane)
        if code /= 0 && isPaneGone errors
            then pure Nothing
            else
                fmap (Just pane,) . (seen world.setup.names =<<) <$> answerOf readPane answer

-- | A socket that does not answer is an old file: tmux leaves it behind.
inTmux :: Tmux -> IO [(Maybe PaneId, Seen (Maybe Text))]
inTmux tmux = do
    base <- fromMaybe "/tmp" <$> lookupEnv "TMUX_TMPDIR"
    folder <- (\user -> base </> ("tmux-" <> show user)) <$> getEffectiveUserID
    there <- doesDirectoryExist folder
    sockets <- if there then filter ours <$> listDirectory folder else pure []
    concat <$> traverse agentsAt sockets
  where
    ours file =
        any (`Text.isPrefixOf` Text.pack file) tmux.prefixes
            && Text.pack file `notElem` tmux.except
    agentsAt name = do
        (code, out, _) <-
            called
                (absPathText tmux.program)
                [ "-L"
                , Text.pack name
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
                    { kind = Detached pid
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
            , let kinds = kindsIn (== server) sights
            , not (any isServer kinds)
            ]

plan ::
    World -> Set Repository -> Request -> [Sight] -> [[Found (Maybe Served)]]
plan world protected request =
    ends
        world.chief.repository
        Caller {pane = world.pane, repositories = protected}
        request
        . oursIn

{- | Looks again after each signal: a handover can open a tab meanwhile. Returns
the last look, and what it could not end, in the order of that look.
-}
end ::
    World -> Set Repository -> Request -> IO ([Sight], [Found (Maybe Served)])
end world protected request = go (0 :: Int) mempty
  where
    go ticks asked = do
        (sights, now) <- look world
        let planned = plan world (protected <> now.caller) request sights
        -- Two looks a second, or fewer: a slow HERDR only makes the waits longer.
        case step world.setup.seconds.end (fromIntegral (ticks `div` 2)) asked planned of
            Send due asked' -> traverse_ (uncurry send) due *> sleepIO 0.5 *> go (ticks + 1) asked'
            Done left -> pure (sights, filter (`elem` left) (oursIn sights))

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

savedFile :: FilePath -> FilePath
savedFile = (</> "repos")

readSaved :: FilePath -> IO Saved
readSaved folder = do
    there <- doesFileExist (savedFile folder)
    saved <- if there then ByteString.readFile (savedFile folder) else pure mempty
    uncurry Saved . partitionEithers
        <$> traverse place (filter (not . Text.null) (Text.lines (decodeUtf8Lenient saved)))

-- | Whole or not at all.
writeSaved :: FilePath -> Saved -> IO ()
writeSaved folder saved =
    replaceWhole (savedFile folder) . Text.unlines $
        map (pathText . (.folder)) saved.placed <> saved.missing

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
