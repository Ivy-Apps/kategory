{- | The real @kategory-factory@ against a fake of HERDR's program and a fake
agent. Neither it nor the fakes can see a program this spec did not start: each
fake agent names itself in a file below the test's folder, and the fakes answer
from those files alone.
-}
module App.E2E.FactorySpec (spec) where

import App.E2E.Harness (
    Ran (..),
    Repo (..),
    exporting,
    git,
    ranToFile,
    stateSpec,
    withoutVariables,
    writeScript,
 )
import Control.Exception (finally)
import Control.Monad (filterM, guard, unless)
import Data.Aeson (encodeFile, object, (.=))
import Data.Aeson.Types (Pair)
import Data.Foldable (for_)
import Data.List (isPrefixOf, sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import Shared.Testlib.Concurrently (allAtOnce)
import Shared.Testlib.Eventually (eventually)
import System.Directory (
    createDirectoryIfMissing,
    doesFileExist,
    listDirectory,
    removeDirectoryRecursive,
 )
import System.Environment (getEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose)
import System.IO.Temp (withTempFile)
import System.Posix.User (getEffectiveUserID)
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldMatchList,
    shouldNotContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \_ _ -> describe "kategory-factory" $ do
    factoryBin <- runIO (getEnv "FACTORY_BIN")
    let scenario name act = it name (inFactory factoryBin act)

    describe "start" $ do
        scenario "opens a server per repository, for chief and for admin" $ \at -> do
            factory at ["start", "it's a", "b"] `endsWith` 0

            started at
                `shouldReturnInAnyOrder` ["it's a", "b", "chief --home", "admin --home"]

        scenario "opens nothing when all of them run" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            factory at ["start", "b"] `endsWith` 0

            started at `shouldReturnInAnyOrder` ["b", "chief --home", "admin --home"]

        scenario "opens each once when two run at once" $ \at -> do
            _ <- allAtOnce (replicate 2 (factory at ["start", "b"]))

            started at `shouldReturnInAnyOrder` ["b", "chief --home", "admin --home"]

        scenario "takes a server the user opened by hand for the folder's own" $ \at -> do
            byHand at "b" "agent" ["serve"]

            factory at ["start", "b"] `endsWith` 0

            started at `shouldReturnInAnyOrder` ["b", "chief --home", "admin --home"]

        scenario "opens nothing when one path is no git repository" $ \at -> do
            ran <- factory at ["start", "b", "nowhere"]

            ran.code `shouldBe` 1
            Text.unlines ran.err
                `shouldSatisfy` Text.isInfixOf "nowhere is no git repository"
            tabs at `shouldReturn` []

        scenario "asks the backend before it opens a tab, each time" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            factory at ["start"] `endsWith` 0

            filter ("prepare" `Text.isPrefixOf`)
                <$> logged at
                `shouldReturn` ["prepare chief admin b", "prepare"]
            take 1 <$> logged at `shouldReturn` ["prepare chief admin b"]

        scenario "opens nothing when the backend refuses" $ \at -> do
            writeFile (at.fakes </> "unready") ""

            factory at ["start", "b"] `endsWith` 1

            tabs at `shouldReturn` []

        scenario "tells which server did not come up, and keeps its tab" $ \at -> do
            factory at ["start"] `endsWith` 0
            writeFile (at.fakes </> "broken-b") ""

            ran <- factory at {upSeconds = 1} ["start", "b"]

            ran.code `shouldBe` 1
            notUp ran `shouldBe` ["b"]
            length <$> tabs at `shouldReturn` 3

        scenario "tells which server ended soon after it came up" $ \at -> do
            factory at ["start"] `endsWith` 0
            writeFile (at.fakes </> "brief-b") ""

            ran <- factory at ["start", "b"]

            ran.code `shouldBe` 1
            notUp ran `shouldBe` ["b"]
            started at `shouldReturnInAnyOrder` ["b", "chief --home", "admin --home"]

        scenario "opens the last list again" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            factory at ["stop"] `endsWith` 0

            factory at ["start"] `endsWith` 0

            length . filter (== "b") <$> started at `shouldReturn` 2

        scenario "opens the last list again when only a home is named" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            factory at ["stop"] `endsWith` 0

            factory at ["start", home at </> "chief"] `endsWith` 0

            length . filter (== "b") <$> started at `shouldReturn` 2
            savedNames at `shouldReturn` ["b"]

        scenario "names a saved folder git does not know now, and keeps it" $ \at -> do
            createDirectoryIfMissing True (home at)
            writeFile (home at </> "repos") "/gone\n"

            ran <- factory at ["start"]

            ran.code `shouldBe` 1
            Text.unlines ran.err `shouldSatisfy` Text.isInfixOf "/gone"
            savedList at `shouldReturn` ["/gone"]

        scenario "drops such a folder when the named ones replace the list" $ \at -> do
            createDirectoryIfMissing True (home at)
            writeFile (home at </> "repos") "/gone\n"

            ran <- factory at ["start", "b"]

            ran.code `shouldBe` 0
            ran.err `shouldBe` []
            savedNames at `shouldReturn` ["b"]

        scenario "opens the worktree the user names, not the saved one" $ \at -> do
            worktree at "b" "b-tree"
            factory at ["start", "b"] `endsWith` 0
            factory at ["stop"] `endsWith` 0
            byHand at "it's a" "agent" ["serve"]

            factory at ["start", "b-tree"] `endsWith` 0

            filter (== "b-tree") <$> started at `shouldReturn` ["b-tree"]
            savedNames at `shouldReturn` ["b-tree"]

        scenario "remembers the worktree the user serves by hand, not the saved one" $ \at -> do
            worktree at "b" "b-tree"
            factory at ["start", "b"] `endsWith` 0
            factory at ["stop"] `endsWith` 0
            byHand at "b-tree" "agent" ["serve"]

            factory at ["start", "b-tree"] `endsWith` 0

            savedNames at `shouldReturn` ["b-tree"]

        scenario "remembers each named folder when HERDR fails half way" $ \at -> do
            writeFile (at.fakes </> "tabless-b") ""

            factory at ["start", "it's a", "b"] `endsWith` 1

            savedNames at `shouldReturn` ["it's a", "b"]

    describe "stop" $ do
        scenario "ends all by SIGINT, closes their tabs and keeps the list" $ \at -> do
            factory at ["start", "b"] `endsWith` 0

            factory at ["stop"] `endsWith` 0

            signals at `shouldReturnInAnyOrder` ["INT b", "INT chief", "INT admin"]
            tabs at `shouldReturn` []
            length <$> savedList at `shouldReturn` 1

        scenario "ends one, and takes it off the list" $ \at -> do
            factory at ["start", "it's a", "b"] `endsWith` 0

            factory at ["stop", "b"] `endsWith` 0

            signals at `shouldReturn` ["INT b"]
            savedNames at `shouldReturn` ["it's a"]

        scenario "ends a server that ignores SIGINT by SIGTERM" $ \at -> do
            writeFile (at.fakes </> "deaf-b") ""
            factory at ["start", "b"] `endsWith` 0

            factory at {endSeconds = 1} ["stop", "b"] `endsWith` 0

            signals at `shouldReturn` ["TERM b"]

        scenario "ends a server and the loop that would start it again" $ \base -> do
            let at = looped base
            factory at ["start", "b"] `endsWith` 0

            factory at ["stop"] `endsWith` 0

            signals at `shouldReturnInAnyOrder` ["INT b", "INT chief", "INT admin"]
            tabs at `shouldReturn` []
            started at `shouldReturnInAnyOrder` ["b", "chief --home", "admin --home"]

        scenario "ends a loop that waits to start its server again" $ \base -> do
            let at = looped base
            writeFile (at.fakes </> "broken-b") ""
            factory at {upSeconds = 1} ["start", "b"] `endsWith` 1

            factory at ["stop", "b"] `endsWith` 0

            length <$> tabs at `shouldReturn` 2

        scenario "ends an agent that was relayed in the folder" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            byHand at "b" "agent-relay" ["tab", "file", "ticket"]

            factory at ["stop", "b"] `endsWith` 0

            signals at `shouldReturn` ["INT b", "INT b"]

        scenario "keeps the server of the folder it is called from, and says so" $ \at -> do
            factory at ["start", "it's a", "b"] `endsWith` 0

            ran <- factory at {from = at.from </> "b"} ["stop"]

            ran.code `shouldBe` 0
            ended <- signals at
            ended `shouldNotContain` ["INT b"]
            ended `shouldContain` ["INT it's a"]
            Text.unlines ran.err `shouldSatisfy` Text.isInfixOf "left running"

        scenario "keeps an agent the user started by hand, and says so" $ \at -> do
            byHand at "b" "agent" []

            ran <- factory at ["stop"]

            ran.code `shouldBe` 0
            signals at `shouldReturn` []
            Text.unlines ran.err `shouldSatisfy` Text.isInfixOf "as you started it by hand"

        scenario "ends chief's agents in tmux, but not admin's" $ \at -> do
            inTmux at "chief-12"
            inTmux at "chief-admin"

            factory at ["stop"] `endsWith` 0

            signals at `shouldReturn` ["INT b"]
            doesFileExist (at.sockets </> "chief-admin") `shouldReturn` True

        scenario "names an agent of chief's it leaves in the named folder" $ \at -> do
            inTmux at "chief-12"

            ran <- factory at ["stop", "b"]

            ran.code `shouldBe` 0
            signals at `shouldReturn` []
            Text.unlines ran.err
                `shouldSatisfy` allIn ["an agent in tmux still runs in ", "/b\n"]

        scenario "names an agent whose folder is gone" $ \at -> do
            inTmux at "chief-12"
            removeDirectoryRecursive (at.from </> "b")

            ran <- factory at ["stop"]

            ran.code `shouldBe` 0
            signals at `shouldReturn` []
            Text.unlines ran.err
                `shouldSatisfy` Text.isInfixOf "an agent in tmux still runs, in a folder git does not know"

        scenario "fails for a server whose folder is gone, and names it" $ \at -> do
            servesGoneFolder at

            ran <- factory at ["stop"]

            ran.code `shouldBe` 1
            signals at `shouldReturn` []
            Text.unlines ran.err
                `shouldSatisfy` Text.isInfixOf "a server still runs, in a folder git does not know\n"

        scenario "names a relayed agent it keeps in the folder it is called from" $ \at -> do
            byHand at "b" "agent-relay" ["tab", "file", "ticket"]

            ran <- factory at {from = at.from </> "b"} ["stop", at.from </> "b"]

            ran.code `shouldBe` 0
            signals at `shouldReturn` []
            Text.unlines ran.err
                `shouldSatisfy` allIn ["left running", "an agent in a tab of its own in ", "/b\n"]

    describe "restart" $ do
        scenario "ends each server before it opens the new one" $ \at -> do
            factory at ["start", "b"] `endsWith` 0

            factory at ["restart"] `endsWith` 0

            filter (`elem` ["start b", "INT b"])
                <$> logged at
                `shouldReturn` ["start b", "INT b", "start b"]
            signals at `shouldReturnInAnyOrder` ["INT b", "INT chief", "INT admin"]

        scenario "leaves admin's server alone when told to" $ \at -> do
            factory at ["start", "b"] `endsWith` 0

            factory at ["restart", "--spare-admin"] `endsWith` 0

            signals at `shouldReturnInAnyOrder` ["INT b", "INT chief"]

        scenario "ends nothing when the backend refuses" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            writeFile (at.fakes </> "unready") ""

            factory at ["restart"] `endsWith` 1

            signals at `shouldReturn` []

        scenario "opens each folder of a repository that had a server" $ \at -> do
            servesTwice at

            factory at ["restart"] `endsWith` 0

            started at `shouldReturnInAnyOrder` ["b", "b-tree", "b", "b-tree"]

        scenario "tells which folder of a repository did not come up" $ \at -> do
            servesTwice at
            -- Not a broken one: the healthy one would share its short limit.
            writeFile (at.fakes </> "brief-b-tree") ""

            ran <- factory at ["restart"]

            ran.code `shouldBe` 1
            notUp ran `shouldBe` ["b-tree"]

        scenario "fails for a server whose folder is gone, and names it" $ \at -> do
            servesGoneFolder at

            ran <- factory at ["restart"]

            ran.code `shouldBe` 1
            signals at `shouldReturn` []
            Text.unlines ran.err
                `shouldSatisfy` Text.isInfixOf
                    "a server still runs, in a folder git does not know, on the old version\n"

        scenario "names a relayed agent it leaves on the old version" $ \at -> do
            byHand at "b" "agent-relay" ["tab", "file", "ticket"]

            ran <- factory at ["restart"]

            ran.code `shouldBe` 0
            signals at `shouldReturn` []
            Text.unlines ran.err
                `shouldSatisfy` allIn
                    ["an agent in a tab of its own still runs in ", "/b, on the old version\n"]

    describe "status" $ do
        scenario "lists what runs, and what is off but on the list" $ \at -> do
            factory at ["start", "it's a", "b"] `endsWith` 0
            factory at ["stop"] `endsWith` 0
            byHand at "b" "agent" ["serve"]

            ran <- factory at ["status"]

            ran.code `shouldBe` 0
            sort
                [ (Text.takeWhile (/= ' ') line, Text.takeWhileEnd (/= '/') line)
                | line <- init ran.out
                ]
                `shouldBe` [("off", "admin"), ("off", "chief"), ("off", "it's a"), ("runs", "b")]
            last ran.out `shouldBe` "free disk space       42 GB"
            ran.err `shouldBe` []

        scenario "warns of a battery and of updates that come by themselves" $ \at -> do
            system at "pmset" ["echo \"Now drawing from 'Battery Power'\""]
            system at "defaults" ["echo 1"]

            ran <- factory at ["status"]

            ran.code `shouldBe` 0
            map (Text.take 40) ran.err
                `shouldBe` [ "kategory-factory: warning: this computer"
                           , "kategory-factory: warning: macOS install"
                           ]

    describe "add" $ do
        scenario
            "clones into the folder it is called from, without HERDR, and starts nothing"
            $ \at -> do
                let new = at.from </> "new"
                createDirectoryIfMissing True new

                factory at {repo = outsideHerdr at.repo, from = new} ["add", at.from </> "b"]
                    `endsWith` 0

                doesFileExist (new </> "b" </> ".git" </> "HEAD") `shouldReturn` True
                logged at `shouldReturn` []

        scenario "fails with git's own words" $ \at -> do
            ran <- factory at ["add", at.from </> "nowhere"]

            ran.code `shouldBe` 1
            ran.err `shouldSatisfy` any ("fatal: " `Text.isPrefixOf`)

    describe "update" $ do
        scenario "restarts all but admin with the new version's program" $ \at -> do
            inProfile at ["old"] ["new"]
            factory at ["start", "b"] `endsWith` 0

            factory at ["update"] `endsWith` 0

            upgrades at `shouldReturn` ["upgrade --refresh factory"]
            filter ("new " `Text.isPrefixOf`)
                <$> logged at
                `shouldReturn` ["new restart --spare-admin"]
            signals at `shouldReturnInAnyOrder` ["INT b", "INT chief"]

        scenario "restarts nothing when nothing is newer" $ \at -> do
            inProfile at ["old"] ["old"]
            factory at ["start", "b"] `endsWith` 0

            factory at ["update"] `endsWith` 0

            upgrades at `shouldReturn` ["upgrade --refresh factory"]
            signals at `shouldReturn` []

        scenario "restarts nothing when Nix fails" $ \at -> do
            inProfile at ["old"] ["new"]
            factory at ["start", "b"] `endsWith` 0
            writeFile (at.fakes </> "no-upgrade") ""

            factory at ["update"] `endsWith` 1

            signals at `shouldReturn` []

        scenario
            "refuses when the user's profile does not hold it, and says how to update"
            $ \at -> do
                inProfile at ["new"] ["new"]

                ran <- factory at ["update"]

                ran.code `shouldBe` 1
                Text.unlines ran.err
                    `shouldSatisfy` Text.isInfixOf "such as in your NixOS or Home Manager configuration"
                upgrades at `shouldReturn` []

        scenario "refuses when its entry in the profile is from no flake" $ \at -> do
            inProfile at ["old"] ["old"]
            profileHolds at "profile.json" [entryOf at ["old"]]

            ran <- factory at ["update"]

            ran.code `shouldBe` 1
            Text.unlines ran.err
                `shouldSatisfy` Text.isInfixOf "such as in your NixOS or Home Manager configuration"
            upgrades at `shouldReturn` []

    describe "an unclear answer of HERDR about a pane" $
        scenario "stops each command before it changes anything" $ \at -> do
            factory at ["start", "b"] `endsWith` 0
            before <- (,) <$> tabs at <*> started at
            writeFile (at.fakes </> "unclear") ""

            for_ [["start", "it's a"], ["stop", "b"], ["restart"]] $ \command ->
                factory at command `endsWith` 1

            (,) <$> tabs at <*> started at `shouldReturn` before
            signals at `shouldReturn` []
            savedNames at `shouldReturn` ["b"]

    describe "outside HERDR" $
        scenario "refuses each command but add, and does nothing" $ \at ->
            for_ [["start", "b"], ["stop"], ["restart"], ["status"], ["update"]] $ \command -> do
                ran <- factory at {repo = outsideHerdr at.repo} command

                ran.code `shouldBe` 1
                length ran.err `shouldBe` 1
                logged at `shouldReturn` []

-- What a scenario starts from.

data At = At
    { repo :: Repo
    , factoryBin :: FilePath
    , from :: FilePath
    -- ^ Where it is called: the folder above the repositories.
    , fakes :: FilePath
    , sockets :: FilePath
    , launcher :: [FilePath]
    , upSeconds, endSeconds :: Int
    }

inFactory :: FilePath -> (At -> IO ()) -> Repo -> IO ()
inFactory factoryBin act repo = do
    user <- getEffectiveUserID
    path <- getEnv "PATH"
    let fakes = repo.root </> "fakes"
        tmux = repo.root </> "tmux"
        from = repo.root </> "repos"
        sockets = tmux </> ("tmux-" <> show user)
        inHerdr =
            exporting "HERDR_BIN_PATH" (fakes </> "herdr")
                . exporting "HERDR_PANE_ID" "caller"
                . exporting "TMUX_TMPDIR" tmux
                . exporting "FAKES" fakes
                . exporting "PATH" (bin fakes <> ":" <> path)
                $ outsideHerdr repo
        at =
            At
                { repo = inHerdr
                , factoryBin
                , from
                , fakes
                , sockets
                , launcher = [fakes </> "agent", "serve"]
                , upSeconds = 60
                , endSeconds = 60
                }
    for_
        [fakes </> "panes" </> "caller", bin fakes, sockets, from]
        (createDirectoryIfMissing True)
    for_ ["it's a", "b"] $ \name -> git repo ["init", "-q", from </> name]
    for_
        [ ("herdr", fakeHerdr)
        , ("agent", fakeAgent)
        , ("agent-loop", fakeLoop)
        , ("agent-relay", fakeRelay)
        , ("tmux", fakeTmux)
        , ("inside", fakeInside)
        , ("prepare", fakePrepare)
        ]
        $ \(name, script) -> writeScript (fakes </> name) script
    system at "df" ["printf 'head\\ndisk 100 50 41015626 54%% /\\n'"]
    system at "pmset" ["echo \"Now drawing from 'AC Power'\""]
    system at "defaults" ["exit 1"]
    act at `finally` allEnd at

{- | A program of the system's, in front of the real one: no test asks this
computer about itself.
-}
system :: At -> String -> [String] -> IO ()
system at name = writeScript (bin at.fakes </> name)

bin :: FilePath -> FilePath
bin = (</> "bin")

-- | No variable of a HERDR or tmux this spec may itself run in.
outsideHerdr :: Repo -> Repo
outsideHerdr = withoutVariables ["HERDR_", "TMUX"]

-- | The fake agents watch for this file, so none outlives its test.
allEnd :: At -> IO ()
allEnd at = do
    writeFile (at.fakes </> "over") ""
    eventually "all fake agents end" $ do
        living <- marks at
        pure (guard (null living))

-- | Its servers run under the program that starts each again when it ends.
looped :: At -> At
looped at = at {launcher = (at.fakes </> "agent-loop") : at.launcher}

factory :: At -> [String] -> IO Ran
factory at command = withTempFile at.fakes "data.json" $ \file handle -> do
    hClose handle
    writeData at file
    ranToFile
        at.from
        at.repo.env
        ""
        at.factoryBin
        (["--data", file, "--self", version at "old"] <> command)

{- | The user's Nix profile holds these versions, and an upgrade puts those there.
The program of each says its version, and is then the real one.
-}
inProfile :: At -> [FilePath] -> [FilePath] -> IO ()
inProfile at now next = do
    writeData at (at.fakes </> "data.json")
    for_ ["old", "new"] $ \name -> do
        createDirectoryIfMissing True (takeDirectory (version at name))
        writeScript
            (version at name)
            [ "echo \"" <> name <> " $*\" >>\"$FAKES/log\""
            , "exec '"
                <> at.factoryBin
                <> "' --data \"$FAKES/data.json\" --self \"$0\" \"$@\""
            ]
    for_ [("profile.json", now), ("upgraded.json", next)] $ \(file, names) ->
        profileHolds
            at
            file
            ["originalUrl" .= ("github:owner/factory" :: Text), entryOf at names]
    system
        at
        "nix"
        [ "set -eu"
        , "[ \"$1 $2 $3\" = '--extra-experimental-features nix-command flakes profile' ]; shift 3"
        , "case \"$*\" in"
        , "'list --json') cat \"$FAKES/profile.json\" ;;"
        , "'upgrade '*)"
        , "  echo \"$*\" >>\"$FAKES/upgrades\""
        , "  [ ! -e \"$FAKES/no-upgrade\" ]"
        , "  cp \"$FAKES/upgraded.json\" \"$FAKES/profile.json\" ;;"
        , "*) exit 2 ;;"
        , "esac"
        ]

-- | The profile's entry @factory@, beside one of another program.
profileHolds :: At -> FilePath -> [Pair] -> IO ()
profileHolds at file factoryEntry =
    encodeFile (at.fakes </> file) $
        object
            [ "version" .= (3 :: Int)
            , "elements"
                .= object
                    [ "factory" .= object factoryEntry
                    , "another" .= object ["storePaths" .= [at.fakes]]
                    ]
            ]

-- | Without the URL that only an entry from a flake has.
entryOf :: At -> [FilePath] -> Pair
entryOf at names =
    "storePaths" .= map (takeDirectory . takeDirectory . version at) names

version :: At -> FilePath -> FilePath
version at name = at.fakes </> name </> "bin" </> "kategory-factory"

upgrades :: At -> IO [Text]
upgrades at = linesOf (at.fakes </> "upgrades")

writeData :: At -> FilePath -> IO ()
writeData at file =
    encodeFile file $
        object
            [ "names"
                .= object
                    [ "agents" .= ["agent" :: Text]
                    , "serve" .= ("serve" :: Text)
                    , "remoteFlag" .= ("--remote" :: Text)
                    , "loop" .= ("agent-loop" :: Text)
                    , "relay" .= ("agent-relay" :: Text)
                    ]
            , "inside" .= [at.fakes </> "inside"]
            , "prepare" .= (at.fakes </> "prepare")
            , "launcher" .= at.launcher
            , "ownFolders"
                .= object
                    [ "folder" .= ownFolder
                    , "chief" .= ("chief" :: Text)
                    , "admin" .= ("admin" :: Text)
                    ]
            , "homeFlags" .= ["--home" :: Text]
            , "tmux"
                .= object
                    [ "program" .= (at.fakes </> "tmux")
                    , "prefixes" .= ["chief-" :: Text]
                    , "except" .= ["chief-admin" :: Text]
                    ]
            , "seconds"
                .= object ["up" .= at.upSeconds, "steady" .= (0 :: Int), "end" .= at.endSeconds]
            ]

-- | A new worktree of this repository, in a folder beside it.
worktree :: At -> FilePath -> FilePath -> IO ()
worktree at name new = do
    inRepository ["commit", "-q", "--allow-empty", "-m", "first"]
    inRepository ["worktree", "add", "-q", at.from </> new]
  where
    inRepository arguments = git at.repo (["-C", at.from </> name] <> arguments)

-- | The user serves @b@ and a worktree of it, each in a tab of its own.
servesTwice :: At -> IO ()
servesTwice at = do
    worktree at "b" "b-tree"
    for_ ["b", "b-tree"] $ \name -> byHand at name "agent" ["serve"]

-- | The user serves @b@, whose folder is deleted meanwhile.
servesGoneFolder :: At -> IO ()
servesGoneFolder at = do
    byHand at "b" "agent" ["serve"]
    removeDirectoryRecursive (at.from </> "b")

-- | In a tab of the user's own, whose folder is this repository.
byHand :: At -> FilePath -> FilePath -> [String] -> IO ()
byHand at name program arguments = do
    let pane = "user-" <> name
        call = ranToFile at.from at.repo.env "" (at.fakes </> "herdr")
    createDirectoryIfMissing True (at.fakes </> "panes" </> pane)
    writeFile (at.fakes </> "panes" </> pane </> "cwd") (at.from </> name)
    call
        ["pane", "run", pane, unwords (("\"$FAKES/" <> program <> "\"") : arguments)]
        `endsWith` 0
    appears (at.fakes </> "panes" </> pane </> "program")

-- | An agent in @b@ whose tmux server has this socket.
inTmux :: At -> FilePath -> IO ()
inTmux at socket = do
    ranToFile
        (at.from </> "b")
        (("MARK", at.sockets </> socket) : at.repo.env)
        ""
        (at.fakes </> "herdr")
        ["detach"]
        `endsWith` 0
    appears (at.sockets </> socket)

appears :: FilePath -> IO ()
appears file = eventually (file <> " is there") (guard <$> doesFileExist file)

-- What a scenario leaves.

endsWith :: IO Ran -> Int -> IO ()
endsWith run code = do
    ran <- run
    unless (ran.code == code) . expectationFailure $
        "exit code " <> show ran.code <> ", not " <> show code <> ": " <> show ran.err

shouldReturnInAnyOrder :: IO [Text] -> [Text] -> IO ()
shouldReturnInAnyOrder look expected = look >>= (`shouldMatchList` expected)

allIn :: [Text] -> Text -> Bool
allIn parts whole = all (`Text.isInfixOf` whole) parts

home :: At -> FilePath
home at = at.repo.root </> ownFolder

ownFolder :: FilePath
ownFolder = ".factory"

savedList :: At -> IO [Text]
savedList at = Text.lines <$> TextIO.readFile (home at </> "repos")

savedNames :: At -> IO [Text]
savedNames at = map (Text.takeWhileEnd (/= '/')) <$> savedList at

-- | What the fakes were asked, in order.
logged :: At -> IO [Text]
logged at = linesOf (at.fakes </> "log")

linesOf :: FilePath -> IO [Text]
linesOf file = do
    there <- doesFileExist file
    if there then Text.lines <$> TextIO.readFile file else pure []

started :: At -> IO [Text]
started at = foldMap (maybe [] pure . Text.stripPrefix "start ") <$> logged at

-- | The folder's name of each server it says did not come up.
notUp :: Ran -> [Text]
notUp ran =
    [ Text.takeWhileEnd (/= '/') (fst (Text.breakOn ". Its tab" line))
    | line <- ran.err
    , "did not come up" `Text.isInfixOf` line
    ]

-- | The signal that ended each agent, and its folder's name.
signals :: At -> IO [Text]
signals at =
    filter (\line -> any (`Text.isPrefixOf` line) ["INT ", "TERM "]) <$> logged at

-- | The tabs the factory opened and that are still there.
tabs :: At -> IO [FilePath]
tabs at = filter ("tab-" `isPrefixOf`) <$> listDirectory (at.fakes </> "panes")

marks :: At -> IO [FilePath]
marks at = do
    panes <-
        foldMap
            (\pane -> map ((at.fakes </> "panes" </> pane) </>) ["program", "parent"])
            <$> listDirectory (at.fakes </> "panes")
    detached <- map (at.sockets </>) <$> listDirectory at.sockets
    filterM doesFileExist (panes <> detached)

-- The fakes. A mark holds a program's pid, folder and argv, and is there while it runs.

{- | HERDR 0.9.5 as far as the factory calls it. Each pane is a folder. A shell
types the command, and its tab closes once the shell exits. With the file
@unclear@ it cannot tell what a pane runs.
-}
fakeHerdr :: [String]
fakeHerdr =
    [ "set -eu"
    , "panes=$FAKES/panes"
    , "case \"$1 ${2:-}\" in"
    , "'pane list')"
    , "  printf '{\"result\":{\"panes\":['; sep="
    , "  for pane in \"$panes\"/*; do printf '%s{\"pane_id\":\"%s\"}' \"$sep\" \"${pane##*/}\"; sep=,; done"
    , "  printf ']}}' ;;"
    , "'pane get')"
    , "  printf '{\"result\":{\"pane\":{\"pane_id\":\"%s\",\"workspace_id\":\"w1\"}}}' \"$3\" ;;"
    , "'pane process-info')"
    , "  [ ! -e \"$FAKES/unclear\" ] || { echo '{\"error\":{\"code\":\"internal_error\",\"message\":\"no\"}}' >&2; exit 1; }"
    , "  pane=$panes/$4; cwd="
    , "  shown() {"
    , "    printf '%s{\"pid\":%s,\"cwd\":\"%s\",\"argv\":[%s]}' \"$sep\" \"$pid\" \"$cwd\" \"$argv\"; sep=,"
    , "  }"
    , "  group=$(cat \"$pane/group\" 2>/dev/null) || group=null"
    , "  sep="
    , "  found=$(for file in parent program; do"
    , "    { read -r pid && read -r cwd && read -r argv; } <\"$pane/$file\" && shown"
    , "  done 2>/dev/null) || :"
    , "  [ -d \"$pane\" ] || { echo '{\"error\":{\"code\":\"pane_not_found\",\"message\":\"gone\"}}' >&2; exit 1; }"
    , "  printf '{\"result\":{\"process_info\":{\"pane_id\":\"%s\"' \"$4\""
    , "  [ -z \"$found\" ] || printf ',\"foreground_process_group_id\":%s,\"foreground_processes\":[%s]' \"$group\" \"$found\""
    , "  printf '}}}'"
    , -- One that is brief ends between this look and the next.
      "  cwd=$(cat \"$pane/cwd\" 2>/dev/null) || :"
    , "  if [ -e \"$FAKES/brief-${cwd##*/}\" ] && [ -e \"$pane/program\" ]; then"
    , "    : >\"$pane/seen\"; while [ -e \"$pane/program\" ]; do sleep 0.1; done"
    , "  fi ;;"
    , "'tab create')"
    , "  [ ! -e \"$FAKES/tabless-${6##*/}\" ] || { echo 'no tab' >&2; exit 1; }"
    , "  n=1; while [ -e \"$FAKES/made-$n\" ]; do n=$((n + 1)); done"
    , "  : >\"$FAKES/made-$n\"; mkdir \"$panes/tab-$n\""
    , "  printf '%s' \"$6\" >\"$panes/tab-$n/cwd\""
    , "  printf '{\"result\":{\"root_pane\":{\"pane_id\":\"tab-%s\"}}}' \"$n\" ;;"
    , "'pane run')"
    , "  pane=$panes/$3"
    , "  export MARK=\"$pane/program\" TYPED=\"$4\" PANE=\"$pane\""
    , "  cd \"$(cat \"$pane/cwd\")\""
    , -- Job control gives it a process group of its own, as a terminal does.
      "  set -m"
    , "  sh -c 'trap : INT TERM; echo $$ >\"$PANE/group\"; (trap : INT TERM; eval \"$TYPED\"; exit 9); if [ $? = 9 ]; then rm -f \"$MARK\" \"$PANE/parent\"; else mv \"$PANE\" \"$FAKES/closed-$$\"; fi' >/dev/null 2>&1 </dev/null & ;;"
    , "'detach ')"
    , "  set -m"
    , "  \"$FAKES/agent\" >/dev/null 2>&1 </dev/null & ;;"
    , "*) echo \"unknown: $*\" >&2; exit 2 ;;"
    , "esac"
    ]

{- | It runs until a signal. @deaf-<folder>@ makes it ignore SIGINT,
@broken-<folder>@ makes it fail, and @brief-<folder>@ once HERDR showed it.
-}
fakeAgent :: [String]
fakeAgent =
    [ "name=${PWD##*/}"
    , "[ ! -e \"$FAKES/broken-$name\" ] || exit 1"
    , "ended() { echo \"$1 $name\" >>\"$FAKES/log\"; [ -n \"${PANE:-}\" ] || rm -f \"$MARK\"; exit 0; }"
    , "trap 'ended INT' INT; trap 'ended TERM' TERM"
    , "[ ! -e \"$FAKES/deaf-$name\" ] || trap : INT"
    , "argv=\"\\\"$0\\\"\"; for word; do argv=\"$argv,\\\"$word\\\"\"; done"
    , "if [ \"${1:-}\" = serve ]; then"
    , -- Its name is the folder's: what follows are the flags of a home.
      "  shift; [ \"${1:-}\" != --name ] || { [ \"$2\" = \"$name\" ] || exit 1; shift 2; }"
    , "  echo \"start $name${1:+ $*}\" >>\"$FAKES/log\""
    , "fi"
    , "printf '%s\\n' \"$$\" \"$PWD\" \"$argv\" >\"$MARK.new\"; mv \"$MARK.new\" \"$MARK\""
    , -- Ten minutes at most, for a suite that was killed.
      "n=0; while [ ! -e \"$FAKES/over\" ] && [ $((n += 1)) -lt 6000 ]; do"
    , "  [ -z \"${PANE:-}\" ] || [ ! -e \"$PANE/seen\" ] || exit 1"
    , "  sleep 0.1"
    , "done"
    , "[ -n \"${PANE:-}\" ] || rm -f \"$MARK\""
    ]

-- | It starts its server again until a signal, which the whole group gets.
fakeLoop :: [String]
fakeLoop =
    parentMark
        <> [ "trap 'exit 0' INT TERM"
           , "while [ ! -e \"$FAKES/over\" ]; do \"$@\"; rm -f \"$MARK\"; sleep 0.1; done"
           ]

-- | It has the tab while the agent it opened runs.
fakeRelay :: [String]
fakeRelay = parentMark <> ["\"$FAKES/agent\" --remote"]

-- | A script's argv starts with its shell.
parentMark :: [String]
parentMark =
    [ "argv=\"\\\"sh\\\",\\\"$0\\\"\"; for word; do argv=\"$argv,\\\"$word\\\"\"; done"
    , "printf '%s\\n' \"$$\" \"$PWD\" \"$argv\" >\"$PANE/parent.new\"; mv \"$PANE/parent.new\" \"$PANE/parent\""
    ]

-- | The one call the factory makes, to a server by its name.
fakeTmux :: [String]
fakeTmux =
    [ "[ \"$1 $3 $4 $5 $6\" = '-L list-panes -a -F #{pane_pid} #{pane_current_path}' ] || exit 2"
    , "case \"$2\" in */*) exit 2 ;; esac"
    , "{ read -r pid; read -r cwd; } <\"$TMUX_TMPDIR/tmux-$(id -u)/$2\"; echo \"$pid $cwd\""
    ]

fakeInside :: [String]
fakeInside = ["[ -n \"${HERDR_PANE_ID:-}\" ]"]

fakePrepare :: [String]
fakePrepare =
    [ "line=prepare; for folder; do line=\"$line ${folder##*/}\"; done"
    , "echo \"$line\" >>\"$FAKES/log\""
    , "[ ! -e \"$FAKES/unready\" ]"
    ]
