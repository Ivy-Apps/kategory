{- | Where a relayed successor starts, by where its run's lead was launched: one
table over real git, a row per launch. It holds what @state relay successor@
answers, right or not: a row whose answer is wrong says so in its mark, so a
change of the rule shows as the rows it edits.

A path starts with @~@, the test's @$HOME@, which holds every folder of a row;
in an answer @RUN@ is the run's id.
-}
module App.E2E.RelayFolderSpec (spec) where

import App.E2E.Drive (contextHandover, relaySuccessor, relayWorktreeOf)
import App.E2E.Harness
import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Foldable (for_, traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Directory (
    canonicalizePath,
    createDirectoryIfMissing,
    createDirectoryLink,
    removeFile,
 )
import System.FilePath (takeFileName, (</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin ->
    describe
        "start a relayed successor by the folder its run's lead was launched in"
        $ for_ rows
        $ \row ->
            it (titled row) $ \temp -> do
                repo <- laidOut temp
                row.layout repo
                case answerOf row.today of
                    InitRefused -> refusesInit bin repo row
                    Starts dir -> do
                        (_, said) <- relayed bin hookBin repo row
                        said `shouldBe` row.why <> [successorDir dir]
                    StartsFresh top base -> do
                        (run, said) <- relayed bin hookBin repo row
                        said `shouldBe` row.why <> [successorDir (claudeWorktree top "relay-RUN")]
                        let fresh = relayWorktreeOf (within repo top) run
                        tip <- revision repo {work = fresh} base
                        revision repo {work = fresh} "HEAD" `shouldReturn` tip

-- | One launch: what stands before it, where the lead starts, and what becomes of that by the relay.
data Row = Row
    { name :: String
    , layout :: Layout
    , launch :: FilePath
    , run :: Run
    , since :: Layout
    -- ^ What happens between the handover and the relay.
    , why :: [Text]
    -- ^ The lines before the successor's folder, on what git could not do.
    , today :: Today
    }

-- | Folders and git state made in the test's home.
type Layout = Repo -> IO ()

-- | Which run the lead leads, by the worktree the run is at.
data Run
    = -- | A 10x run, in a repo of its own.
      TenX
    | EngineerAt FilePath

-- | What the relay answers now, and whether that is right.
data Today
    = Holds Answer
    | -- | To be fixed.
      WrongToday Answer
    | -- | Wrong, and staying so.
      KnownGap Answer

data Answer
    = -- | In this folder, which stood before.
      Starts FilePath
    | -- | In a new @relay-RUN@ worktree of the repo with this top, at this revision's commit.
      StartsFresh FilePath String
    | -- | No run starts there, so none is relayed.
      InitRefused

rows :: [Row]
rows =
    [ row "1 the root" mempty root (EngineerAt root) $
        Holds (Starts root)
    , row "2 the root" mempty root TenX $
        Holds (Starts root)
    , row "3 a worktree apart" (worktreeOf root apart) apart (EngineerAt apart) $
        Holds (Starts apart)
    , row "4 a worktree apart" (worktreeOf root apart) apart TenX $
        Holds (Starts apart)
    , row "5 a Claude Code worktree" (claudeIn root "side") side (EngineerAt side) $
        Holds (Starts side)
    , row "6 a Claude Code worktree" (claudeIn root "side") side TenX $
        Holds (Starts side)
    , row
        "7 another run's relay worktree"
        (claudeIn root "relay-old")
        old
        (EngineerAt old)
        $ Holds (Starts old)
    , row "8 another run's relay worktree" (claudeIn root "relay-old") old TenX $
        Holds (Starts old)
    , row "9 a bridge" bridged bridge (EngineerAt bridge) $
        Holds (StartsFresh root "origin/main")
    , row "10 a bridge" bridged bridge TenX $
        Holds (StartsFresh root "origin/main")
    , row "11 a bridge" (bridged <> worktreeOf root apart) bridge (EngineerAt apart) $
        Holds (Starts apart)
    , row "12 the root" (claudeIn root "side") root (EngineerAt side) $
        Holds (Starts root)
    , row "13 the 10x's own repo" mempty tenX TenX $
        Holds (Starts tenX)
    , row
        "14 a worktree in a 10x's repo"
        (ownRepo tenX <> worktreeOf root task)
        task
        (EngineerAt task)
        $ Holds (Starts task)
    , row "15 a folder of no repo" (folder "~/plain") "~/plain" TenX $
        Holds (Starts tenX)
    , row "16 a folder of no repo" (folder "~/plain") "~/plain" (EngineerAt "~/plain") $
        Holds InitRefused
    , later (removed side)
        . row "17 a Claude Code worktree, since removed" (claudeIn root "side") side TenX
        $ Holds (StartsFresh root "origin/main")
    , later (unlinked side)
        . row
            "18 a Claude Code worktree, since a plain folder"
            (claudeIn root "side")
            side
            TenX
        $ Holds (StartsFresh root "origin/main")
    , later (removed apart)
        . row "19 a worktree apart, since removed" (worktreeOf root apart) apart TenX
        $ KnownGap (Starts tenX)
    , later (removed apart)
        . row
            "20 a worktree apart, since removed"
            (worktreeOf root apart <> claudeIn root "side")
            apart
            (EngineerAt side)
        $ Holds (Starts side)
    , row
        "21 below a worktree apart"
        (worktreeOf root apart <> folder "~/apart/sub")
        "~/apart/sub"
        (EngineerAt apart)
        $ Holds (Starts apart)
    , row "22 below the root" (folder "~/work/sub") "~/work/sub" TenX $
        Holds (Starts root)
    , row
        "23 below a Claude Code worktree"
        (claudeIn root "side" <> folder (side </> "sub"))
        (side </> "sub")
        TenX
        $ Holds (Starts side)
    , row
        "24 below a bridge"
        (bridged <> folder (bridge </> "sub"))
        (bridge </> "sub")
        TenX
        $ Holds (StartsFresh root "origin/main")
    , row
        "25 below the root"
        (folder "~/work/sub" <> claudeIn root "side")
        "~/work/sub"
        (EngineerAt side)
        $ Holds (Starts side)
    , row "26 a link to the root" (link root "~/link") "~/link" TenX $
        Holds (Starts root)
    , row
        "27 a link to a worktree apart"
        (worktreeOf root apart <> link apart "~/link")
        "~/link"
        (EngineerAt apart)
        $ Holds (Starts apart)
    , row "28 a submodule" submodule "~/super/lib" (EngineerAt "~/super/lib") $
        Holds (Starts "~/super/lib")
    , row "29 a submodule" submodule "~/super/lib" TenX $
        Holds (Starts "~/super/lib")
    , row
        "30 below a submodule"
        (submodule <> folder "~/super/lib/sub")
        "~/super/lib/sub"
        TenX
        $ Holds (Starts "~/super/lib")
    , row
        "31 a worktree of a bare repo"
        bareRepo
        "~/proj/main"
        (EngineerAt "~/proj/main")
        $ Holds (Starts "~/proj/main")
    , row "32 a worktree of a bare repo" bareRepo "~/proj/main" TenX $
        Holds (Starts "~/proj/main")
    , row "33 the parent folder of a bare repo, no worktree" bareRepo "~/proj" TenX $
        Holds (Starts tenX)
    , row
        "34 a bridge in the parent folder of a bare repo"
        (bareRepo <> worktreeOf "~/proj/main" (bridgeIn "~/proj"))
        (bridgeIn "~/proj")
        TenX
        $ KnownGap (Starts tenX)
    , row "35 the root, on master" onMaster "~/mrepo" TenX $
        Holds (Starts "~/mrepo")
    , saying (noMainOf "~/mrepo")
        . row
            "36 a bridge, on master"
            (onMaster <> claudeIn "~/mrepo" "bridge-a")
            (bridgeIn "~/mrepo")
            TenX
        $ WrongToday (Starts tenX)
    , saying (noMainOf "~/mrepo")
        . row
            "37 a bridge, on master"
            (onMaster <> claudeIn "~/mrepo" "bridge-a")
            (bridgeIn "~/mrepo")
            (EngineerAt (bridgeIn "~/mrepo"))
        $ WrongToday (Starts (bridgeIn "~/mrepo"))
    , row
        "38 a folder of no repo but the home's"
        (ownRepo "~" <> folder "~/plain")
        "~/plain"
        TenX
        $ Holds (Starts tenX)
    , row "39 the home, a repo" (ownRepo "~") "~" TenX $
        Holds (Starts "~")
    , row
        "40 a link to the home, a repo"
        (ownRepo "~" <> link "~" "~/link")
        "~/link"
        TenX
        $ Holds (Starts tenX)
    , row "41 a link to a bridge" (bridged <> link bridge "~/link") "~/link" TenX $
        Holds (StartsFresh root "origin/main")
    , row
        "42 below a bridge"
        (bridged <> folder (bridge </> "sub"))
        (bridge </> "sub")
        (EngineerAt bridge)
        $ Holds (StartsFresh root "origin/main")
    , row
        "43 a link to the root"
        (link root "~/link" <> claudeIn root "side")
        "~/link"
        (EngineerAt side)
        $ Holds (Starts side)
    , row
        "44 a bridge, .claude a link"
        (folder "~/dotclaude" <> link "~/dotclaude" "~/work/.claude" <> bridged)
        bridge
        TenX
        $ Holds (StartsFresh root "origin/main")
    , row
        "45 a repo of its own inside a bridge"
        (bridged <> ownRepo (bridge </> "lib"))
        (bridge </> "lib")
        TenX
        $ Holds (Starts (bridge </> "lib"))
    , later (removed side)
        . row
            "46 below a Claude Code worktree, since removed"
            (claudeIn root "side" <> folder (side </> "sub"))
            (side </> "sub")
            TenX
        $ Holds (StartsFresh root "origin/main")
    , later offline
        . saying [startsAtLocal root "'~/offline' does not appear to be a git repository"]
        . row "47 a bridge, origin since offline" bridged bridge TenX
        $ Holds (StartsFresh root "origin/main")
    , row
        "48 a bridge, main cloned alone from an origin on develop"
        (cloneOfMain <> claudeIn "~/solo" "bridge-a")
        (bridgeIn "~/solo")
        TenX
        $ WrongToday (StartsFresh "~/solo" "origin/main")
    , row
        "49 below the root"
        (folder "~/work/sub" <> ownRepo "~/other")
        "~/work/sub"
        (EngineerAt "~/other")
        $ Holds (Starts root)
    ]
  where
    row name layout launch run today =
        Row {name, layout, launch, run, since = mempty, why = [], today}
    later since one = one {since}
    saying why one = one {why}
    apart = "~/apart"
    side = claudeWorktree root "side"
    old = claudeWorktree root "relay-old"
    bridge = bridgeIn root
    bridgeIn top = claudeWorktree top "bridge-a"
    bridged = claudeIn root "bridge-a"
    task = "~/.10x/run/worktrees/t1"
    offline = gitIn root ["remote", "set-url", "origin", "~/offline"]
    noMainOf top =
        [ startsAtLocal top "couldn't find remote ref main"
        , "relay worktree "
            <> relayOf top
            <> " not added: origin/main names no commit to start it at"
        ]
    startsAtLocal top failure =
        "relay worktree "
            <> relayOf top
            <> " starts at the local origin/main, as its fetch failed: git fetch --quiet origin main: fatal: "
            <> failure
    relayOf top = Text.pack (claudeWorktree top "relay-RUN")

titled :: Row -> String
titled row = row.name <> led <> mark
  where
    led = case row.run of
        TenX -> ", a 10x"
        EngineerAt dir -> ", an engineer at " <> dir
    mark = case row.today of
        Holds _ -> ""
        WrongToday _ -> " (wrong today)"
        KnownGap _ -> " (known gap)"

answerOf :: Today -> Answer
answerOf = \case
    Holds answer -> answer
    WrongToday answer -> answer
    KnownGap answer -> answer

successorDir :: FilePath -> Text
successorDir dir = "successor dir: " <> Text.pack dir

{- | The row's run started, its lead launched in the row's folder, handed over
and relayed: its id, and what the relay said after its own three lines, paths
and id as the table writes them.
-}
relayed :: FilePath -> FilePath -> Repo -> Row -> IO (Text, [Text])
relayed bin hookBin repo row = do
    traverse_ ($ repo) [ownRepo tenX | TenX <- [row.run]]
    let at = within repo (worktreeOfRun row.run)
    run <-
        initBound bin hookBin (within repo row.launch) Null at (initFlags repo row.run)
    _ <- called bin at contextHandover
    row.since repo
    said <- called bin at relaySuccessor
    pure
        ( run
        , map
            (Text.replace run "RUN" . Text.replace (Text.pack repo.root) "~")
            (drop 3 said)
        )

-- | No run starts in the row's folder.
refusesInit :: FilePath -> Repo -> Row -> IO ()
refusesInit bin repo row = do
    ran <-
        state
            bin
            (within repo (worktreeOfRun row.run))
            ("init" : initFlags repo row.run)
    ran.code `shouldBe` 2
    ran.err `shouldSatisfy` mentions "not inside a git work tree"

initFlags :: Repo -> Run -> [String]
initFlags repo = \case
    TenX -> ["--notes", home repo tenX, "--goal", "ship it", "--flow", "10x"]
    EngineerAt _ -> ["--notes", repo.notes, "--goal", "ship it"]

worktreeOfRun :: Run -> FilePath
worktreeOfRun = \case
    TenX -> tenX
    EngineerAt dir -> dir

-- | The repo most rows launch in: on branch @feat@, a commit ahead of origin's main.
root :: FilePath
root = "~/work"

-- | The 10x run's own repo, which is its worktree and its notes.
tenX :: FilePath
tenX = "~/.10x/run"

{- | The test's repo with its links resolved, as git names a folder, a commit
ahead of origin's main, so a worktree's commit tells which it started at.
-}
laidOut :: Repo -> IO Repo
laidOut temp = do
    resolved <- canonicalizePath temp.root
    let repo = temp {root = resolved, work = resolved </> "work"}
    gitIn root ["commit", "-q", "--allow-empty", "-m", "ahead"] repo
    gitIn "~/origin.git" ["symbolic-ref", "HEAD", "refs/heads/main"] repo
    pure repo

-- | Where Claude Code puts a worktree of this name in a repo.
claudeWorktree :: FilePath -> FilePath -> FilePath
claudeWorktree top name = top </> ".claude" </> "worktrees" </> name

claudeIn :: FilePath -> FilePath -> Layout
claudeIn top = worktreeOf top . claudeWorktree top

-- | A worktree of the repo at this top, on a new branch named after its folder.
worktreeOf :: FilePath -> FilePath -> Layout
worktreeOf top dir repo =
    void $ worktreeAt (within repo top) (home repo dir) (takeFileName dir)

folder :: FilePath -> Layout
folder dir repo = createDirectoryIfMissing True (home repo dir)

-- | A link to this folder, at this path.
link :: FilePath -> FilePath -> Layout
link target path repo = createDirectoryLink (home repo target) (home repo path)

-- | A repo of its own, with no commit.
ownRepo :: FilePath -> Layout
ownRepo dir = folder dir <> gitIn dir ["init", "-q"]

-- | @~/super/lib@, a submodule of @~/super@.
submodule :: Layout
submodule =
    ownRepo "~/super"
        <> gitIn
            "~/super"
            [ "-c"
            , "protocol.file.allow=always"
            , "submodule"
            , "--quiet"
            , "add"
            , "~/origin.git"
            , "lib"
            ]

-- | A bare repo @~/proj/.bare@, and its worktree @~/proj/main@ beside it.
bareRepo :: Layout
bareRepo =
    gitIn "~" ["clone", "-q", "--bare", "~/origin.git", "~/proj/.bare"]
        <> gitIn "~/proj/.bare" ["worktree", "add", "-q", "~/proj/main", "main"]

-- | @~/mrepo@, a clone of an origin whose one branch is master.
onMaster :: Layout
onMaster =
    gitIn "~" ["clone", "-q", "--bare", "~/origin.git", "~/master.git"]
        <> gitIn "~/master.git" ["branch", "-m", "main", "master"]
        <> gitIn "~" ["clone", "-q", "~/master.git", "~/mrepo"]

-- | @~/solo@, a clone that follows only main of an origin whose default is develop, a commit ahead.
cloneOfMain :: Layout
cloneOfMain =
    gitIn root ["push", "-q", "origin", "HEAD:refs/heads/develop"]
        <> gitIn "~/origin.git" ["symbolic-ref", "HEAD", "refs/heads/develop"]
        <> gitIn
            "~"
            ["clone", "-q", "--single-branch", "--branch", "main", "~/origin.git", "~/solo"]

-- | The root's worktree at this path removed, its folder with it.
removed :: FilePath -> Layout
removed dir = gitIn root ["worktree", "remove", "--force", dir]

-- | The worktree's link to its repo deleted, its folder left.
unlinked :: FilePath -> Layout
unlinked dir repo = removeFile (home repo dir </> ".git")

-- | Git in this folder, a path among its arguments as the table writes one.
gitIn :: FilePath -> [String] -> Layout
gitIn dir argv repo = git (within repo dir) (map (home repo) argv)

-- | The repo as seen from this folder.
within :: Repo -> FilePath -> Repo
within repo dir = repo {work = home repo dir}

-- | A path of the table on disk; any other word as it is.
home :: Repo -> FilePath -> FilePath
home repo = \case
    '~' : below -> repo.root <> below
    word -> word
