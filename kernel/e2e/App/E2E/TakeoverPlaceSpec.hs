-- | A takeover brings a run, with its branch, out of a worktree a Remote Control server removes.
module App.E2E.TakeoverPlaceSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import Data.Aeson (Value (Null))
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Directory (
    createDirectoryIfMissing,
    removeDirectoryRecursive,
    removeFile,
 )
import System.FilePath ((</>))
import Test.Hspec (
    Spec,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin hookBin -> describe "a takeover out of a bridge worktree" $ do
    it "moves the run and its branch while the predecessor's folder stands" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo
        before <- loggedTypes bin bridge
        next <- successor repo

        page <- resumes bin next run

        headOf next `shouldReturn` "task"
        headOf bridge `shouldReturn` "HEAD"
        revision bridge "HEAD" >>= (revision next "task" `shouldReturn`)
        (drop (length before) <$> loggedTypes bin next)
            `shouldReturn` ["worktree_moved", "taken_over", "last_page_out"]
        page `shouldSatisfy` (not . namesBridge)

    it "moves them out of a folder that is gone, by git's record of it" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo
        removeDirectoryRecursive bridge.work
        next <- successor repo

        _ <- resumes bin next run

        headOf next `shouldReturn` "task"
        runOf bin next `shouldReturn` run

    it "takes the draft PR's branch where git's record is gone too" $ \repo -> do
        (bridge, run) <- draftedInBridge bin repo
        git repo ["worktree", "remove", "--force", bridge.work]
        next <- successor repo

        _ <- resumes bin next run

        headOf next `shouldReturn` "feat"

    it "moves without a branch nothing names, and prints the switch" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo
        git repo ["worktree", "remove", "--force", bridge.work]
        next <- successor repo

        page <- resumes bin next run

        page `shouldContain` ["fix: clear that, then run git switch <its branch>"]
        git next ["switch", "-q", "task"]
        runOf bin next `shouldReturn` run

    it "stays while a file is in the branch's way, and the printed fix moves it" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo
        commitLine bridge
        next <- successor repo
        writeFile (next.work </> "change.txt") "mine\n"

        stayed <- resumes bin next run
        fromBridge <- headOf bridge
        removeFile (next.work </> "change.txt")
        moved <-
            succeeded =<< shellLine bin next (fixAfter "clear that, then run " stayed)

        fromBridge `shouldBe` "task"
        headOf next `shouldReturn` "task"
        moved `shouldSatisfy` (not . namesBridge)
        filter (== "taken_over") <$> loggedTypes bin next `shouldReturn` ["taken_over"]

    it "moves a run with no branch by its commit" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo
        commitLine bridge
        git bridge ["switch", "-q", "--detach"]
        next <- successor repo

        _ <- resumes bin next run

        headOf next `shouldReturn` "HEAD"
        revision bridge "HEAD" >>= (revision next "HEAD" `shouldReturn`)
        runOf bin next `shouldReturn` run

    it
        "stays where another live run holds the successor's worktree, and the fix moves it"
        $ \repo -> do
            (bridge, run) <- handedOverInBridge bin repo
            next <- successor repo
            _ <- startedIn bin next ["--notes", repo.root </> "other"]

            stayed <- resumes bin next run

            headOf bridge `shouldReturn` "task"
            viaNewWorktree bin repo next run stayed

    it "records a spawn in the new worktree once the draft PR is open" $ \repo -> do
        (_, run) <- draftedInBridge bin repo
        next <- successor repo
        _ <- resumes bin next run
        before <- logLines bin next

        spawnBound hookBin next Null "researcher" "a9"

        logLines bin next >>= (`shouldSatisfy` (> before))

    it "leaves the run in a relay worktree at the handover after" $ \repo -> do
        (_, run) <- handedOverInBridge bin repo
        next <- successor repo
        _ <- resumes bin next run
        _ <- called bin next contextHandover
        before <- loggedTypes bin next

        _ <- resumes bin (exporting "STATE_SESSION" "s2" next) run

        headOf next `shouldReturn` "task"
        (drop (length before) <$> loggedTypes bin next)
            `shouldReturn` ["taken_over", "last_page_out"]

    it "never switches the main checkout, and the printed fix moves the run" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo

        stayed <- resumes bin (asSuccessor repo) run

        headOf repo `shouldReturn` "feat"
        headOf bridge `shouldReturn` "task"
        viaNewWorktree bin repo repo run stayed

    it
        "moves a gone folder's run to the main checkout, its branch kept, and the fix checks it out"
        $ \repo -> do
            (bridge, run) <- handedOverInBridge bin repo
            removeDirectoryRecursive bridge.work

            page <- resumes bin (asSuccessor repo) run
            kept <- headOf repo
            _ <-
                succeeded
                    =<< shellLine
                        bin
                        repo
                        ( Text.replace
                            ", then "
                            " && "
                            (Text.replace "<dir>" "../fixed" (fixAfter "" page))
                        )

            kept `shouldBe` "feat"
            let added = repo {work = repo.root </> "fixed"}
            headOf added `shouldReturn` "task"
            runOf bin added `shouldReturn` run

    it "goes through after a kill left both worktrees on the branch" $ \repo -> do
        (bridge, run) <- handedOverInBridge bin repo
        next <- successor repo
        git next ["switch", "-q", "--ignore-other-worktrees", "task"]

        _ <- resumes bin next run

        traverse headOf [bridge, next] `shouldReturn` ["HEAD", "task"]
        runOf bin next `shouldReturn` run

-- | The printed @git worktree add@ run, then the takeover in that worktree, brings the run there.
viaNewWorktree :: FilePath -> Repo -> Repo -> Text -> [Text] -> IO ()
viaNewWorktree bin repo from run stayed = do
    let (add, resume) = Text.breakOn ", then in <dir> " (fixAfter "" stayed)
        added = (asSuccessor repo) {work = repo.root </> "fixed"}
    _ <-
        succeeded
            =<< shellLine bin from (Text.replace "<dir>" (Text.pack added.work) add)
    _ <-
        succeeded
            =<< shellLine bin added (Text.drop (Text.length ", then in <dir> ") resume)
    headOf added `shouldReturn` "task"
    runOf bin added `shouldReturn` run

-- | The worktree a server made for the run's lead, on branch @task@, and its run, handed over.
handedOverInBridge :: FilePath -> Repo -> IO (Repo, Text)
handedOverInBridge bin repo = do
    bridge <- worktreeAt repo (claudeWorktree repo.work "bridge-cse_x") "task"
    run <- startedIn bin bridge ["--notes", repo.notes, "--goal", "ship it"]
    _ <- called bin bridge contextHandover
    pure (bridge, run)

-- | The same once its draft PR is open, which the scripted @gh@ has on branch @feat@.
draftedInBridge :: FilePath -> Repo -> IO (Repo, Text)
draftedInBridge bin repo = do
    git repo ["switch", "-q", "main"]
    let bridge = repo {work = claudeWorktree repo.work "bridge-cse_x"}
    git repo ["worktree", "add", "-q", bridge.work, "feat"]
    _ <- drive bin bridge (Record ["fuel.set", "balanced"] : atImplement)
    _ <- called bin bridge ["record", "instructed", "goal", "ship it"]
    run <- runOf bin bridge
    _ <- called bin bridge contextHandover
    pure (bridge, run)

-- | The worktree the relay makes, detached, for the next session.
successor :: Repo -> IO Repo
successor repo = do
    let next = asSuccessor repo {work = claudeWorktree repo.work "relay-x"}
    createDirectoryIfMissing True (repo.work </> ".claude" </> "worktrees")
    next <$ git repo ["worktree", "add", "-q", "--detach", next.work, "main"]

asSuccessor :: Repo -> Repo
asSuccessor = exporting "STATE_SESSION" "s1"

resumes :: FilePath -> Repo -> Text -> IO [Text]
resumes bin repo run = called bin repo ["init", "--resume", Text.unpack run]

-- | The one printed fix, past these words.
fixAfter :: Text -> [Text] -> Text
fixAfter start =
    fromMaybe "no fix printed"
        . listToMaybe
        . mapMaybe (Text.stripPrefix ("fix: " <> start))

namesBridge :: [Text] -> Bool
namesBridge = any ("bridge-cse_x" `Text.isInfixOf`)

-- | The branch the worktree is on, @HEAD@ where detached.
headOf :: Repo -> IO Text
headOf repo = Text.strip . Text.pack <$> gitOut repo ["rev-parse", "--abbrev-ref", "HEAD"]
