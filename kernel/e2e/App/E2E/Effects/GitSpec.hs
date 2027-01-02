{- | The worktrees a child run gets, the work and the lock an archive finds on
one, and the commits a review fetches, on a real repo, and the double the shell specs run on answering as git does.
-}
module App.E2E.Effects.GitSpec (spec) where

import App.E2E.Effects.TempRepo (commitIn, gitIn, headIn, writeIn)
import Control.Exception (IOException)
import Data.Bifunctor (bimap, first)
import Data.Either (isLeft)
import Data.Foldable (for_, traverse_)
import Data.Functor (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Effectful (Eff, IOE, runEff, runPureEff, (:>))
import Effectful.Exception (try)
import Effectful.State.Static.Local (State, evalState)
import Facts.Review.Testlib.Fixtures (path)
import Shared.Effects.FileSystem (
    RoFileSystem,
    WrFileSystem,
    inDirectory,
    writeText,
 )
import Shared.Effects.Git (
    BranchAt (..),
    BranchUse (..),
    Cut (..),
    Fetch (..),
    Git,
    HeadAt (..),
    LocalWork (..),
    Lock (..),
    LockReason (..),
    Removal (..),
    Since (..),
    StartPoint (..),
    Unlock (..),
    blobText,
    branchNamed,
    defaultBranch,
    diffCounts,
    fetchCommit,
    fetchCommits,
    fileAt,
    findBranch,
    headBranch,
    headSha,
    listBlobs,
    localWork,
    lockAt,
    mergeBase,
    originTip,
    switchTo,
    toplevel,
    worktreeAdd,
    worktreeLock,
    worktreePlace,
    worktreePrune,
    worktreeRecord,
    worktreeRemove,
    worktreeUnlock,
 )
import Shared.Effects.Impl.FileSystem (runFileSystemIO)
import Shared.Effects.Impl.Git (runGitIO, runGitWithin)
import Shared.Stored.FilePath (FileAt (..), Path)
import Shared.Stored.GitTree (Listed (Listed), Mode (..))
import Shared.Stored.GitTree qualified as Adr (Spec (..))
import Shared.Stored.LineCounts (LineCounts (..), Lines (..))
import Shared.Stored.StepArtifact (Branch (..), Sha (..), shaText)
import Shared.Testlib.Doubles.FileSystem (Disk (..), runFileSystemInMemory)
import Shared.Testlib.Doubles.Git (
    Checkouts (..),
    OtherTops (..),
    Reach (..),
    Worktree (..),
    noCheckouts,
    noTrees,
    runGitScripted,
 )
import System.Directory (
    canonicalizePath,
    createFileLink,
    doesDirectoryExist,
    getPermissions,
    removeDirectoryRecursive,
    setOwnerExecutable,
    setPermissions,
 )
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (
    Spec,
    SpecWith,
    anyIOException,
    around,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldThrow,
 )

spec :: Spec
spec = describe "Shared.Effects.Git" $ do
    worktrees
    around withOrigin placements
    around withOrigin found
    around withRepo names
    around withOrigin fetches
    around withOrigin fetchesOfMany
    around withOrigin works
    around withRepo unlocks
    around withRepo filesAt
    around withRepo blobs
    around withRepo counts
    around withRepo merges

filesAt :: SpecWith Repo
filesAt = describe "fileAt" $ do
    it
        "answers as git does: lines with and without a last newline, an empty file, a directory, a path that is none"
        $ \repo -> do
            sha <- commitIn repo.work contents "files"
            let program :: (Git :> es) => Eff es [FileAt]
                program =
                    traverse
                        (fileAt sha . path)
                        ["a.txt", "dir/b.txt", "empty.txt", "dir", "dir/", "gone.txt"]

            real <- inRepo repo program

            real
                `shouldBe` inDoubleOn
                    (bare (Just sha))
                        { committed = [((sha, Text.pack file), Text.pack text) | (file, text) <- contents]
                        }
                    program
            real
                `shouldBe` [ Present ["one", "two", "three"]
                           , Present ["one", "two"]
                           , Present []
                           , Absent
                           , Absent
                           , Absent
                           ]

    it "throws at a commit the repo lacks" $ \repo ->
        inRepo repo (fileAt missing (path "a.txt"))
            `shouldThrow` anyIOException
  where
    contents =
        [("a.txt", "one\ntwo\nthree\n"), ("dir/b.txt", "one\ntwo"), ("empty.txt", "")]

blobs :: SpecWith Repo
blobs = describe "listBlobs" $ do
    it
        "answers as git does: exact names, a directory's own files, each once in tree order, sizes in bytes, the text of each"
        $ \repo -> do
            writeIn repo.work ("docs/adrs/0002-b.md", "# B \233t\233\n")
            sha <-
                commitIn repo.work (map (bimap Text.unpack Text.unpack) asciiFiles) "files"
            let files = ("docs/adrs/0002-b.md", "# B \233t\233\n") : asciiFiles
                program :: (Git :> es) => Eff es [(Path, Mode, Int, Text.Text)]
                program =
                    listBlobs
                        sha
                        ( Adr.Exact (path "CONTEXT.md")
                            :| [ Adr.Exact (path "GLOSSARY.md")
                               , Adr.Children (path "docs/adrs")
                               , Adr.Exact (path "docs/adrs/0001-a.md")
                               , Adr.Children (path "doc/adr")
                               , Adr.Exact (path ".adr-dir")
                               ]
                        )
                        >>= traverse (\(Listed at mode id' size) -> (at,mode,size,) <$> blobText id')

            real <- inRepo repo program

            real
                `shouldBe` inDoubleOn
                    (bare (Just sha)) {committed = [((sha, file), text) | (file, text) <- files]}
                    program
            real
                `shouldBe` [ (path ".adr-dir", Regular, 9, "docs/adr\n")
                           , (path "CONTEXT.md", Regular, 4, "ctx\n")
                           , (path "docs/adrs/0001-a.md", Regular, 4, "# A\n")
                           , (path "docs/adrs/0002-b.md", Regular, 10, "# B \233t\233\n")
                           ]

    it "lists nothing for a directory the commit lacks" $ \repo -> do
        let program :: (Git :> es) => Eff es [Listed]
            program = listBlobs repo.head (Adr.Children (path "docs/adr") :| [])

        real <- inRepo repo program

        real `shouldBe` []
        real `shouldBe` inDoubleOn (bare (Just repo.head)) program

    it "reads a symlink's and an executable's mode as git stores them" $ \repo -> do
        _ <- commitIn repo.work [("run.sh", "true\n")] "script"
        permissions <- getPermissions (repo.work </> "run.sh")
        setPermissions (repo.work </> "run.sh") (setOwnerExecutable True permissions)
        createFileLink "run.sh" (repo.work </> "link.sh")
        sha <- commitIn repo.work [] "modes"

        map (\(Listed _ mode _ _) -> mode)
            <$> inRepo
                repo
                (listBlobs sha (Adr.Exact (path "link.sh") :| [Adr.Exact (path "run.sh")]))
            `shouldReturn` [Symlink, Executable]

    it "throws at a commit the repo lacks" $ \repo ->
        inRepo
            repo
            (listBlobs missing (Adr.Exact (path "a.txt") :| []))
            `shouldThrow` anyIOException
  where
    asciiFiles =
        [ (".adr-dir", "docs/adr\n")
        , ("CONTEXT.md", "ctx\n")
        , ("README.md", "readme\n")
        , ("docs/adrs/0001-a.md", "# A\n")
        , ("docs/adrs/sub/0003-c.md", "# C\n")
        , ("docs/adrs.md", "not in the directory\n")
        ]

counts :: SpecWith Repo
counts = describe "diffCounts" $ do
    it
        "counts a rename as one file whatever diff.renames says, and a binary file and a lockfile as files of no line"
        $ \repo -> do
            base <-
                commitIn
                    repo.work
                    [("src/A.hs", "a\nb\nc\n"), ("src/B.hs", "x\ny\n"), ("logo.bin", "\0\1")]
                    "base"
            _ <- gitIn repo.work ["config", "diff.renames", "false"]
            _ <- gitIn repo.work ["mv", "src/B.hs", "src/C.hs"]
            head' <-
                commitIn
                    repo.work
                    [ ("src/A.hs", "a\nB\nc\nd\ne\n")
                    , ("logo.bin", "\0\2")
                    , ("flake.lock", "1\n2\n3\n")
                    ]
                    "change"

            inRepo repo (diffCounts (BaseCommit base) head')
                `shouldReturn` Right (LineCounts {files = 4, lines = Lines {added = 3, removed = 1}})

    it "fails as the double does from a base the repo lacks" $ \repo -> do
        let program :: (Git :> es) => Eff es (Either Text.Text LineCounts)
            program = diffCounts (OriginBranch (Branch "gone")) repo.head

        real <- inRepo repo program

        real `shouldBe` inDouble program

merges :: SpecWith Repo
merges = describe "mergeBase" $ do
    it
        "answers as git does: a fork point by ref and by sha, an ancestor, an orphan history, a base that names no commit"
        $ \repo -> do
            _ <- gitIn repo.work ["branch", "trunk"]
            feat <- commitIn repo.work [] "on feat"
            _ <- gitIn repo.work ["switch", "--quiet", "trunk"]
            trunk <- commitIn repo.work [] "on trunk"
            _ <- gitIn repo.work ["switch", "--quiet", "--orphan", "lone"]
            lone <- commitIn repo.work [] "unrelated"
            let asked =
                    [ (feat, Branch "trunk")
                    , (feat, Branch (shaText trunk))
                    , (feat, Branch (shaText repo.head))
                    , (lone, Branch "trunk")
                    , (feat, Branch "gone")
                    , (feat, Branch (Text.replicate 40 "f"))
                    ]
                program :: (Git :> es) => Eff es [Maybe Sha]
                program = traverse (uncurry mergeBase) asked

            real <- inRepo repo program

            real
                `shouldBe` inDoubleOn
                    (bare (Just lone))
                        { branch = Just (Branch "lone")
                        , history = [repo.head, feat, trunk]
                        , mergeBases = [(pair, repo.head) | pair <- take 3 asked]
                        }
                    program
            real
                `shouldBe` [Just repo.head, Just repo.head, Just repo.head, Nothing, Nothing, Nothing]

    it "throws at a commit the repo lacks" $ \repo ->
        inRepo
            repo
            (mergeBase missing (Branch (shaText repo.head)))
            `shouldThrow` anyIOException

fetches :: SpecWith Cloned
fetches = describe "fetchCommit" $ do
    it "brings a PR's head from origin's pull ref into the repo" $ \cloned -> do
        fetched <- inRepo cloned.repo (fetchCommit cloned.prHead (PullHead 7))

        fetched `shouldBe` Right ()
        gitIn cloned.repo.work ["cat-file", "-t", Text.unpack (shaText cloned.prHead)]
            `shouldReturn` "commit\n"

    it "lists a PR head's blobs only once fetched, as git does" $ \cloned -> do
        let listing :: (Git :> es) => Eff es [Listed]
            listing = listBlobs cloned.prHead (Adr.Exact (path "a.txt") :| [])
            program :: (Git :> es) => Eff es (Bool, [Listed])
            program = do
                before <- isLeft <$> try @IOException listing
                _ <- fetchCommit cloned.prHead (PullHead 7)
                (before,) <$> listing

        real <- inRepo cloned.repo program

        real `shouldBe` (True, [])
        real `shouldBe` inDoubleOn (clonedDouble cloned) program

    it
        "answers as git does: a commit here, one origin has, a missing pull ref, a pull ref past the commit, an unknown sha"
        $ \cloned -> do
            let program :: (Git :> es) => Eff es [Outcome]
                program =
                    traverse
                        (fmap outcome . uncurry fetchCommit)
                        [ (cloned.repo.head, ShaOnOrigin)
                        , (cloned.onBase, ShaOnOrigin)
                        , (cloned.prHead, PullHead 8)
                        , (cloned.prHead, PullHead 7)
                        , (missing, PullHead 7)
                        , (missing, ShaOnOrigin)
                        ]

            real <- inRepo cloned.repo program

            real `shouldBe` inDoubleOn (clonedDouble cloned) program
            real `shouldBe` [Done, Done, Refused, Done, Refused, Refused]

fetchesOfMany :: SpecWith Cloned
fetchesOfMany = describe "fetchCommits" $ do
    it "asks origin once for two missing commits, never once here" $ \cloned -> do
        let asked = cloned.repo.home <> "-asked"
            both = fetchCommits [cloned.onBase, cloned.prHead]
        writeFile asked ""
        uploadPack cloned ("echo asked >> " <> asked <> "; git-upload-pack")

        fetched <- inRepo cloned.repo both
        again <- inRepo cloned.repo both

        (fetched, again) `shouldBe` (Right (), Right ())
        readFile asked `shouldReturn` "asked\n"

    it "answers as git does, one commit origin lacks failing them all" $ \cloned -> do
        let program :: (Git :> es) => Eff es [Outcome]
            program =
                traverse
                    (fmap outcome . fetchCommits)
                    [ []
                    , [cloned.repo.head]
                    , [cloned.onBase, missing]
                    , [cloned.onBase, cloned.prHead]
                    ]
            double = (clonedDouble cloned) {onOrigin = [cloned.onBase, cloned.prHead]}

        real <- inRepo cloned.repo program

        real `shouldBe` inDoubleOn double program
        real `shouldBe` [Done, Done, Refused, Done]

    it "ends as an error where origin does not answer in time" $ \cloned -> do
        -- The comment sign cuts off the path git adds.
        uploadPack cloned "exec sleep 30 #"

        fetched <-
            runEff . runFileSystemIO . runGitWithin 1 . inDirectory cloned.repo.work $
                fetchCommits [cloned.onBase, cloned.prHead]

        fetched
            `shouldBe` Left
                ( "git fetch --quiet --no-write-fetch-head origin "
                    <> Text.unwords (map shaText [cloned.onBase, cloned.prHead])
                    <> ": no reply in 1 s"
                )
  where
    -- What git runs, by a shell, as origin's side of a fetch.
    uploadPack cloned command =
        void (gitIn cloned.repo.work ["config", "remote.origin.uploadpack", command])

-- | The double of the clone: origin serves its base commit by sha and its PR head as PR 7.
clonedDouble :: Cloned -> Worktree
clonedDouble cloned =
    (bare (Just cloned.repo.head))
        { origin = Just "/origin"
        , onOrigin = [cloned.onBase]
        , pullHeads = [(7, cloned.prHead)]
        }

works :: SpecWith Cloned
works = describe "localWork" $ do
    it "finds none in a clean worktree at a commit of origin's branch" $ \cloned -> do
        child <- childOf cloned

        workIn cloned child [] `shouldReturn` NoLocalWork

    it "holds a modified file" $ \cloned -> do
        _ <- commitIn cloned.repo.work [("a.txt", "one\n")] "a file"
        child <- childOf cloned
        writeFile (child </> "a.txt") "two\n"

        workIn cloned child [] `shouldReturn` Holds "it holds files:  M a.txt"

    it "holds an untracked file, whatever status.showUntrackedFiles says" $ \cloned -> do
        child <- childOf cloned
        _ <- gitIn child ["config", "status.showUntrackedFiles", "no"]
        writeFile (child </> "note.txt") "new\n"

        workIn cloned child [] `shouldReturn` Holds "it holds files: ?? note.txt"

    it "does not count an ignored file" $ \cloned -> do
        child <- childOf cloned
        writeFile (cloned.repo.work </> ".git" </> "info" </> "exclude") "*.log\n"
        writeFile (child </> "build.log") "built\n"

        workIn cloned child [] `shouldReturn` NoLocalWork

    it "holds a commit only a local branch and a tag reach" $ \cloned -> do
        child <- childOf cloned
        sha <- mineIn child
        _ <- gitIn child ["update-ref", "refs/tags/kept", "HEAD"]

        workIn cloned child []
            `shouldReturn` Holds
                ( "its HEAD holds commits no branch of origin or merged pull request reaches: "
                    <> shaText sha
                )

    it "finds none once the branch is pushed" $ \cloned -> do
        child <- childOf cloned
        _ <- mineIn child
        _ <- gitIn child ["push", "--quiet", "origin", "mine"]

        workIn cloned child [] `shouldReturn` NoLocalWork

    it "finds none when origin's branch moved on past HEAD" $ \cloned -> do
        child <- childOf cloned
        _ <- mineIn child
        _ <- gitIn child ["push", "--quiet", "origin", "mine"]
        _ <- gitIn child ["update-ref", "-d", "refs/remotes/origin/mine"]
        _ <- gitIn cloned.origin ["switch", "--quiet", "mine"]
        _ <- commitIn cloned.origin [] "updated on GitHub"

        workIn cloned child [] `shouldReturn` NoLocalWork

    it
        "holds a pushed commit whose branch origin deleted, unless it is a merged head or below one"
        $ \cloned -> do
            child <- childOf cloned
            below <- mineIn child
            merged <- commitIn child [] "more on mine"
            _ <- gitIn child ["push", "--quiet", "origin", "mine"]
            _ <- gitIn cloned.origin ["branch", "--quiet", "-D", "mine"]

            unmerged <- workIn cloned child []
            squashed <- workIn cloned child [merged]
            _ <- gitIn child ["reset", "--quiet", "--hard", Text.unpack (shaText below)]
            behind <- workIn cloned child [merged]

            map kind [unmerged, squashed, behind]
                `shouldBe` [Holds "", NoLocalWork, NoLocalWork]

    it "holds a commit made after the merged head" $ \cloned -> do
        child <- childOf cloned
        merged <- mineIn child
        _ <- commitIn child [] "after the merge"

        kind <$> workIn cloned child [merged] `shouldReturn` Holds ""

    it "tells a repo with no remote from an origin that does not answer" $ \cloned -> do
        child <- childOf cloned
        removeDirectoryRecursive cloned.origin

        silent <- workIn cloned child []
        _ <- gitIn child ["remote", "remove", "origin"]
        none <- workIn cloned child []

        (kind silent, none) `shouldBe` (Unreadable "", NoRemote)

    it "cannot tell with a merged head this repo lacks" $ \cloned -> do
        child <- childOf cloned

        kind <$> workIn cloned child [missing]
            `shouldReturn` Unreadable ""

    it
        "answers as the double does: pushed, unpushed, merged, an unknown head, untracked"
        $ \cloned -> do
            child <- childOf cloned
            pushed <- workIn cloned child []
            tip <- mineIn child
            ahead <- inRepo cloned.repo (inDirectory child (workSteps tip))

            let double :: Reach -> Eff Doubled a -> a
                double reach =
                    inDoubleOn
                        (clonedDouble cloned) {head = Just tip, reaches = Map.singleton "/work" reach}
            [pushed] `shouldBe` [double Pushed (localWork [])]
            ahead `shouldBe` double Unpushed (workSteps tip)
            ahead `shouldBe` [Holds "", NoLocalWork, Unreadable "", Holds ""]

-- | At an unpushed commit: with no merged head, with it merged, with one the repo lacks, then with an untracked file.
workSteps ::
    (Git :> es, RoFileSystem :> es, WrFileSystem :> es) => Sha -> Eff es [LocalWork]
workSteps tip = do
    clean <- traverse localWork [[], [tip], [missing]]
    writeText "note.txt" "untracked\n"
    dirty <- localWork [tip]
    pure (map kind (clean <> [dirty]))

-- | A linked worktree of the clone, detached at its HEAD's commit on origin's branch.
childOf :: Cloned -> IO FilePath
childOf cloned = do
    let child = placeIn cloned "w"
    tip <- headIn cloned.repo.work
    _ <- inRepo cloned.repo (worktreeAdd child tip)
    pure child

-- | A new branch @mine@ checked out there with one commit of its own.
mineIn :: FilePath -> IO Sha
mineIn child = do
    _ <- gitIn child ["switch", "--quiet", "-c", "mine"]
    commitIn child [] "on mine"

workIn :: Cloned -> FilePath -> [Sha] -> IO LocalWork
workIn cloned child = inRepo cloned.repo . inDirectory child . localWork

-- | The answer without git's words.
kind :: LocalWork -> LocalWork
kind = \case
    Holds _ -> Holds ""
    Unreadable _ -> Unreadable ""
    NoLocalWork -> NoLocalWork
    NoRemote -> NoRemote

unlocks :: SpecWith Repo
unlocks = describe "worktreeUnlock" $ do
    it
        "answers as the double does: our lock, once and again, another's, one with no reason, a main checkout, no worktree"
        $ \repo -> do
            let added :: (Git :> es) => FilePath -> Eff es ()
                added top = traverse_ (\name -> worktreeAdd (top </> name) repo.head) held
            inRepo repo (added (worktreesOf repo))
            lockHeld repo

            real <- inRepo repo (unlockSteps (worktreesOf repo))

            let double = inDoubleHeld repo (added "/state" >> unlockSteps "/state")
            real
                `shouldBe` [ Right Unlocked
                           , Right WasNotLocked
                           , Right (KeptLocked (Just (LockReason "chief of others")))
                           , Right (KeptLocked Nothing)
                           , Right WasNotLocked
                           , Right WasNotLocked
                           ]
            real `shouldBe` double

    it "reads each kind of lock as the double does, a deleted worktree's too" $ \repo -> do
        let asked :: (Git :> es) => FilePath -> Eff es [Either Text.Text Lock]
            asked top = traverse (lockAt . (top </>)) (held <> ["free", "none"])
            added :: (Git :> es) => FilePath -> Eff es ()
            added top = traverse_ (\name -> worktreeAdd (top </> name) repo.head) (held <> ["free"])
        inRepo repo (added (worktreesOf repo))
        lockHeld repo
        removeDirectoryRecursive (worktreesOf repo </> "ours")

        real <- inRepo repo (asked (worktreesOf repo))
        main' <- inRepo repo (lockAt repo.work)

        real
            `shouldBe` map
                Right
                [ LockedFor chief
                , LockedFor (LockReason "chief of others")
                , LockedNoReason
                , NotLocked
                , NotLocked
                ]
        main' `shouldBe` Right NotLocked
        real `shouldBe` inDoubleHeld repo (added "/state" >> asked "/state")

    it "unlocks one whose directory is gone, and leaves another's lock in place" $ \repo -> do
        let gone = repo.home </> "gone"
            theirs = repo.home </> "theirs"
        _ <- inRepo repo (worktreeAdd gone repo.head >> worktreeAdd theirs repo.head)
        _ <- gitIn repo.work ["worktree", "lock", "--reason", "chief", gone]
        _ <- gitIn repo.work ["worktree", "lock", "--reason", "theirs", theirs]
        removeDirectoryRecursive gone

        unlocked <- inRepo repo (traverse (worktreeUnlock chief) [gone, theirs])

        listed <- lines <$> gitIn repo.work ["worktree", "list", "--porcelain"]
        unlocked
            `shouldBe` [Right Unlocked, Right (KeptLocked (Just (LockReason "theirs")))]
        filter ((== "locked") . take 6) listed `shouldBe` ["locked theirs"]
  where
    held = ["ours", "theirs", "silent"]
    -- Locks each held worktree of the repo, 'inDoubleHeld' the same ones under @/state@.
    lockHeld :: Repo -> IO ()
    lockHeld repo =
        for_
            [ ("ours", ["--reason", "chief"])
            , ("theirs", ["--reason", "chief of others"])
            , ("silent", [])
            ]
            $ \(name, options) ->
                gitIn
                    repo.work
                    (["worktree", "lock"] <> options <> [worktreesOf repo </> name])

-- | The program on the double at the repo's HEAD, a worktree of each kind of lock under @/state@.
inDoubleHeld :: Repo -> Eff Doubled a -> a
inDoubleHeld repo = inDoubleLocked noCheckouts {locks} (bare (Just repo.head))
  where
    locks =
        Map.fromList
            [ ("/state/ours", Just chief)
            , ("/state/theirs", Just (LockReason "chief of others"))
            , ("/state/silent", Nothing)
            ]

chief :: LockReason
chief = LockReason "chief"

-- | Each kind of lock asked of once, ours twice, then the main checkout and no worktree.
unlockSteps ::
    (Git :> es) => FilePath -> Eff es [Either Text.Text Unlock]
unlockSteps dir = do
    ours <-
        traverse (worktreeUnlock chief . (dir </>)) ["ours", "ours", "theirs", "silent"]
    main' <- toplevel >>= either (pure . Left) (worktreeUnlock chief)
    none <- worktreeUnlock chief (dir </> "none")
    pure (ours <> [main', none])

worktrees :: Spec
worktrees = around withRepo $ do
    it
        "adds a worktree detached at the commit, its missing parents made, git's top inside it"
        $ \repo -> do
            let child = worktreesOf repo </> "r1"

            (added, top, branch) <-
                inRepo repo $
                    (,,)
                        <$> worktreeAdd child repo.head
                        <*> inDirectory child toplevel
                        <*> inDirectory child headBranch

            (added, top, branch) `shouldBe` (Right (), Right child, Nothing)
            inRepo repo (inDirectory child headSha) `shouldReturn` Just repo.head

    it
        "answers as git does: adds, refuses a taken path, removes from inside, refuses a gone one"
        $ \repo -> do
            real <- inRepo repo (lifecycle (worktreesOf repo </> "r1") repo.head)

            real `shouldBe` inDouble (lifecycle "/state/worktrees/r1" repo.head)

    it "adds a worktree again where one was deleted by hand, once pruned" $ \repo -> do
        let child = worktreesOf repo </> "r1"
        _ <- inRepo repo (worktreeAdd child repo.head)
        removeDirectoryRecursive child

        again <- inRepo repo (worktreeAdd child repo.head)
        pruned <- inRepo repo (worktreePrune >> worktreeAdd child repo.head)

        (either (const "refused") (const "added") again, pruned)
            `shouldBe` ("refused" :: String, Right ())
        doesDirectoryExist child `shouldReturn` True

    it
        "answers as git does: removes a clean worktree only if clean, never one holding an untracked or ignored file, which a forced removal takes"
        $ \repo -> do
            real <- inRepo repo (ifClean (worktreesOf repo) repo.head)

            real `shouldBe` inDouble (ifClean "/state/worktrees" repo.head)
            real `shouldBe` [Done, Refused, Refused, Done]

    it
        "keeps a worktree holding only ignored files, which plain git removes, if clean"
        $ \repo -> do
            let child = worktreesOf repo </> "ignored"
            _ <- inRepo repo (worktreeAdd child repo.head)
            writeFile (child </> ".gitignore") ".gitignore\n*.log\n"
            writeFile (child </> "build.log") "kept\n"

            removed <- inRepo repo (worktreeRemove child IfClean)

            outcome removed `shouldBe` Refused
            doesDirectoryExist child `shouldReturn` True

    it
        "keeps a worktree whose HEAD holds a commit no branch, tag or remote reaches, if clean"
        $ \repo -> do
            let child = worktreesOf repo </> "detached"
            _ <- inRepo repo (worktreeAdd child repo.head)
            _ <- commitIn child [] "only here"

            removed <- inRepo repo (worktreeRemove child IfClean)

            outcome removed `shouldBe` Refused
            doesDirectoryExist child `shouldReturn` True

    it "removes a worktree whose commits a branch reaches, if clean" $ \repo -> do
        let child = worktreesOf repo </> "branched"
        _ <- inRepo repo (worktreeAdd child repo.head)
        _ <- commitIn child [] "on a branch"
        _ <- gitIn child ["switch", "--quiet", "-c", "topic"]

        removed <- inRepo repo (worktreeRemove child IfClean)

        outcome removed `shouldBe` Done
        doesDirectoryExist child `shouldReturn` False

placements :: SpecWith Cloned
placements = describe "worktreePlace" $ do
    it
        "places a new branch at the tip origin's base has now, locked, tracking nothing"
        $ \cloned -> do
            let at = placeIn cloned "new"

            placed <-
                inRepo cloned.repo (worktreePlace chief at (NewBranch (cut "new" "main")))

            placed `shouldBe` Right ()
            headIn at `shouldReturn` cloned.onBase
            gitIn at ["for-each-ref", "--format=%(refname)|%(upstream)", "refs/heads/new"]
                `shouldReturn` "refs/heads/new|\n"
            lockOf at `shouldReturn` "chief"

    it
        "places a branch only origin has, tracking origin's, past a tag of its name"
        $ \cloned -> do
            let at = placeIn cloned "topic"
            _ <- gitIn cloned.repo.work ["update-ref", "refs/tags/topic", "HEAD"]

            placed <- inRepo cloned.repo (worktreePlace chief at (onBranch "topic"))

            placed `shouldBe` Right ()
            headIn at `shouldReturn` cloned.prHead
            inRepo cloned.repo (worktreeRecord at)
                `shouldReturn` Right (Just (OnBranch (Branch "topic")))
            gitIn at ["config", "branch.topic.merge"] `shouldReturn` "refs/heads/topic\n"

    it "places a detached worktree at the tip origin's branch has now, locked" $ \cloned -> do
        let at = placeIn cloned "detached"

        placed <- inRepo cloned.repo (worktreePlace chief at (AtOrigin (Branch "main")))

        placed `shouldBe` Right ()
        inRepo cloned.repo (worktreeRecord at)
            `shouldReturn` Right (Just (Detached cloned.onBase))
        lockOf at `shouldReturn` "chief"

    it "places origin's branch and base in a clone that fetches neither" $ \cloned -> do
        let topic = placeIn cloned "topic"
            new = placeIn cloned "new"
        _ <-
            gitIn
                cloned.repo.work
                ["config", "remote.origin.fetch", "+refs/heads/other:refs/remotes/origin/other"]

        placed <-
            inRepo cloned.repo $
                (,)
                    <$> worktreePlace chief topic (onBranch "topic")
                    <*> worktreePlace chief new (NewBranch (cut "new" "main"))

        placed `shouldBe` (Right (), Right ())
        traverse headIn [topic, new] `shouldReturn` [cloned.prHead, cloned.onBase]

    it "places a branch of this repo at its own tip, its unpushed commits kept" $ \cloned -> do
        let at = placeIn cloned "mine"
        _ <- gitIn cloned.repo.work ["switch", "--quiet", "-c", "mine"]
        mine <- commitIn cloned.repo.work [] "unpushed"
        _ <- gitIn cloned.repo.work ["switch", "--quiet", "main"]

        placed <- inRepo cloned.repo (worktreePlace chief at (onBranch "mine"))

        placed `shouldBe` Right ()
        headIn at `shouldReturn` mine

    it
        "remakes a gone detached worktree, locked, at the commit only its record names"
        $ \cloned -> do
            let at = placeIn cloned "gone"
                program :: (Git :> es) => Eff es (Either Text.Text ())
                program =
                    worktreeRecord at >>= \case
                        Right (Just recorded) -> do
                            _ <- worktreeRemove at RecordOnly
                            worktreePlace chief at (Existing recorded)
                        other -> pure (Left (Text.pack (show other)))
            _ <-
                inRepo
                    cloned.repo
                    (worktreePlace chief at (Existing (Detached cloned.repo.head)))
            only <- commitIn at [] "only here"
            removeDirectoryRecursive at

            remade <- inRepo cloned.repo program

            remade `shouldBe` Right ()
            headIn at `shouldReturn` only

    it "drops the one gone record, and keeps another worktree's" $ \cloned -> do
        let one = placeIn cloned "one"
            other = placeIn cloned "other"
        _ <- inRepo cloned.repo (worktreePlace chief one (NewBranch (cut "one" "main")))
        _ <- inRepo cloned.repo (worktreeAdd other cloned.repo.head)
        traverse_ removeDirectoryRecursive [one, other]

        removed <- inRepo cloned.repo (worktreeRemove one RecordOnly)

        removed `shouldBe` Right ()
        inRepo cloned.repo ((,) <$> worktreeRecord one <*> worktreeRecord other)
            `shouldReturn` (Right Nothing, Right (Just (Detached cloned.repo.head)))

    it "tells git's reason for a refusal, not its progress" $ \cloned -> do
        let at = placeIn cloned "held"

        placed <- inRepo cloned.repo (worktreePlace chief at (onBranch "main"))

        either (Text.isInfixOf "is already used by worktree at") (const False) placed
            `shouldBe` True

    it
        "answers as git does: a taken path, a held, taken or missing branch, a missing base or commit, a standing record, locks"
        $ \cloned -> do
            real <- inRepo cloned.repo (placing (worktreesOf cloned.repo) cloned.onBase)

            real
                `shouldBe` inDoubleOn (atOrigin cloned) (placing "/state/worktrees" cloned.onBase)
            real
                `shouldBe` [ ("new branch", Done)
                           , ("same branch, other path", Refused)
                           , ("held branch", Refused)
                           , ("taken path", Refused)
                           , ("missing branch", Refused)
                           , ("missing base", Refused)
                           , ("missing commit", Refused)
                           , ("detached at origin", Done)
                           , ("record of a standing one", Refused)
                           , ("forced, locked", Refused)
                           , ("record of none", Refused)
                           , ("lock again", Done)
                           , ("lock main", Done)
                           , ("lock none", Refused)
                           , ("unlocked one added", Done)
                           , ("lock it", Done)
                           , ("forced, now locked", Refused)
                           , ("unlock for another reason", Done)
                           , ("forced, still locked", Refused)
                           , ("unlock it", Done)
                           , ("unlock it again", Done)
                           , ("unlock none", Done)
                           , ("forced, now unlocked", Done)
                           ]

    it
        "switches as the double does: a commit, a branch free, held, shared and missing"
        $ \cloned -> do
            real <- inRepo cloned.repo (switching (worktreesOf cloned.repo) cloned.onBase)

            real
                `shouldBe` inDoubleOn (atOrigin cloned) (switching "/state/worktrees" cloned.onBase)
            map fst real `shouldBe` [Done, Done, Refused, Done, Refused, Done]

    it "keeps the lock another holder set" $ \cloned -> do
        let at = placeIn cloned "theirs"
        _ <-
            inRepo
                cloned.repo
                (worktreePlace (LockReason "theirs") at (Existing (Detached cloned.repo.head)))

        locked <- inRepo cloned.repo (worktreeLock chief at)

        locked `shouldBe` Right ()
        lockOf at `shouldReturn` "theirs"

-- | The worktree here switched in turn, each with what it is on after.
switching ::
    (Git :> es) =>
    FilePath -> Sha -> Eff es [(Outcome, Either Text.Text (Maybe HeadAt))]
switching dir tip = do
    _ <- worktreePlace chief (dir </> "s") (NewBranch (cut "s" "main"))
    traverse
        ( \(use, target) -> do
            switched <- switchTo use target
            at <- toplevel >>= either (pure . Left) worktreeRecord
            pure (outcome switched, at)
        )
        [ (Alone, Detached tip)
        , (Alone, OnBranch (Branch "main"))
        , (Alone, OnBranch (Branch "s"))
        , (Shared, OnBranch (Branch "s"))
        , (Alone, OnBranch (Branch "none"))
        , (Shared, Detached tip)
        ]

-- | Each kind of placement, removal and lock once, on origin's branches @main@ and @topic@.
placing :: (Git :> es) => FilePath -> Sha -> Eff es [(String, Outcome)]
placing dir tip =
    traverse
        (\(name, call) -> (name,) . outcome <$> call)
        [ ("new branch", place "a" (NewBranch (cut "a" "main")))
        , ("same branch, other path", place "b" (NewBranch (cut "a" "main")))
        , ("held branch", place "b" (onBranch "a"))
        , ("taken path", place "a" (onBranch "topic"))
        , ("missing branch", place "b" (onBranch "gone"))
        , ("missing base", place "b" (NewBranch (cut "c" "gone")))
        , ("missing commit", place "b" (Existing (Detached missing)))
        , ("detached at origin", place "d" (AtOrigin (Branch "main")))
        , ("record of a standing one", worktreeRemove (dir </> "d") RecordOnly)
        , ("forced, locked", worktreeRemove (dir </> "d") Forced)
        , ("record of none", worktreeRemove (dir </> "none") RecordOnly)
        , ("lock again", worktreeLock chief (dir </> "d"))
        , ("lock main", toplevel >>= either (pure . Left) (worktreeLock chief))
        , ("lock none", worktreeLock chief (dir </> "none"))
        , ("unlocked one added", worktreeAdd (dir </> "e") tip)
        , ("lock it", worktreeLock chief (dir </> "e"))
        , ("forced, now locked", worktreeRemove (dir </> "e") Forced)
        , ("unlock for another reason", unlock (LockReason "chie") "e")
        , ("forced, still locked", worktreeRemove (dir </> "e") Forced)
        , ("unlock it", unlock chief "e")
        , ("unlock it again", unlock chief "e")
        , ("unlock none", unlock chief "none")
        , ("forced, now unlocked", worktreeRemove (dir </> "e") Forced)
        ]
  where
    place name = worktreePlace chief (dir </> name)
    unlock reason name = void <$> worktreeUnlock reason (dir </> name)

found :: SpecWith Cloned
found = describe "findBranch" $ do
    it
        "answers as git does: the main checkout's, a placed one's, one in no worktree, origin's, none, one only below the name; and origin's default"
        $ \cloned -> do
            let program ::
                    (Git :> es) =>
                    FilePath -> Eff es ([Either Text.Text BranchAt], Either Text.Text Branch)
                program dir = do
                    _ <- worktreePlace chief (dir </> "a") (NewBranch (cut "a/x" "main"))
                    _ <- worktreePlace chief (dir </> "f") (NewBranch (cut "free" "main"))
                    -- The branch outlives the placement git refuses.
                    _ <- worktreePlace chief (dir </> "f") (NewBranch (cut "loose" "main"))
                    (,)
                        <$> traverse
                            (findBranch . Branch)
                            ["main", "a/x", "loose", "topic", "gone", "a"]
                        <*> defaultBranch
                expected main' dir =
                    ( map
                        Right
                        [ InWorktree main'
                        , InWorktree (dir </> "a")
                        , NotCheckedOut
                        , OnlyOnOrigin
                        , Nowhere
                        , Nowhere
                        ]
                    , Right (Branch "main")
                    )

            real <- inRepo cloned.repo (program (worktreesOf cloned.repo))

            real `shouldBe` expected cloned.repo.work (worktreesOf cloned.repo)
            inDoubleOn (atOrigin cloned) (program "/state/worktrees")
                `shouldBe` expected "/work" "/state/worktrees"

    it "finds the worktree that holds the branch once its directory is gone" $ \cloned -> do
        let at = placeIn cloned "gone"
        _ <- inRepo cloned.repo (worktreePlace chief at (NewBranch (cut "gone" "main")))
        removeDirectoryRecursive at

        inRepo cloned.repo ((,) <$> findBranch (Branch "gone") <*> worktreeRecord at)
            `shouldReturn` (Right (InWorktree at), Right (Just (OnBranch (Branch "gone"))))

    it "tells a branch it cannot ask origin for from one origin lacks" $ \cloned -> do
        removeDirectoryRecursive cloned.origin

        asked <-
            inRepo
                cloned.repo
                ((,) <$> findBranch (Branch "topic") <*> findBranch (Branch "main"))

        first isLeft asked
            `shouldBe` (True, Right (InWorktree cloned.repo.work))

    it "tells where origin's branch is now, before any fetch of it" $ \cloned -> do
        origins <-
            inRepo cloned.repo (traverse (originTip . Branch) ["main", "topic", "gone"])

        origins
            `shouldBe` [ Right cloned.onBase
                       , Right cloned.prHead
                       , Left "no branch gone on origin"
                       ]

    it "has no default branch where origin's HEAD is detached" $ \cloned -> do
        _ <- gitIn cloned.origin ["switch", "--quiet", "--detach", "main"]

        inRepo cloned.repo defaultBranch
            `shouldReturn` Left "origin's HEAD names no branch"

names :: SpecWith Repo
names = describe "branchNamed" $
    it "takes and refuses the names git does" $ \repo -> do
        -- A branch checked out before, which git's shorthand would name.
        _ <- gitIn repo.work ["switch", "--quiet", "-c", "second"]
        let program :: (Git :> es) => Eff es [Maybe Branch]
            program = traverse branchNamed (good <> bad)

        real <- inRepo repo program

        real `shouldBe` inDouble program
        real `shouldBe` map (Just . Branch) good <> map (const Nothing) bad
  where
    good = ["ok", "a/b", "a-b_c.d", "@"]
    bad =
        [ ""
        , "-x"
        , "HEAD"
        , "@{-1}"
        , "x@{y"
        , "a b"
        , "a\n"
        , "a..b"
        , "a."
        , ".a"
        , "a/.b"
        , "a.lock"
        , "a.lock/b"
        , "/a"
        , "a/"
        , "a//b"
        , "a~1"
        , "a^"
        , "a:b"
        , "a?"
        , "a*"
        , "a["
        , "a\\b"
        ]

-- | A commit no repo here holds.
missing :: Sha
missing = Sha (Text.replicate 40 "f")

cut :: Text.Text -> Text.Text -> Cut
cut new base = Cut {branch = Branch new, base = Branch base}

onBranch :: Text.Text -> StartPoint
onBranch = Existing . OnBranch . Branch

placeIn :: Cloned -> FilePath -> FilePath
placeIn cloned name = worktreesOf cloned.repo </> name

-- | Where the state home keeps worktrees.
worktreesOf :: Repo -> FilePath
worktreesOf repo = repo.home </> "worktrees"

-- | Why the worktree at the path is locked, as git keeps it; a failure for no lock.
lockOf :: FilePath -> IO Text.Text
lockOf at = do
    file <- gitIn at ["rev-parse", "--path-format=absolute", "--git-path", "locked"]
    Text.strip . Text.pack <$> readFile (Text.unpack (Text.strip (Text.pack file)))

-- | The double of the clone once it fetched: origin has @main@, its default, and @topic@.
atOrigin :: Cloned -> Worktree
atOrigin cloned =
    (bare (Just cloned.onBase))
        { origin = Just "/origin"
        , originBranches = [Branch "main", Branch "topic"]
        }

{- | A clean worktree removed only if clean, then one holding an untracked
file, so not, then one holding only ignored files, so not, then the untracked
one forced.
-}
ifClean ::
    (Git :> es, RoFileSystem :> es, WrFileSystem :> es) =>
    FilePath -> Sha -> Eff es [Outcome]
ifClean dir sha = do
    let clean = dir </> "clean"
        dirty = dir </> "dirty"
        ignored = dir </> "ignored"
    _ <- worktreeAdd clean sha
    _ <- worktreeAdd dirty sha
    _ <- worktreeAdd ignored sha
    writeText (dirty </> "note.txt") "untracked\n"
    writeText (ignored </> ".gitignore") ".gitignore\n"
    traverse
        (fmap outcome . uncurry worktreeRemove)
        [(clean, IfClean), (dirty, IfClean), (ignored, IfClean), (dirty, Forced)]

{- | What a child's worktree goes through: added, added again, its top
there, removed from inside it, removed again, and whether its directory
stays. A refusal is kept as refused alone: git's wording is its own.
-}
lifecycle ::
    (Git :> es, RoFileSystem :> es) => FilePath -> Sha -> Eff es Lifecycle
lifecycle child sha = do
    added <- worktreeAdd child sha
    again <- worktreeAdd child sha
    top <- inDirectory child toplevel
    removed <- inDirectory child (worktreeRemove child Forced)
    gone <- worktreeRemove child Forced
    pure
        Lifecycle
            { added = outcome added
            , addedAgain = outcome again
            , topIsChild = top == Right child
            , removed = outcome removed
            , removedAgain = outcome gone
            }

-- | Git's answer, a refusal kept as refused alone.
outcome :: Either a () -> Outcome
outcome = either (const Refused) (const Done)

data Lifecycle = Lifecycle
    { added :: Outcome
    , addedAgain :: Outcome
    , topIsChild :: Bool
    , removed :: Outcome
    , removedAgain :: Outcome
    }
    deriving stock (Eq, Show)

data Outcome = Done | Refused
    deriving stock (Eq, Show)

-- | A repo with one commit, and a state home beside it that does not exist yet.
data Repo = Repo {work :: FilePath, home :: FilePath, head :: Sha}

-- | The temp dir resolved, as git names its worktrees by resolved paths.
withRepo :: (Repo -> IO ()) -> IO ()
withRepo test = withSystemTempDirectory "state-git" $ \raw -> do
    root <- canonicalizePath raw
    let work = root </> "work"
    _ <- gitIn root ["init", "--quiet", work]
    sha <- commitIn work [] "first"
    test Repo {work, home = root </> "state", head = sha}

{- | The repo cloned from an origin that then gained a commit on its branch
@main@ and a PR's head past it, at @refs/pull/7/head@ as on GitHub and on
its branch @topic@.
-}
data Cloned = Cloned {repo :: Repo, origin :: FilePath, onBase :: Sha, prHead :: Sha}

withOrigin :: (Cloned -> IO ()) -> IO ()
withOrigin test = withSystemTempDirectory "state-git" $ \raw -> do
    root <- canonicalizePath raw
    let origin = root </> "origin"
        work = root </> "work"
    _ <- gitIn root ["init", "--quiet", "--initial-branch=main", origin]
    _ <- commitIn origin [] "first"
    _ <- gitIn root ["clone", "--quiet", origin, work]
    -- Git's default, whatever the machine's config says.
    _ <- gitIn work ["config", "branch.autoSetupMerge", "true"]
    sha <- headIn work
    onBase <- commitIn origin [] "on base"
    _ <- gitIn origin ["switch", "--quiet", "-c", "topic"]
    prHead <- commitIn origin [] "pr"
    _ <- gitIn origin ["switch", "--quiet", "main"]
    _ <-
        gitIn origin ["update-ref", "refs/pull/7/head", Text.unpack (shaText prHead)]
    test
        Cloned
            { repo = Repo {work, home = root </> "state", head = sha}
            , origin
            , onBase
            , prHead
            }

-- | The program on the real git, run in the repo's main worktree.
inRepo :: Repo -> Eff '[Git, WrFileSystem, RoFileSystem, IOE] a -> IO a
inRepo repo = runEff . runFileSystemIO . runGitIO . inDirectory repo.work

-- | The program on the double, run in its main worktree @/work@.
inDouble :: Eff Doubled a -> a
inDouble = inDoubleOn (bare Nothing)

-- | A worktree at this HEAD with nothing committed, at @/work@ on @main@.
bare :: Maybe Sha -> Worktree
bare at =
    Worktree
        { gitDir = Right "/work/.git"
        , head = at
        , branch = Just (Branch "main")
        , numstats = []
        , origin = Nothing
        , history = []
        , onOrigin = []
        , pullHeads = []
        , committed = []
        , mergeBases = []
        , trees = noTrees
        , originBranches = []
        , originTips = []
        , reaches = Map.empty
        }

-- | The program on the double of this worktree, run in it at @/work@.
inDoubleOn :: Worktree -> Eff Doubled a -> a
inDoubleOn = inDoubleLocked noCheckouts

type Doubled =
    '[Git, WrFileSystem, RoFileSystem, State OtherTops, State Checkouts, State Disk]

-- | The same, with other worktrees locked.
inDoubleLocked :: Checkouts -> Worktree -> Eff Doubled a -> a
inDoubleLocked checkouts worktree =
    runPureEff
        . evalState
            Disk
                { files = Map.empty
                , dirs = Set.fromList ["/", "/work", "/work/.git"]
                , cwd = "/work"
                }
        . evalState checkouts
        . evalState (OtherTops [])
        . runFileSystemInMemory
        . runGitScripted worktree
