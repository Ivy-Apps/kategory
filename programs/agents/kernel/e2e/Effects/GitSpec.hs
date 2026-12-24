{- | The worktrees a child run gets and the commits a review fetches, on a
real repo, and the double the shell specs run on answering as git does.
-}
module Effects.GitSpec (spec) where

import Control.Exception (IOException)
import Data.Bifunctor (bimap)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Doubles.FileSystem (Disk (..), runFileSystemInMemory)
import Doubles.Git (OtherTops (..), Worktree (..), noTrees, runGitScripted)
import Effectful (Eff, IOE, runEff, runPureEff, (:>))
import Effectful.Exception (try)
import Effectful.State.Static.Local (State, evalState)
import Effects.FileSystem (
    RoFileSystem,
    WrFileSystem,
    inDirectory,
    runFileSystemIO,
    writeText,
 )
import Effects.Git (
    Fetch (..),
    Git,
    Removal (..),
    Since (..),
    blobText,
    diffCounts,
    fetchCommit,
    fileAt,
    headBranch,
    headSha,
    listBlobs,
    mergeBase,
    runGitIO,
    toplevel,
    worktreeAdd,
    worktreePrune,
    worktreeRemove,
 )
import Effects.TempRepo (commitIn, gitIn, headIn, writeIn)
import State.LineCounts (LineCounts (..), Lines (..))
import State.Review.Adr (Listed (Listed), Mode (..))
import State.Review.Adr qualified as Adr
import State.Review.Finding (FileAt (..), Path)
import State.Review.Fixtures (path)
import State.Run.Event (Branch (..), Sha (..))
import State.Step.Artifact (shaText)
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
spec = describe "Effects.Git" $ do
    worktrees
    around withOrigin fetches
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
                    Worktree
                        { gitDir = Right "/work/.git"
                        , head = Just sha
                        , branch = Just (Branch "main")
                        , numstats = []
                        , origin = Nothing
                        , history = []
                        , onOrigin = []
                        , pullHeads = []
                        , committed = [((sha, Text.pack file), Text.pack text) | (file, text) <- contents]
                        , mergeBases = []
                        , trees = noTrees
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
        inRepo repo (fileAt (Sha (Text.replicate 40 "f")) (path "a.txt"))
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
            (listBlobs (Sha (Text.replicate 40 "f")) (Adr.Exact (path "a.txt") :| []))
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
                    Worktree
                        { gitDir = Right "/work/.git"
                        , head = Just lone
                        , branch = Just (Branch "lone")
                        , numstats = []
                        , origin = Nothing
                        , history = [repo.head, feat, trunk]
                        , onOrigin = []
                        , pullHeads = []
                        , committed = []
                        , mergeBases = [(pair, repo.head) | pair <- take 3 asked]
                        , trees = noTrees
                        }
                    program
            real
                `shouldBe` [Just repo.head, Just repo.head, Just repo.head, Nothing, Nothing, Nothing]

    it "throws at a commit the repo lacks" $ \repo ->
        inRepo
            repo
            (mergeBase (Sha (Text.replicate 40 "f")) (Branch (shaText repo.head)))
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
            let missing = Sha (Text.replicate 40 "f")
                program :: (Git :> es) => Eff es [Outcome]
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

-- | The double of the clone: origin serves its base commit by sha and its PR head as PR 7.
clonedDouble :: Cloned -> Worktree
clonedDouble cloned =
    (bare (Just cloned.repo.head))
        { origin = Just "/origin"
        , onOrigin = [cloned.onBase]
        , pullHeads = [(7, cloned.prHead)]
        }

worktrees :: Spec
worktrees = around withRepo $ do
    it
        "adds a worktree detached at the commit, its missing parents made, git's top inside it"
        $ \repo -> do
            let child = repo.home </> "worktrees" </> "r1"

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
            real <- inRepo repo (lifecycle (repo.home </> "worktrees" </> "r1") repo.head)

            real `shouldBe` inDouble (lifecycle "/state/worktrees/r1" repo.head)

    it "adds a worktree again where one was deleted by hand, once pruned" $ \repo -> do
        let child = repo.home </> "worktrees" </> "r1"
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
            real <- inRepo repo (ifClean (repo.home </> "worktrees") repo.head)

            real `shouldBe` inDouble (ifClean "/state/worktrees" repo.head)
            real `shouldBe` [Done, Refused, Refused, Done]

    it
        "keeps a worktree holding only ignored files, which plain git removes, if clean"
        $ \repo -> do
            let child = repo.home </> "worktrees" </> "ignored"
            _ <- inRepo repo (worktreeAdd child repo.head)
            writeFile (child </> ".gitignore") ".gitignore\n*.log\n"
            writeFile (child </> "build.log") "kept\n"

            removed <- inRepo repo (worktreeRemove child IfClean)

            outcome removed `shouldBe` Refused
            doesDirectoryExist child `shouldReturn` True

    it
        "keeps a worktree whose HEAD holds a commit no branch, tag or remote reaches, if clean"
        $ \repo -> do
            let child = repo.home </> "worktrees" </> "detached"
            _ <- inRepo repo (worktreeAdd child repo.head)
            _ <- commitIn child [] "only here"

            removed <- inRepo repo (worktreeRemove child IfClean)

            outcome removed `shouldBe` Refused
            doesDirectoryExist child `shouldReturn` True

    it "removes a worktree whose commits a branch reaches, if clean" $ \repo -> do
        let child = repo.home </> "worktrees" </> "branched"
        _ <- inRepo repo (worktreeAdd child repo.head)
        _ <- commitIn child [] "on a branch"
        _ <- gitIn child ["switch", "--quiet", "-c", "topic"]

        removed <- inRepo repo (worktreeRemove child IfClean)

        outcome removed `shouldBe` Done
        doesDirectoryExist child `shouldReturn` False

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
and a PR's head past it, at @refs/pull/7/head@ as on GitHub.
-}
data Cloned = Cloned {repo :: Repo, onBase :: Sha, prHead :: Sha}

withOrigin :: (Cloned -> IO ()) -> IO ()
withOrigin test = withSystemTempDirectory "state-git" $ \raw -> do
    root <- canonicalizePath raw
    let origin = root </> "origin"
        work = root </> "work"
    _ <- gitIn root ["init", "--quiet", origin]
    _ <- commitIn origin [] "first"
    _ <- gitIn root ["clone", "--quiet", origin, work]
    sha <- headIn work
    onBase <- commitIn origin [] "on base"
    _ <- gitIn origin ["switch", "--quiet", "--detach"]
    prHead <- commitIn origin [] "pr"
    _ <-
        gitIn origin ["update-ref", "refs/pull/7/head", Text.unpack (shaText prHead)]
    test
        Cloned
            { repo = Repo {work, home = root </> "state", head = sha}
            , onBase
            , prHead
            }

-- | The program on the real git, run in the repo's main worktree.
inRepo :: Repo -> Eff '[Git, WrFileSystem, RoFileSystem, IOE] a -> IO a
inRepo repo = runEff . runFileSystemIO . runGitIO . inDirectory repo.work

-- | The program on the double, run in its main worktree @/work@.
inDouble ::
    Eff '[Git, WrFileSystem, RoFileSystem, State OtherTops, State Disk] a -> a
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
        }

-- | The program on the double of this worktree, run in it at @/work@.
inDoubleOn ::
    Worktree ->
    Eff '[Git, WrFileSystem, RoFileSystem, State OtherTops, State Disk] a ->
    a
inDoubleOn worktree =
    runPureEff
        . evalState
            Disk
                { files = Map.empty
                , dirs = Set.fromList ["/", "/work", "/work/.git"]
                , cwd = "/work"
                }
        . evalState (OtherTops [])
        . runFileSystemInMemory
        . runGitScripted worktree
