{- | What the shell reads of the worktree from git, and the worktrees it
adds and removes for child runs, and the commits it fetches for a review:
the git on PATH, run in the directory 'Effects.FileSystem.inDirectory' scopes. A failed git command is the first line of why.
-}
module Effects.Git (
    Git (..),
    toplevel,
    headSha,
    headBranch,
    commonDir,
    commitAt,
    Since (..),
    numstatRange,
    diffCounts,
    originUrl,
    worktreeAdd,
    Removal (..),
    worktreeRemove,
    worktreePrune,
    Fetch (..),
    fetchCommit,
    fetchBranch,
    fetchRef,
    listBlobs,
    blobText,
    fileAt,
    mergeBase,
    Reapply (..),
    mergeTree,
    treeOf,
    DiffShape (..),
    treeDiff,
    runGitIO,
) where

import Control.Exception (throwIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Field qualified as Field
import Data.Functor (void, (<&>))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, send)
import Effects.FileSystem (RoFileSystem, procHere)
import Numeric.Natural (Natural)
import State.LineCounts (LineCounts, lineCountsOf)
import State.MergedTree (Merged (..), TreeId (..))
import State.Review.Adr (
    BlobId (..),
    Listed (..),
    Spec (..),
    parseListing,
    pathspec,
 )
import State.Review.Finding (FileAt (..), Path)
import State.Run.Event (Branch (..), Sha (..))
import State.Show (firstLine, tshow)
import State.Step.Artifact (shaText)
import System.Exit (ExitCode (..))
import System.IO (hSetBinaryMode)
import System.Process (
    CreateProcess (std_out),
    StdStream (CreatePipe),
    readCreateProcessWithExitCode,
    waitForProcess,
    withCreateProcess,
 )

data Git :: Effect where
    Toplevel :: Git m (Either Text FilePath)
    HeadSha :: Git m (Maybe Sha)
    HeadBranch :: Git m (Maybe Branch)
    CommonDir :: Git m (Maybe FilePath)
    CommitAt :: Branch -> Git m (Maybe Sha)
    Numstat :: Since -> Sha -> Git m (Either Text Text)
    OriginUrl :: Git m (Either Text Text)
    WorktreeAdd :: FilePath -> Sha -> Git m (Either Text ())
    WorktreeRemove :: FilePath -> Removal -> Git m (Either Text ())
    WorktreePrune :: Git m (Either Text ())
    FetchCommit :: Sha -> Fetch -> Git m (Either Text ())
    FetchBranch :: Branch -> Git m (Either Text ())
    ListBlobs :: Sha -> NonEmpty Spec -> Git m [Listed]
    BlobText :: BlobId -> Git m Text
    MergeBase :: Sha -> Branch -> Git m (Maybe Sha)
    MergeTree :: Reapply -> Git m (Either Text Merged)
    TreeOf :: Sha -> Git m (Either Text TreeId)
    TreeDiff :: DiffShape -> TreeId -> Sha -> Git m (Either Text Text)

type instance DispatchOf Git = Dynamic

-- | What to fetch from origin to get a commit.
data Fetch
    = -- | The commit by its sha, as GitHub serves any commit a ref reaches.
      ShaOnOrigin
    | -- | GitHub's ref @pull/<n>/head@, which reaches a PR's head: from a fork too.
      PullHead Natural
    deriving stock (Eq, Show)

-- | The worktree's absolute top directory, or why git found none.
toplevel :: (Git :> es) => Eff es (Either Text FilePath)
toplevel = send Toplevel

-- | HEAD, or 'Nothing' before the first commit.
headSha :: (Git :> es) => Eff es (Maybe Sha)
headSha = send HeadSha

-- | The branch HEAD is on, or 'Nothing' when it is detached.
headBranch :: (Git :> es) => Eff es (Maybe Branch)
headBranch = send HeadBranch

{- | The repo's common dir, absolute, which every worktree of one repo
shares; 'Nothing' outside a repo.
-}
commonDir :: (Git :> es) => Eff es (Maybe FilePath)
commonDir = send CommonDir

-- | The commit a ref names, as git reads it (@origin/main@ a remote branch); 'Nothing' for none.
commitAt :: (Git :> es) => Branch -> Eff es (Maybe Sha)
commitAt = send . CommitAt

{- | What a diff runs from: a branch on origin, a commit, or a ref as named,
which git reads as a local branch or a sha.
-}
data Since = OriginBranch Branch | BaseCommit Sha | NamedRef Branch
    deriving stock (Eq, Show)

-- | The revision git reads for a 'Since'.
sinceRevision :: Since -> Text
sinceRevision = \case
    OriginBranch (Branch base) -> "origin/" <> base
    BaseCommit sha -> shaText sha
    NamedRef (Branch ref) -> ref

{- | The files and lines the commit changes against its merge base with
what the diff runs from, as GitHub's three-dot PR diff counts, or why git
failed.
-}
diffCounts :: (Git :> es) => Since -> Sha -> Eff es (Either Text LineCounts)
diffCounts since = fmap (fmap lineCountsOf) . send . Numstat since

-- | The range @git diff --numstat@ reads.
numstatRange :: Since -> Sha -> Text
numstatRange since head' = sinceRevision since <> "..." <> shaText head'

{- | The URL of the remote @origin@, as git expands it (@insteadOf@ applied),
or why git has none.
-}
originUrl :: (Git :> es) => Eff es (Either Text Text)
originUrl = send OriginUrl

{- | A new worktree of this repo at the path, its HEAD detached at the
commit, the path's missing parents made; or why git refused, as for a path
that holds a worktree or other files.
-}
worktreeAdd :: (Git :> es) => FilePath -> Sha -> Eff es (Either Text ())
worktreeAdd path = send . WorktreeAdd path

{- | The worktree at the path removed, even from inside it; or why git
refused, as for a path that is no worktree or, removed 'IfClean', one with
changes ('Removal').
-}
worktreeRemove :: (Git :> es) => FilePath -> Removal -> Eff es (Either Text ())
worktreeRemove path = send . WorktreeRemove path

{- | How a worktree goes: with its changes (@--force@), or only while it
has none. A modified, untracked or ignored file is one, and so is a commit
only its HEAD reaches: plain git counts neither of the last two.
-}
data Removal = Forced | IfClean
    deriving stock (Eq, Show)

-- | The repo's record of each worktree whose directory is gone, dropped.
worktreePrune :: (Git :> es) => Eff es (Either Text ())
worktreePrune = send WorktreePrune

{- | The commit in this repo: already here, or fetched from origin. Or why
not, as for a ref origin lacks or one that no longer reaches the commit.
-}
fetchCommit :: (Git :> es) => Sha -> Fetch -> Eff es (Either Text ())
fetchCommit sha = send . FetchCommit sha

{- | Origin's branch fetched, its remote-tracking ref (@origin/<branch>@)
moved to it; or why not, as for no origin or no network.
-}
fetchBranch :: (Git :> es) => Branch -> Eff es (Either Text ())
fetchBranch = send . FetchBranch

{- | The blobs the specs name at the commit, paths from the repo's top, in
git's tree order, each once: no tree, no submodule, nothing deeper than a
directory's own entries. A directory the commit lacks lists nothing. A
commit the repo lacks, or any other failure of git, throws.

Trap: an exact name of a directory lists nothing alone, but beside a spec
below it git lists every entry on the way down to that spec. Ask for no
such pair; the double does not model it.
-}
listBlobs :: (Git :> es) => Sha -> NonEmpty Spec -> Eff es [Listed]
listBlobs sha = send . ListBlobs sha

{- | A blob's text, read whole and decoded leniently: a file's bytes need not
be UTF-8. A blob the repo lacks throws.
-}
blobText :: (Git :> es) => BlobId -> Eff es Text
blobText = send . BlobText

{- | The path at the commit, from the repo's top: a file and its lines, or
'Absent' where no file is, a directory included. A commit the repo lacks,
or any other failure of git, throws.
-}
fileAt :: (Git :> es) => Sha -> Path -> Eff es FileAt
fileAt sha path =
    listBlobs sha (Exact path :| []) >>= \listed ->
        case find (\entry -> entry.path == path) listed of
            Just entry -> Present . Text.lines <$> blobText entry.blob
            Nothing -> pure Absent

{- | The best common ancestor of the commit and the base, as @git
merge-base@ picks it and ctx diffs from: 'Nothing' when the two share no
history, or when the base names no commit here, a sha or a ref as git reads
it. A commit the repo lacks, or any other failure of git, throws.

Plain @git merge-base@, not @--all@: of a criss-cross merge's several best
bases git picks one, and so does this. That criss-cross case, where
another base could read other files, is rare enough to skip.
-}
mergeBase :: (Git :> es) => Sha -> Branch -> Eff es (Maybe Sha)
mergeBase sha = send . MergeBase sha

-- | A PR's approved commit and its head, and main's head: each here, as 'fetchCommit' proves.
data Reapply = Reapply {approved :: Sha, head :: Sha, main :: Sha}
    deriving stock (Eq, Show)

{- | The approved commit merged with the newest main that the head holds,
their merge base. A head that only took main in, by rebase or merge, has
exactly the clean tree ('treeOf'). Or why there is none: git failed, as for
a commit the repo lacks or histories that share none, or the two have more
than one merge base. Each base of a criss-cross lacks main's work that
another holds, so a head that dropped that work could read as identical.

This read, 'treeOf' and 'treeDiff' leave out what could hide a change: a
@.gitattributes@ file, a replace ref, the merge and diff settings. Some gaps
stay, at 'unhidden'.
-}
mergeTree :: (Git :> es) => Reapply -> Eff es (Either Text Merged)
mergeTree = send . MergeTree

-- | The commit's tree, or why git failed.
treeOf :: (Git :> es) => Sha -> Eff es (Either Text TreeId)
treeOf = send . TreeOf

-- | The whole change, or the lines changed per file.
data DiffShape = Patch | Stat
    deriving stock (Eq, Show)

{- | What changed from the tree to the commit, decoded leniently; empty only
when the commit has that tree. A binary file is named, its bytes are not shown.
-}
treeDiff ::
    (Git :> es) => DiffShape -> TreeId -> Sha -> Eff es (Either Text Text)
treeDiff shape tree = send . TreeDiff shape tree

runGitIO :: (IOE :> es, RoFileSystem :> es) => Eff (Git : es) a -> Eff es a
runGitIO = interpret $ \_ -> \case
    Toplevel -> fmap (Text.unpack . Text.strip) <$> git ["rev-parse", "--show-toplevel"]
    HeadSha ->
        either (const Nothing) (Field.decode Field.sha . Text.strip)
            <$> git ["rev-parse", "--verify", "--quiet", "HEAD"]
    HeadBranch ->
        either (const Nothing) (Just . Branch . Text.strip)
            <$> git ["symbolic-ref", "--short", "--quiet", "HEAD"]
    CommonDir ->
        either (const Nothing) (Just . Text.unpack . Text.strip)
            <$> git ["rev-parse", "--path-format=absolute", "--git-common-dir"]
    CommitAt (Branch ref) ->
        either (const Nothing) (Field.decode Field.sha . Text.strip)
            <$> git ["rev-parse", "--verify", "--quiet", ref <> "^{commit}"]
    -- @-M@ pins rename detection, which @diff.renames@ may turn off: a rename counts as one file on every machine.
    Numstat since head' -> git ["diff", "--numstat", "-M", numstatRange since head']
    OriginUrl -> fmap Text.strip <$> git ["remote", "get-url", "origin"]
    WorktreeAdd path (Sha sha) ->
        void <$> git ["worktree", "add", "--detach", Text.pack path, sha]
    WorktreeRemove path removal -> case removal of
        Forced -> removed ["--force"]
        IfClean -> lostOnRemoval path >>= maybe (removed []) (pure . Left)
      where
        removed forced = void <$> git (["worktree", "remove"] <> forced <> [Text.pack path])
    WorktreePrune -> void <$> git ["worktree", "prune"]
    FetchCommit sha from ->
        hasCommit sha >>= \case
            True -> pure (Right ())
            False ->
                git ["fetch", "--quiet", "--no-write-fetch-head", "origin", ref] >>= \case
                    Left why -> pure (Left why)
                    Right _ ->
                        hasCommit sha >>= \case
                            True -> pure (Right ())
                            False -> pure (Left (shaText sha <> " is not on origin's " <> ref))
      where
        ref = fetchRef sha from
    FetchBranch (Branch branch) -> void <$> git ["fetch", "--quiet", "origin", branch]
    -- Literal pathspecs: a name holding @*@ or @:@ means itself. Without @-r@ a spec lists one level.
    ListBlobs sha specs ->
        git
            ( ["--literal-pathspecs", "ls-tree", "-z", "-l", "--full-tree", shaText sha, "--"]
                <> map pathspec (NonEmpty.toList specs)
            )
            >>= either (liftIO . throwIO . userError . Text.unpack) (pure . parseListing)
    BlobText id' -> decodeUtf8Lenient <$> blob id'
    -- git exits 1, and says nothing, for a base that names no commit and for two commits of no common ancestor.
    MergeBase sha (Branch base) ->
        exitOne ["rev-parse", "--verify", "--quiet", base <> "^{commit}"] >>= \case
            Nothing -> pure Nothing
            Just resolved ->
                exitOne ["merge-base", shaText sha, Text.strip resolved]
                    >>= traverse
                        ( \out -> case Field.decode Field.sha (Text.strip out) of
                            Just found -> pure found
                            Nothing ->
                                liftIO (throwIO (userError ("git merge-base: not a sha: " <> Text.unpack out)))
                        )
    MergeTree commits ->
        oneMergeBase commits.head commits.main >>= \case
            Left why -> pure (Left why)
            Right base -> do
                let args =
                        unhidden
                            [ "merge-tree"
                            , "--write-tree"
                            , "--name-only"
                            , shaText base
                            , shaText commits.approved
                            ]
                gitBytes args <&> \(code, bytes) ->
                    let (named, report) = Text.breakOn "\n" (decodeUtf8Lenient bytes)
                     in case (code, treeIn named) of
                            (ExitSuccess, Right tree) -> Right (Clean tree)
                            -- A commit the repo lacks exits 1 too, but prints no tree.
                            (ExitFailure 1, Right tree) -> Right (Conflicted tree (Text.drop 1 report))
                            (ExitSuccess, Left why) -> Left why
                            (ExitFailure n, _) -> Left (failed args n "")
    TreeOf sha ->
        (treeIn . Text.strip =<<)
            <$> git (unhidden ["rev-parse", "--verify", shaText sha <> "^{tree}"])
    TreeDiff shape (TreeId tree) sha -> do
        let args =
                unhidden
                    [ "diff-tree"
                    , case shape of Patch -> "-p"; Stat -> "--stat"
                    , "--no-ext-diff"
                    , "--no-textconv"
                    , "--ignore-submodules=none"
                    , tree
                    , shaText sha
                    ]
        gitBytes args <&> \case
            (ExitSuccess, bytes) -> Right (decodeUtf8Lenient bytes)
            (ExitFailure code, _) -> Left (failed args code "")

-- | The merge base of the two commits, or why there is not exactly one.
oneMergeBase ::
    (IOE :> es, RoFileSystem :> es) => Sha -> Sha -> Eff es (Either Text Sha)
oneMergeBase head' main' =
    git (unhidden ["merge-base", "--all", shaText head', shaText main']) <&> \case
        Left why -> Left why
        Right out -> case traverse (Field.decode Field.sha) (Text.lines out) of
            Just [base] -> Right base
            Just bases ->
                Left
                    ( shaText head'
                        <> " and main's head "
                        <> shaText main'
                        <> " have "
                        <> tshow (length bases)
                        <> " merge bases, so what main brought in is unclear: rebase the branch on main"
                    )
            Nothing -> Left ("git merge-base: not shas: " <> out)

{- | Git's arguments with nothing the repo holds or sets able to hide a
change: attributes read from the empty tree, no replace ref, git's own merge
and diff drivers. An empty @merge.default@ names no driver, while @text@ would
name one that a @[merge "text"]@ section replaces.

Known gaps, all in this clone's own git dir, so no commit can bring one:
@info/attributes@, @info/grafts@, @shallow@ and a @[merge ""]@ section.
-}
unhidden :: [Text] -> [Text]
unhidden =
    ( [ "--no-replace-objects"
      , "--attr-source=4b825dc642cb6eb9a060e54bf8d69288fbee4904"
      , "-c"
      , "core.attributesFile=/dev/null"
      , "-c"
      , "merge.default="
      , "-c"
      , "merge.renormalize=false"
      , "-c"
      , "diff.default.binary=auto"
      , "-c"
      , "core.bigFileThreshold=512m"
      ]
        <>
    )

treeIn :: Text -> Either Text TreeId
treeIn out = case Field.decode Field.sha out of
    Just (Sha tree) -> Right (TreeId tree)
    Nothing -> Left ("git named no tree: " <> out)

{- | Why removing the worktree at the path would lose work that plain @git
worktree remove@ counts as clean: a file git ignores, or a commit only its
HEAD reaches. 'Nothing' when neither is there. A git failure is a why too,
so a worktree it cannot read stays.

@--all@ would not do for the commits: it takes every worktree's HEAD, this
one's included, so it always reaches them. A stash is a ref every worktree
shares, so a stashed change survives without one.
-}
lostOnRemoval ::
    (IOE :> es, RoFileSystem :> es) => FilePath -> Eff es (Maybe Text)
lostOnRemoval path =
    inWorktree ["status", "--ignored", "--porcelain"] >>= \case
        Left why -> pure (Just why)
        Right files
            | not (Text.null files) -> pure (Just ("it holds files: " <> firstOf files))
            | otherwise ->
                inWorktree ["rev-list", "HEAD", "--not", "--branches", "--tags", "--remotes"]
                    <&> \case
                        Left why -> Just why
                        Right commits
                            | Text.null commits -> Nothing
                            | otherwise ->
                                Just
                                    ( "its HEAD holds commits no branch, tag or remote reaches: "
                                        <> firstOf commits
                                    )
  where
    inWorktree args = git (["-C", Text.pack path] <> args)
    firstOf = Text.takeWhile (/= '\n')

{- | Stdout, or 'Nothing' when git exits 1; any other failure throws, with
the first line of why.
-}
exitOne :: (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (Maybe Text)
exitOne args =
    gitExit args >>= \case
        Right out -> pure (Just out)
        Left (1, _) -> pure Nothing
        Left (_, why) -> liftIO (throwIO (userError (Text.unpack why)))

-- | A blob's bytes, as they are: git's own output is text, a file's need not be.
blob :: (IOE :> es, RoFileSystem :> es) => BlobId -> Eff es ByteString
blob (BlobId object) =
    gitBytes ["cat-file", "blob", object] >>= \case
        (ExitSuccess, bytes) -> pure bytes
        (ExitFailure code, _) ->
            liftIO
                ( throwIO
                    (userError ("git cat-file blob " <> Text.unpack object <> ": exit " <> show code))
                )

-- | Git's exit code and stdout's bytes, its why left on stderr.
gitBytes ::
    (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (ExitCode, ByteString)
gitBytes args =
    procHere "git" (map Text.unpack args) >>= \started ->
        liftIO . withCreateProcess started {std_out = CreatePipe} $ \_ out _ process -> case out of
            Nothing -> throwIO (userError "git: no stdout")
            Just handle -> do
                hSetBinaryMode handle True
                bytes <- ByteString.hGetContents handle
                (,bytes) <$> waitForProcess process

-- | The ref @git fetch origin@ asks for to get the commit.
fetchRef :: Sha -> Fetch -> Text
fetchRef sha = \case
    ShaOnOrigin -> shaText sha
    PullHead n -> "pull/" <> tshow n <> "/head"

hasCommit :: (IOE :> es, RoFileSystem :> es) => Sha -> Eff es Bool
hasCommit sha = isRight <$> git ["cat-file", "-e", shaText sha <> "^{commit}"]

-- | Stdout, or the first line of why git failed.
git :: (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (Either Text Text)
git = fmap (first snd) . gitExit

-- | Stdout, or git's exit code and the first line of why it failed.
gitExit ::
    (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (Either (Int, Text) Text)
gitExit args =
    gitRan args <&> \case
        (ExitSuccess, out, _) -> Right (Text.pack out)
        (ExitFailure code, _, err) -> Left (code, failed args code err)

gitRan ::
    (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (ExitCode, String, String)
gitRan args =
    procHere "git" (map Text.unpack args)
        >>= liftIO . (`readCreateProcessWithExitCode` "")

-- | Why git failed: the first line of its stderr, or its exit code when it said nothing.
failed :: [Text] -> Int -> String -> Text
failed args code err = "git " <> Text.unwords args <> ": " <> why
  where
    why = case firstLine err of
        "" -> "exit " <> tshow code
        line -> line
