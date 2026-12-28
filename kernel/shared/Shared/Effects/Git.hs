{- | What the shell reads of the worktree from git, and the worktrees it
adds, removes, locks and unlocks, and places for the sessions chief starts,
the work only it holds, and the commits it fetches for a review:
the git on PATH, run in the directory 'Shared.Effects.FileSystem.inDirectory' scopes. A failed git command is the first line of why.
-}
module Shared.Effects.Git (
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
    HeadAt (..),
    StartPoint (..),
    Cut (..),
    worktreePlace,
    worktreeLock,
    worktreeRecord,
    BranchAt (..),
    findBranch,
    defaultBranch,
    originTip,
    branchNamed,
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
    LocalWork (..),
    localWork,
    LockReason (..),
    Lock (..),
    lockAt,
    Unlock (..),
    worktreeUnlock,
    runGitIO,
) where

import Control.Applicative ((<|>))
import Control.Exception (throwIO)
import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Functor (void, (<&>))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe, mapMaybe)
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
import Numeric.Natural (Natural)
import Shared.Effects.FileSystem (RoFileSystem, exists, procHere, resolved)
import Shared.Show (firstLine)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath (FileAt (..), Path)
import Shared.Stored.GitTree (
    BlobId (..),
    Listed (..),
    Spec (..),
    parseListing,
    pathspec,
 )
import Shared.Stored.LineCounts (LineCounts, lineCountsOf)
import Shared.Stored.MergedTree (Merged (..), TreeId (..))
import Shared.Stored.StepArtifact (Branch (..), Sha (..), shaText)
import Shared.Stored.Words (tshow)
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
    WorktreePlace :: LockReason -> FilePath -> StartPoint -> Git m (Either Text ())
    WorktreeLock :: LockReason -> FilePath -> Git m (Either Text ())
    WorktreeRecord :: FilePath -> Git m (Either Text (Maybe HeadAt))
    FindBranch :: Branch -> Git m (Either Text BranchAt)
    DefaultBranch :: Git m (Either Text Branch)
    OriginTip :: Branch -> Git m (Either Text Sha)
    BranchNamed :: Text -> Git m (Maybe Branch)
    FetchCommit :: Sha -> Fetch -> Git m (Either Text ())
    FetchBranch :: Branch -> Git m (Either Text ())
    ListBlobs :: Sha -> NonEmpty Spec -> Git m [Listed]
    BlobText :: BlobId -> Git m Text
    MergeBase :: Sha -> Branch -> Git m (Maybe Sha)
    MergeTree :: Reapply -> Git m (Either Text Merged)
    TreeOf :: Sha -> Git m (Either Text TreeId)
    TreeDiff :: DiffShape -> TreeId -> Sha -> Git m (Either Text Text)
    LocalWork :: [Sha] -> Git m LocalWork
    LockAt :: FilePath -> Git m (Either Text Lock)
    WorktreeUnlock :: LockReason -> FilePath -> Git m (Either Text Unlock)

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
refused, as for a path that is no worktree, one with changes removed
'IfClean', or one whose directory stands removed 'RecordOnly' ('Removal').
-}
worktreeRemove :: (Git :> es) => FilePath -> Removal -> Eff es (Either Text ())
worktreeRemove path = send . WorktreeRemove path

{- | How a worktree goes: with its changes (@--force@), or only while it
has none. A modified, untracked or ignored file is one, and so is a commit
only its HEAD reaches: plain git counts neither of the last two. Or only the
record of one whose directory is gone, locked or not: 'worktreePrune' keeps a
locked one and drops every other gone one with it. That record may be all that
names a detached HEAD's commits: read it first ('worktreeRecord').
-}
data Removal = Forced | IfClean | RecordOnly
    deriving stock (Eq, Show)

-- | The repo's record of each worktree whose directory is gone, dropped.
worktreePrune :: (Git :> es) => Eff es (Either Text ())
worktreePrune = send WorktreePrune

-- | What a worktree's HEAD is on.
data HeadAt = OnBranch Branch | Detached Sha
    deriving stock (Eq, Show)

-- | What a placed worktree starts on.
data StartPoint
    = NewBranch Cut
    | -- | Detached at the tip of origin's branch, fetched first.
      AtOrigin Branch
    | {- | A branch or commit that exists. A branch only origin has is
      fetched and made here, tracking origin's where the clone fetches it; one here stays at its own tip,
      which may be behind origin's.
      -}
      Existing HeadAt
    deriving stock (Eq, Show)

{- | A new branch and origin's branch it is cut from, fetched first. It
tracks nothing: tracking its base, a bare @git push@ could push to that.
-}
data Cut = Cut {branch :: Branch, base :: Branch}
    deriving stock (Eq, Show)

{- | A new locked worktree of this repo at the path, the path's missing
parents made; or why git refused, as for a path taken or still recorded, a
branch another worktree holds or a new branch that exists.

Traps: git refuses a taken path only after it made the new branch, which then
stays, so test the path first. And two placements at once can both check out
one branch, so callers take turns.
-}
worktreePlace ::
    (Git :> es) => LockReason -> FilePath -> StartPoint -> Eff es (Either Text ())
worktreePlace reason path = send . WorktreePlace reason path

{- | The worktree at the path locked, so no prune or cleanup takes it. One
locked already keeps its lock and reason, and the main checkout, which git
cannot lock, is left: both succeed.
-}
worktreeLock :: (Git :> es) => LockReason -> FilePath -> Eff es (Either Text ())
worktreeLock reason = send . WorktreeLock reason

{- | What git records the worktree at the path to be on, its directory there
or gone; 'Nothing' for no record. A worktree in the middle of a rebase is
recorded detached.
-}
worktreeRecord :: (Git :> es) => FilePath -> Eff es (Either Text (Maybe HeadAt))
worktreeRecord = send . WorktreeRecord

-- | Where a branch is.
data BranchAt
    = -- | Checked out in the worktree at this path, whose directory may be gone.
      InWorktree FilePath
    | -- | In this repo, in no worktree.
      NotCheckedOut
    | OnlyOnOrigin
    | Nowhere
    deriving stock (Eq, Show)

{- | Where the branch is; or why git could not tell. It asks origin itself,
not the last fetch, and only for a branch this repo lacks.
-}
findBranch :: (Git :> es) => Branch -> Eff es (Either Text BranchAt)
findBranch = send . FindBranch

{- | Origin's default branch, asked of origin itself, as a fetch never moves
@origin/HEAD@; or why there is none.
-}
defaultBranch :: (Git :> es) => Eff es (Either Text Branch)
defaultBranch = send DefaultBranch

{- | The commit origin's branch is at now, asked of origin itself: this repo
may lack it. Or why there is none.
-}
originTip :: (Git :> es) => Branch -> Eff es (Either Text Sha)
originTip = send . OriginTip

{- | The text as a branch's name, by git's rules (@git check-ref-format
--branch@); 'Nothing' for one git refuses or reads as another name, as its
shorthand for the branch checked out before.
-}
branchNamed :: (Git :> es) => Text -> Eff es (Maybe Branch)
branchNamed = send . BranchNamed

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

-- | Whether the worktree holds work that is nowhere else.
data LocalWork
    = NoLocalWork
    | -- | A changed or untracked file, or a commit: the first one.
      Holds Text
    | -- | The repo has no remote at all, so nothing was compared.
      NoRemote
    | -- | Git or origin did not answer: why.
      Unreadable Text
    deriving stock (Eq, Show)

{- | The work only this worktree holds: a modified or untracked file, or a
commit of its HEAD that neither a branch of origin nor one of these merged
heads reaches. A commit only a local branch or tag reaches is work too. An
ignored file is not.

It fetches origin's branches first and drops the refs of those deleted there:
a stale one would pass a commit origin no longer has. Each merged head must be
in this repo ('fetchCommit'), else the answer is 'Unreadable'.
-}
localWork :: (Git :> es) => [Sha] -> Eff es LocalWork
localWork = send . LocalWork

-- | Why a worktree is locked, one line: git keeps it with the lock.
newtype LockReason = LockReason Text
    deriving stock (Eq, Show)

-- | A worktree's lock.
data Lock
    = -- | Nor is a main checkout ever, or a path that is no worktree.
      NotLocked
    | LockedNoReason
    | LockedFor LockReason
    deriving stock (Eq, Show)

-- | The lock of the worktree at the path, its directory there or gone; or why git failed.
lockAt :: (Git :> es) => FilePath -> Eff es (Either Text Lock)
lockAt = send . LockAt

-- | What became of a worktree's lock.
data Unlock
    = Unlocked
    | -- | Nor is a main checkout ever, or a path that is no worktree.
      WasNotLocked
    | -- | Someone else's lock, with its reason if it gives one: left as it is.
      KeptLocked (Maybe LockReason)
    deriving stock (Eq, Show)

{- | The worktree at the path unlocked, its directory there or gone, only when
it is locked for exactly this reason; or why git failed.
-}
worktreeUnlock ::
    (Git :> es) => LockReason -> FilePath -> Eff es (Either Text Unlock)
worktreeUnlock reason = send . WorktreeUnlock reason

runGitIO :: (IOE :> es, RoFileSystem :> es) => Eff (Git : es) a -> Eff es a
runGitIO = interpret $ \_ -> \case
    Toplevel -> fmap (Text.unpack . Text.strip) <$> git ["rev-parse", "--show-toplevel"]
    HeadSha -> shaNamed "HEAD"
    HeadBranch ->
        either (const Nothing) (Just . Branch . Text.strip)
            <$> git ["symbolic-ref", "--short", "--quiet", "HEAD"]
    CommonDir ->
        either (const Nothing) (Just . Text.unpack . Text.strip)
            <$> git ["rev-parse", "--path-format=absolute", "--git-common-dir"]
    CommitAt (Branch ref) -> shaNamed (ref <> "^{commit}")
    -- @-M@ pins rename detection, which @diff.renames@ may turn off: a rename counts as one file on every machine.
    Numstat since head' -> git ["diff", "--numstat", "-M", numstatRange since head']
    OriginUrl -> fmap Text.strip <$> git ["remote", "get-url", "origin"]
    WorktreeAdd path (Sha sha) ->
        void <$> git ["worktree", "add", "--detach", Text.pack path, sha]
    WorktreeRemove path removal -> removeWorktree path removal
    WorktreePrune -> void <$> git ["worktree", "prune"]
    WorktreePlace reason path start -> placeWorktree reason path start
    WorktreeLock reason path -> lockWorktree reason path
    WorktreeRecord path -> fmap ((.at) =<<) <$> recordAt path
    FindBranch branch -> branchAt branch
    DefaultBranch -> branchOfOriginHead
    OriginTip branch -> tipOnOrigin branch
    BranchNamed name ->
        git ["check-ref-format", "--branch", name] <&> \case
            Right out | out == name <> "\n" -> Just (Branch name)
            _ -> Nothing
    FetchCommit sha from -> fetchMissing sha from
    FetchBranch (Branch branch) -> void <$> git ["fetch", "--quiet", "origin", branch]
    -- Literal pathspecs: a name holding @*@ or @:@ means itself. Without @-r@ a spec lists one level.
    ListBlobs sha specs ->
        git
            ( ["--literal-pathspecs", "ls-tree", "-z", "-l", "--full-tree", shaText sha, "--"]
                <> map pathspec (NonEmpty.toList specs)
            )
            >>= either broken (pure . parseListing)
    BlobText id' -> decodeUtf8Lenient <$> blob id'
    MergeBase sha base -> bestAncestor sha base
    MergeTree commits -> mergedOnto commits
    TreeOf sha ->
        (treeIn . Text.strip =<<)
            <$> git (unhidden ["rev-parse", "--verify", shaText sha <> "^{tree}"])
    TreeDiff shape tree sha -> changeFrom shape tree sha
    LocalWork merged -> workBeyond merged
    LockAt path -> lockRecorded path
    WorktreeUnlock reason path -> unlockWorktree reason path

-- | The sha a revision names, as git reads it; 'Nothing' for none.
shaNamed :: (IOE :> es, RoFileSystem :> es) => Text -> Eff es (Maybe Sha)
shaNamed revision =
    either (const Nothing) (Field.decode Field.sha . Text.strip)
        <$> git ["rev-parse", "--verify", "--quiet", revision]

removeWorktree ::
    (IOE :> es, RoFileSystem :> es) =>
    FilePath -> Removal -> Eff es (Either Text ())
removeWorktree path = \case
    Forced -> removed ["--force"]
    IfClean -> lostOnRemoval path >>= maybe (removed []) (pure . Left)
    -- One @--force@ takes an unlocked worktree, two a locked one.
    RecordOnly ->
        exists path >>= \case
            True ->
                pure (Left (Text.pack path <> " is there, so more than its record would go"))
            False -> removed ["--force", "--force"]
  where
    removed forced = void <$> git (["worktree", "remove"] <> forced <> [Text.pack path])

placeWorktree ::
    (IOE :> es, RoFileSystem :> es) =>
    LockReason -> FilePath -> StartPoint -> Eff es (Either Text ())
placeWorktree (LockReason reason) path =
    runExceptT . \case
        NewBranch Cut {branch = Branch new, base} ->
            add ["--no-track", "-b", new] =<< fetched base
        AtOrigin branch -> add ["--detach"] =<< fetched branch
        Existing (Detached sha) -> add ["--detach"] (shaText sha)
        Existing (OnBranch branch@(Branch name)) ->
            ExceptT (branchAt branch) >>= \case
                InWorktree _ -> add [] name
                NotCheckedOut -> add [] name
                -- Named in full: by the bare name git may take a tag instead, detached.
                -- Tracking is git's default here. @--track@ would fail in a clone that fetches less.
                OnlyOnOrigin -> add ["-b", name] =<< fetched branch
                Nowhere -> throwE ("no branch " <> name <> " here or on origin")
  where
    -- @--quiet@: the progress git prints first would be read as why it failed.
    add options at =
        void . ExceptT . git $
            ["worktree", "add", "--quiet", "--lock", "--reason", reason]
                <> options
                <> [Text.pack path, at]
    fetched = ExceptT . freshFromOrigin

lockWorktree ::
    (IOE :> es, RoFileSystem :> es) =>
    LockReason -> FilePath -> Eff es (Either Text ())
lockWorktree (LockReason reason) path =
    git ["worktree", "lock", "--reason", reason, Text.pack path] >>= \case
        Right _ -> pure (Right ())
        -- git fails alike for a lock that is there, a main checkout and no worktree.
        Left why -> do
            named <- resolved path
            worktreeRecords <&> \case
                Right records | named `elem` settled records -> Right ()
                _ -> Left why
  where
    -- git lists the main checkout first.
    settled records =
        mapMaybe (.top) (take 1 records <> filter ((/= NotLocked) . (.locked)) records)

branchOfOriginHead ::
    (IOE :> es, RoFileSystem :> es) => Eff es (Either Text Branch)
branchOfOriginHead =
    (maybe (Left "origin's HEAD names no branch") Right . symbolic =<<)
        <$> git ["ls-remote", "--symref", "origin", "HEAD"]
  where
    symbolic =
        fmap Branch
            . listToMaybe
            . mapMaybe (Text.stripPrefix "ref: refs/heads/" . fst)
            . remoteRefs

tipOnOrigin ::
    (IOE :> es, RoFileSystem :> es) => Branch -> Eff es (Either Text Sha)
tipOnOrigin branch@(Branch name) =
    (maybe missing Right . tip =<<) <$> git ["ls-remote", "origin", ref]
  where
    ref = headRef branch
    missing = Left ("no branch " <> name <> " on origin")
    tip out = Field.decode Field.sha . fst =<< find ((== ref) . snd) (remoteRefs out)

fetchMissing ::
    (IOE :> es, RoFileSystem :> es) => Sha -> Fetch -> Eff es (Either Text ())
fetchMissing sha from = runExceptT $ do
    here <- lift (hasCommit sha)
    unless here $ do
        -- An agent may be using its own FETCH_HEAD.
        _ <- ExceptT (git ["fetch", "--quiet", "--no-write-fetch-head", "origin", ref])
        came <- lift (hasCommit sha)
        unless came . throwE $ shaText sha <> " is not on origin's " <> ref
  where
    ref = fetchRef sha from

{- | git exits 1, and says nothing, for a base that names no commit and for
two commits of no common ancestor.
-}
bestAncestor ::
    (IOE :> es, RoFileSystem :> es) => Sha -> Branch -> Eff es (Maybe Sha)
bestAncestor sha (Branch base) =
    exitOne ["rev-parse", "--verify", "--quiet", base <> "^{commit}"] >>= \case
        Nothing -> pure Nothing
        Just commit ->
            exitOne ["merge-base", shaText sha, Text.strip commit] >>= traverse shaIn
  where
    shaIn out =
        maybe (broken ("git merge-base: not a sha: " <> out)) pure
            . Field.decode Field.sha
            . Text.strip
            $ out

mergedOnto ::
    (IOE :> es, RoFileSystem :> es) => Reapply -> Eff es (Either Text Merged)
mergedOnto commits = runExceptT $ do
    base <- ExceptT (oneMergeBase commits.head commits.main)
    let args =
            unhidden
                [ "merge-tree"
                , "--write-tree"
                , "--name-only"
                , shaText base
                , shaText commits.approved
                ]
    (code, bytes) <- lift (gitBytes args)
    let (named, report) = Text.breakOn "\n" (decodeUtf8Lenient bytes)
    except $ case (code, treeIn named) of
        (ExitSuccess, Right tree) -> Right (Clean tree)
        -- A commit the repo lacks exits 1 too, but prints no tree.
        (ExitFailure 1, Right tree) -> Right (Conflicted tree (Text.drop 1 report))
        (ExitSuccess, Left why) -> Left why
        (ExitFailure n, _) -> Left (failed args n "")

changeFrom ::
    (IOE :> es, RoFileSystem :> es) =>
    DiffShape -> TreeId -> Sha -> Eff es (Either Text Text)
changeFrom shape (TreeId tree) sha =
    gitBytes args <&> \case
        (ExitSuccess, bytes) -> Right (decodeUtf8Lenient bytes)
        (ExitFailure code, _) -> Left (failed args code "")
  where
    args =
        unhidden
            [ "diff-tree"
            , case shape of Patch -> "-p"; Stat -> "--stat"
            , "--no-ext-diff"
            , "--no-textconv"
            , "--ignore-submodules=none"
            , tree
            , shaText sha
            ]

-- | The work here that neither origin's branches, fetched first, nor these merged heads hold.
workBeyond :: (IOE :> es, RoFileSystem :> es) => [Sha] -> Eff es LocalWork
workBeyond merged =
    git ["remote"] >>= \case
        Left why -> pure (Unreadable why)
        Right remotes
            | Text.null remotes -> pure NoRemote
            | otherwise ->
                fetchBranches >>= \case
                    Left why -> pure (Unreadable why)
                    Right _ -> either Unreadable (maybe NoLocalWork Holds) <$> held
  where
    -- The refspec is explicit, so a clone that fetches less sees every branch.
    -- No maintenance: it would run on in the background.
    fetchBranches =
        git
            [ "fetch"
            , "--quiet"
            , "--no-auto-maintenance"
            , "--prune"
            , "origin"
            , "+refs/heads/*:refs/remotes/origin/*"
            ]
    held =
        heldOnlyHere
            []
            ["--untracked-files=normal"]
            (map shaText merged <> ["--remotes=origin"])
            "no branch of origin or merged pull request reaches"

-- | git fails alike for no lock, a main checkout and no worktree, so the record decides.
unlockWorktree ::
    (IOE :> es, RoFileSystem :> es) =>
    LockReason -> FilePath -> Eff es (Either Text Unlock)
unlockWorktree reason path =
    runExceptT $
        ExceptT (lockRecorded path) >>= \case
            NotLocked -> pure WasNotLocked
            LockedNoReason -> pure (KeptLocked Nothing)
            LockedFor held
                | held == reason ->
                    Unlocked <$ ExceptT (git ["worktree", "unlock", Text.pack path])
                | otherwise -> pure (KeptLocked (Just held))

-- | The merge base of the two commits, or why there is not exactly one.
oneMergeBase ::
    (IOE :> es, RoFileSystem :> es) => Sha -> Sha -> Eff es (Either Text Sha)
oneMergeBase head' main' =
    (only =<<)
        <$> git (unhidden ["merge-base", "--all", shaText head', shaText main'])
  where
    only out = case traverse (Field.decode Field.sha) (Text.lines out) of
        Just [base] -> Right base
        Just bases ->
            Left $
                shaText head'
                    <> " and main's head "
                    <> shaText main'
                    <> " have "
                    <> tshow (length bases)
                    <> " merge bases, so what main brought in is unclear: rebase the branch on main"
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

lockRecorded ::
    (IOE :> es, RoFileSystem :> es) => FilePath -> Eff es (Either Text Lock)
lockRecorded path = fmap (maybe NotLocked (.locked)) <$> recordAt path

branchAt ::
    (IOE :> es, RoFileSystem :> es) => Branch -> Eff es (Either Text BranchAt)
branchAt branch = runExceptT $ do
    out <- run ["for-each-ref", "--format=%(refname)%00%(worktreepath)", ref]
    -- The pattern also takes each branch below the name, as @a/b@ for @a@.
    case lookup ref . map (Text.breakOn "\0") . Text.lines $ out of
        Just "\0" -> pure NotCheckedOut
        Just holder -> pure . InWorktree . Text.unpack . Text.drop 1 $ holder
        Nothing -> onOrigin <$> run ["ls-remote", "origin", ref]
  where
    run = ExceptT . git
    ref = headRef branch
    onOrigin out = if any ((== ref) . snd) (remoteRefs out) then OnlyOnOrigin else Nowhere

-- | Each line of @git ls-remote@: the sha, or what a symbolic ref names, and the ref.
remoteRefs :: Text -> [(Text, Text)]
remoteRefs = map (fmap (Text.drop 1) . Text.breakOn "\t") . Text.lines

{- | Origin's branch fetched: the remote-tracking ref now at its tip, in
full. The refspec is explicit, so it moves in a clone that fetches less and
never takes a tag of the name. No maintenance: it would run on in the
background, holding a lock the caller's process passed down.
-}
freshFromOrigin ::
    (IOE :> es, RoFileSystem :> es) => Branch -> Eff es (Either Text Text)
freshFromOrigin branch@(Branch name) =
    fmap (const tracking)
        <$> git
            [ "fetch"
            , "--quiet"
            , "--no-auto-maintenance"
            , "origin"
            , "+" <> headRef branch <> ":" <> tracking
            ]
  where
    tracking = "refs/remotes/origin/" <> name

headRef :: Branch -> Text
headRef (Branch name) = "refs/heads/" <> name

-- | A worktree as git records it, its directory there or gone.
data Record = Record
    { top :: Maybe AbsPath
    -- ^ Resolved, as 'resolved' gives a path.
    , at :: Maybe HeadAt
    -- ^ None for a bare repo, which git lists too.
    , locked :: Lock
    }

-- | What git records of the worktree at the path, 'Nothing' for none.
recordAt ::
    (IOE :> es, RoFileSystem :> es) =>
    FilePath -> Eff es (Either Text (Maybe Record))
recordAt path = do
    named <- resolved path
    fmap (find ((== Just named) . (.top))) <$> worktreeRecords

-- | Every worktree git records, the main checkout first.
worktreeRecords ::
    (IOE :> es, RoFileSystem :> es) => Eff es (Either Text [Record])
worktreeRecords =
    fmap
        ( map (record . Text.splitOn "\0")
            . filter (not . Text.null)
            . Text.splitOn "\0\0"
        )
        <$> git ["worktree", "list", "--porcelain", "-z"]
  where
    record fields =
        Record
            { top = absPath . Text.unpack =<< value "worktree " fields
            , at =
                (OnBranch . Branch <$> value "branch refs/heads/" fields)
                    <|> (Detached <$> (Field.decode Field.sha =<< value "HEAD " fields))
            , locked = case value "locked" fields of
                Nothing -> NotLocked
                Just "" -> LockedNoReason
                Just reason -> LockedFor (LockReason (Text.drop 1 reason))
            }
    value label = listToMaybe . mapMaybe (Text.stripPrefix label)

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
    either Just id
        <$> heldOnlyHere
            ["-C", Text.pack path]
            ["--ignored"]
            ["--branches", "--tags", "--remotes"]
            "no branch, tag or remote reaches"

{- | The first file @git status@ lists with these options, else the first
commit of HEAD outside the revisions, told with the words for them; 'Nothing'
for neither, or why git failed. The first argument is git's own options.
-}
heldOnlyHere ::
    (IOE :> es, RoFileSystem :> es) =>
    [Text] -> [Text] -> [Text] -> Text -> Eff es (Either Text (Maybe Text))
heldOnlyHere options listed safe unreached = runExceptT $ do
    files <- run $ ["status", "--porcelain"] <> listed
    if Text.null files
        then commitsHeld <$> run (["rev-list", "HEAD", "--not"] <> safe)
        else pure . Just $ "it holds files: " <> firstOf files
  where
    run = ExceptT . git . (options <>)
    commitsHeld commits
        | Text.null commits = Nothing
        | otherwise =
            Just ("its HEAD holds commits " <> unreached <> ": " <> firstOf commits)
    firstOf = Text.takeWhile (/= '\n')

{- | Stdout, or 'Nothing' when git exits 1; any other failure throws, with
the first line of why.
-}
exitOne :: (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (Maybe Text)
exitOne args =
    gitExit args >>= \case
        Right out -> pure (Just out)
        Left (1, _) -> pure Nothing
        Left (_, why) -> broken why

-- | A failure the caller cannot act on, thrown with why.
broken :: (IOE :> es) => Text -> Eff es a
broken = liftIO . throwIO . userError . Text.unpack

-- | A blob's bytes, as they are: git's own output is text, a file's need not be.
blob :: (IOE :> es, RoFileSystem :> es) => BlobId -> Eff es ByteString
blob (BlobId object) =
    gitBytes ["cat-file", "blob", object] >>= \case
        (ExitSuccess, bytes) -> pure bytes
        (ExitFailure code, _) ->
            broken ("git cat-file blob " <> object <> ": exit " <> tshow code)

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
