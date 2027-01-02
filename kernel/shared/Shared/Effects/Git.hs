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
    originRepoHere,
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
    switchTo,
    BranchUse (..),
    BranchAt (..),
    findBranch,
    defaultBranch,
    originTip,
    branchNamed,
    Fetch (..),
    fetchCommit,
    fetchCommits,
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
) where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, (:>))
import Effectful.Dispatch.Dynamic (send)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (originRepo)
import Shared.Stored.FilePath (FileAt (..), Path)
import Shared.Stored.GitTree (BlobId (..), Listed (..), Spec (..))
import Shared.Stored.LineCounts (LineCounts, lineCountsOf)
import Shared.Stored.MergedTree (Merged (..), TreeId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo,
    Sha (..),
    branchText,
    shaText,
    trackingBranch,
 )
import Shared.Stored.Words (tshow)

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
    SwitchTo :: BranchUse -> HeadAt -> Git m (Either Text ())
    FindBranch :: Branch -> Git m (Either Text BranchAt)
    DefaultBranch :: Git m (Either Text Branch)
    OriginTip :: Branch -> Git m (Either Text Sha)
    BranchNamed :: Text -> Git m (Maybe Branch)
    FetchCommit :: Sha -> Fetch -> Git m (Either Text ())
    FetchCommits :: [Sha] -> Git m (Either Text ())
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
    OriginBranch base -> branchText (trackingBranch base)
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

{- | The GitHub repo of the current directory's @origin@, if it names one: a
repo with no @origin@, or another host's, has none.
-}
originRepoHere :: (Git :> es) => Eff es (Maybe Repo)
originRepoHere = either (const Nothing) originRepo <$> originUrl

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

{- | The worktree here switched to the branch or the commit, its local changes
kept; or why git refused, as for a file in the way, or a rebase under way.
Then nothing changed. A branch only origin has is refused too: none is made here.
-}
switchTo :: (Git :> es) => BranchUse -> HeadAt -> Eff es (Either Text ())
switchTo use = send . SwitchTo use

-- | Whether a branch another worktree is on may be switched to.
data BranchUse
    = -- | Refused, git's rule.
      Alone
    | -- | Both are then on it, for a caller that takes the other one off it next.
      Shared
    deriving stock (Eq, Show)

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

{- | The commits in this repo: those it lacks come from origin by their shas in
one fetch, and there is none when it has them all. Or why not: origin does not
serve one of them, and then none came, or it did not answer in time.
-}
fetchCommits :: (Git :> es) => [Sha] -> Eff es (Either Text ())
fetchCommits = send . FetchCommits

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
stay, at 'Shared.Effects.Impl.Git.unhidden'.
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

-- | The ref @git fetch origin@ asks for to get the commit.
fetchRef :: Sha -> Fetch -> Text
fetchRef sha = \case
    ShaOnOrigin -> shaText sha
    PullHead n -> "pull/" <> tshow n <> "/head"
