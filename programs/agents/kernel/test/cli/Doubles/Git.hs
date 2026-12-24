{- | A worktree as git reports it: its git dir, HEAD, branch, the
@--numstat@ of each commit against each base the repo has, the commits it
has and origin can send, the files at its commits and their merge bases. Or no git on the
@PATH@ at all. A directory in one of the other worktrees ('OtherTops') is
in that one; a worktree added or removed joins or leaves them, its
directories on the disk with it. Every worktree shares HEAD and branch, but
each has its own lock ('Checkouts') and its own 'Reach'.
-}
module Doubles.Git (
    Worktree (..),
    OtherTops (..),
    Trees (..),
    noTrees,
    Reach (..),
    Checkouts (..),
    noCheckouts,
    runGitScripted,
    runGitMissing,
) where

import Data.ByteString qualified as ByteString
import Data.List (isPrefixOf, nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Doubles.FileSystem (Disk (..), absolute, ancestors)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, evalState, get, gets, modify)
import Effects.Git (
    DiffShape,
    Fetch (..),
    Git (..),
    LocalWork (..),
    Lock (..),
    LockReason,
    Reapply,
    Removal (..),
    Since,
    Unlock (..),
    fetchRef,
    numstatRange,
 )
import Numeric (readHex, showHex)
import Numeric.Natural (Natural)
import State.MergedTree (Merged, TreeId (..))
import State.Review.Adr (BlobId (..), Listed (..), Mode (Regular), Spec (..))
import State.Review.Finding (parsePath, pathText)
import State.Run.Event (Branch (..), Sha (..))
import System.FilePath (splitDirectories, takeDirectory, (</>))
import System.IO.Error (doesNotExistErrorType, mkIOError)

data Worktree = Worktree
    { gitDir :: Either Text FilePath
    -- ^ Or why git found no work tree.
    , head :: Maybe Sha
    , branch :: Maybe Branch
    , numstats :: [((Since, Sha), Text)]
    -- ^ By what the diff runs from and to; a range the repo lacks fails as git does.
    , origin :: Maybe Text
    -- ^ The URL of the remote @origin@ every worktree shares, if there is one.
    , history :: [Sha]
    -- ^ The repo's commits besides HEAD.
    , onOrigin :: [Sha]
    -- ^ The commits origin serves by sha: the repo has one once it fetched it.
    , pullHeads :: [(Natural, Sha)]
    -- ^ Origin's @pull/<n>/head@ refs, each at its PR's head.
    , committed :: [((Sha, Text), Text)]
    -- ^ Each regular file's text at a commit, by its path from the top: the repo has each such commit.
    , mergeBases :: [((Sha, Branch), Sha)]
    -- ^ The merge base of a commit and a base; a pair not listed shares no history, or its base names no commit.
    , trees :: Trees
    , reaches :: Map FilePath Reach
    -- ^ By top. One not here is 'Pushed', or 'Remoteless' while there is no 'origin'.
    }

-- | What git answers of trees; anything not listed is an error, as for a commit the repo lacks.
data Trees = Trees
    { merged :: [(Reapply, Merged)]
    , ofCommits :: [(Sha, TreeId)]
    , diffs :: [((DiffShape, TreeId, Sha), Text)]
    }

noTrees :: Trees
noTrees = Trees {merged = [], ofCommits = [], diffs = []}

-- | Where a worktree's HEAD is besides here, as 'LocalWork' finds it.
data Reach
    = Pushed
    | -- | On no branch of origin: safe only as a merged head.
      Unpushed
    | -- | In a repo of its own with no remote.
      Remoteless
    | -- | Origin does not answer: git's why.
      OriginDown Text
    deriving stock (Eq, Show)

-- | The other worktrees' tops, each with its git dir at its top's @.git@.
newtype OtherTops = OtherTops [FilePath]

-- | Which of the other worktrees are locked, by top, each with its reason if it has one.
newtype Checkouts = Checkouts {locks :: Map FilePath (Maybe LockReason)}
    deriving stock (Eq, Show)

noCheckouts :: Checkouts
noCheckouts = Checkouts {locks = Map.empty}

runGitScripted ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree ->
    Eff (Git : es) a ->
    Eff es a
runGitScripted worktree = reinterpret (evalState (Fetched [])) $ \_ -> \case
    -- A main worktree's git dir is its top's @.git@.
    Toplevel -> fmap takeDirectory <$> gitDirHere worktree
    HeadSha -> pure worktree.head
    HeadBranch -> pure worktree.branch
    -- Every worktree is of the one repo, whose common dir is the main worktree's git dir.
    CommonDir ->
        gitDirHere worktree >>= \case
            Right _ -> pure (either (const Nothing) Just worktree.gitDir)
            Left _ -> pure Nothing
    -- Every ref at HEAD, origin's branches too while there is an origin.
    CommitAt (Branch ref)
        | "origin/" `Text.isPrefixOf` ref -> pure (worktree.head <* worktree.origin)
        | otherwise -> pure worktree.head
    Numstat since head' -> pure $ case lookup (since, head') worktree.numstats of
        Just out -> Right out
        Nothing ->
            Left
                ( "git diff --numstat -M "
                    <> range
                    <> ": fatal: ambiguous argument '"
                    <> range
                    <> "': unknown revision or path not in the working tree."
                )
      where
        range = numstatRange since head'
    OriginUrl ->
        pure
            ( maybe
                (Left "git remote get-url origin: error: No such remote 'origin'")
                Right
                worktree.origin
            )
    WorktreeAdd path (Sha sha) -> do
        top <- absolute path
        -- git takes an empty directory, never a file, one with entries or
        -- a worktree it still records, its directory gone or not.
        OtherTops tops <- get
        onDisk <-
            gets @Disk
                ( \d ->
                    Map.member top d.files
                        || any
                            (\entry -> entry /= top && under top entry)
                            (Set.toList d.dirs <> Map.keys d.files)
                )
        here <- gitDirHere worktree
        case (here, onDisk || top `elem` tops) of
            (Left why, _) -> pure (Left why)
            (Right _, True) ->
                pure
                    ( Left
                        ( "git worktree add --detach "
                            <> Text.pack path
                            <> " "
                            <> sha
                            <> ": fatal: '"
                            <> Text.pack path
                            <> "' already exists"
                        )
                    )
            (Right _, False) -> do
                modify (\(OtherTops known) -> OtherTops (top : known))
                modify @Disk
                    (\d -> d {dirs = d.dirs <> Set.fromList ((top </> ".git") : ancestors top)})
                pure (Right ())
    WorktreeRemove path removal -> do
        top <- absolute path
        known <- gets (\(OtherTops tops) -> top `elem` tops)
        -- Every file on the disk is a change, an ignored one too: a worktree
        -- is added with none. No worktree has a commit of its own, as
        -- every one shares HEAD, so none holds one a removal would lose.
        changed <- gets @Disk (any (under top) . Map.keys . (.files))
        let removed = do
                modify (\(OtherTops tops) -> OtherTops (filter (/= top) tops))
                modify @Disk
                    ( \d ->
                        d
                            { dirs = Set.filter (not . under top) d.dirs
                            , files = Map.filterWithKey (\file _ -> not (under top file)) d.files
                            }
                    )
                pure (Right ())
            refused why =
                pure
                    ( Left
                        ( "git worktree remove "
                            <> (case removal of Forced -> "--force "; IfClean -> "")
                            <> Text.pack path
                            <> ": fatal: '"
                            <> Text.pack path
                            <> why
                        )
                    )
        if not known
            then refused "' is not a working tree"
            else case removal of
                Forced -> removed
                IfClean ->
                    if changed
                        then refused "' contains modified or untracked files, use --force to delete it"
                        else removed
    WorktreePrune -> do
        dirs <- gets @Disk (.dirs)
        Right ()
            <$ modify (\(OtherTops tops) -> OtherTops (filter (`Set.member` dirs) tops))
    FetchCommit sha from ->
        has worktree sha >>= \case
            True -> pure (Right ())
            False -> case fromOrigin worktree sha from of
                Left why -> pure (Left why)
                Right () -> Right () <$ modify (\(Fetched shas) -> Fetched (sha : shas))
    ListBlobs sha@(Sha text) specs ->
        has worktree sha >>= \case
            True ->
                pure
                    [ Listed
                        { path = at
                        , mode = Regular
                        , blob = blobId worktree fileText
                        , size = bytes fileText
                        }
                    | ((commit, name), fileText) <- sortOn (snd . fst) worktree.committed
                    , commit == sha
                    , Just at <- [parsePath name]
                    , any (names at) specs
                    ]
            False ->
                throwIO
                    (userError ("git ls-tree: fatal: not a tree object " <> Text.unpack text))
      where
        names at = \case
            Exact path -> at == path
            Children dir -> case Text.breakOnEnd "/" (pathText at) of
                (parent, _) -> parent == pathText dir <> "/"
        bytes = ByteString.length . encodeUtf8
    BlobText (BlobId object) -> case [drop n (texts worktree) | (n, "") <- readHex (Text.unpack object)] of
        [found : _] -> pure found
        _ ->
            throwIO (userError ("git cat-file blob " <> Text.unpack object <> ": exit 128"))
    -- Origin's every branch is at HEAD, as 'CommitAt' reads it before and after.
    FetchBranch (Branch branch) ->
        pure
            ( maybe
                ( Left
                    ( "git fetch --quiet origin "
                        <> branch
                        <> ": fatal: 'origin' does not appear to be a git repository"
                    )
                )
                (const (Right ()))
                worktree.origin
            )
    MergeBase sha@(Sha text) base ->
        has worktree sha >>= \case
            True -> pure (lookup (sha, base) worktree.mergeBases)
            False ->
                throwIO
                    ( userError
                        ("git merge-base: fatal: Not a valid commit name " <> Text.unpack text)
                    )
    MergeTree commits -> pure (scripted "merge-tree" commits worktree.trees.merged)
    TreeOf sha -> pure (scripted "rev-parse" sha worktree.trees.ofCommits)
    TreeDiff shape tree sha ->
        pure (scripted "diff-tree" (shape, tree, sha) worktree.trees.diffs)
    LocalWork merged ->
        gitDirHere worktree >>= \case
            Left why -> pure (Unreadable why)
            Right at -> do
                let top = takeDirectory at
                    unset = maybe Remoteless (const Pushed) worktree.origin
                -- Every file on the disk is a change, as for a removal.
                changed <-
                    gets @Disk
                        (filter (\file -> under top file && not (under at file)) . Map.keys . (.files))
                known <- and <$> traverse (has worktree) merged
                pure $ case (Map.findWithDefault unset top worktree.reaches, changed) of
                    (Remoteless, _) -> NoRemote
                    (OriginDown why, _) -> Unreadable why
                    (_, file : _) -> Holds ("it holds files: ?? " <> Text.pack file)
                    (_, []) | not known -> Unreadable "git rev-list: fatal: bad object"
                    (Pushed, []) -> NoLocalWork
                    (Unpushed, [])
                        | any (`elem` merged) worktree.head -> NoLocalWork
                        | otherwise -> Holds "its HEAD holds commits no branch of origin reaches"
    LockAt path -> do
        top <- absolute path
        lock <- gets @Checkouts (Map.lookup top . (.locks))
        fmap (const (maybe NotLocked (maybe LockedNoReason LockedFor) lock))
            <$> gitDirHere worktree
    WorktreeUnlock reason path -> do
        top <- absolute path
        lock <- gets @Checkouts (Map.lookup top . (.locks))
        gitDirHere worktree >>= \case
            Left why -> pure (Left why)
            Right _ -> case lock of
                Nothing -> pure (Right WasNotLocked)
                Just held
                    | held == Just reason ->
                        Right Unlocked
                            <$ modify @Checkouts (\c -> c {locks = Map.delete top c.locks})
                    | otherwise -> pure (Right (KeptLocked held))

scripted :: (Eq k) => Text -> k -> [(k, v)] -> Either Text v
scripted command key =
    maybe (Left ("git " <> command <> ": fatal: bad object")) Right . lookup key

-- | The commits origin sent this run of the double: the repo has each one since.
newtype Fetched = Fetched [Sha]

-- | Whether the repo holds the commit: one it was given or one it fetched.
has :: (State Fetched :> es) => Worktree -> Sha -> Eff es Bool
has worktree sha = (hasCommit worktree sha ||) <$> gets (\(Fetched shas) -> sha `elem` shas)

-- | Origin's answer to a fetch of a commit the repo lacks.
fromOrigin :: Worktree -> Sha -> Fetch -> Either Text ()
fromOrigin worktree sha@(Sha text) from = case (worktree.origin, from) of
    (Nothing, _) ->
        Left
            ( "git fetch --quiet --no-write-fetch-head origin "
                <> ref
                <> ": fatal: 'origin' does not appear to be a git repository"
            )
    (Just _, ShaOnOrigin)
        | sha `elem` worktree.onOrigin -> Right ()
        | otherwise ->
            Left
                ( "git fetch --quiet --no-write-fetch-head origin "
                    <> ref
                    <> ": fatal: remote error: upload-pack: not our ref "
                    <> text
                )
    (Just _, PullHead n) -> case lookup n worktree.pullHeads of
        Just tip | tip == sha -> Right ()
        Just _ -> Left (text <> " is not on origin's " <> ref)
        Nothing ->
            Left
                ( "git fetch --quiet --no-write-fetch-head origin "
                    <> ref
                    <> ": fatal: couldn't find remote ref "
                    <> ref
                )
  where
    ref = fetchRef sha from

{- | Each text committed, once. Its blob is its place here, in hex: one
text has one blob, as git names a blob by its content.
-}
texts :: Worktree -> [Text]
texts worktree = nub (map snd worktree.committed)

blobId :: Worktree -> Text -> BlobId
blobId worktree text =
    BlobId (Text.pack (showHex (length (takeWhile (/= text) (texts worktree))) ""))

-- | Whether the repo was given the commit: its HEAD, one in its history, or one a file was committed at.
hasCommit :: Worktree -> Sha -> Bool
hasCommit worktree sha =
    Just sha == worktree.head
        || sha `elem` worktree.history
        || any ((== sha) . fst . fst) worktree.committed

-- | The git dir of the worktree the current directory is in.
gitDirHere ::
    (State Disk :> es, State OtherTops :> es) =>
    Worktree -> Eff es (Either Text FilePath)
gitDirHere worktree = do
    cwd <- gets @Disk (.cwd)
    OtherTops tops <- get
    pure $ case [top | top <- tops, under top cwd] of
        top : _ -> Right (top </> ".git")
        [] -> worktree.gitDir

-- | Whether the path is the top or in it.
under :: FilePath -> FilePath -> Bool
under top path = splitDirectories top `isPrefixOf` splitDirectories path

-- | No git to start: every call throws as the real spawn does, does-not-exist.
runGitMissing :: Eff (Git : es) a -> Eff es a
runGitMissing = interpret $ \_ _ ->
    throwIO
        ( mkIOError
            doesNotExistErrorType
            "readCreateProcessWithExitCode: posix_spawnp"
            Nothing
            (Just "git")
        )
