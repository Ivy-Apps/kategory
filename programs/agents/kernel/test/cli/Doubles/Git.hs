{- | A worktree as git reports it: its git dir, HEAD, branch, the
@--numstat@ of each commit against each base the repo has, the commits it
has and origin can send, the files at its commits and their merge bases. Or no git on the
@PATH@ at all. A directory in one of the other worktrees ('OtherTops') is
in that one; a worktree added or removed joins or leaves them, its
directories on the disk with it. Every worktree shares HEAD and branch, but
one placed on a branch or a commit has its own; each has its own lock
('Checkouts' both) and its own 'Reach'.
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

import Control.Applicative ((<|>))
import Data.ByteString qualified as ByteString
import Data.Functor ((<&>))
import Data.List (isPrefixOf, nub, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Doubles.FileSystem (Disk (..), absolute, ancestors)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, evalState, get, gets, modify, put)
import Effects.Git (
    BranchAt (..),
    Cut (..),
    DiffShape,
    Fetch (..),
    Git (..),
    HeadAt (..),
    LocalWork (..),
    Lock (..),
    LockReason,
    Reapply,
    Removal (..),
    Since,
    StartPoint (..),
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
    , originBranches :: [Branch]
    -- ^ Origin's branches, its default first, as the calls that ask origin see them.
    , originTips :: [(Branch, Sha)]
    -- ^ Where those of them are that are not at HEAD.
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

-- | What the placed worktrees are on, which are locked, and the repo's branches.
data Checkouts = Checkouts
    { heads :: Map FilePath HeadAt
    -- ^ By top, of a worktree in 'OtherTops'; one not here is on what every worktree shares.
    , locks :: Map FilePath (Maybe LockReason)
    -- ^ By top, each with its reason if it has one.
    , branches :: [(Branch, Sha)]
    -- ^ The local branches besides the shared one, each with its tip.
    }
    deriving stock (Eq, Show)

noCheckouts :: Checkouts
noCheckouts = Checkouts {heads = Map.empty, locks = Map.empty, branches = []}

runGitScripted ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree ->
    Eff (Git : es) a ->
    Eff es a
runGitScripted worktree = reinterpret (evalState (Fetched [])) $ \_ -> \case
    -- A main worktree's git dir is its top's @.git@.
    Toplevel -> fmap takeDirectory <$> gitDirHere worktree
    HeadSha ->
        headHere worktree >>= \case
            Just (Detached sha) -> pure (Just sha)
            Just (OnBranch branch) -> gets @Checkouts (lookup branch . (.branches))
            Nothing -> pure worktree.head
    HeadBranch ->
        headHere worktree <&> \case
            Just (OnBranch branch) -> Just branch
            Just (Detached _) -> Nothing
            Nothing -> worktree.branch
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
        taken <- pathTaken top
        here <- gitDirHere worktree
        case (here, taken) of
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
            (Right _, False) -> Right () <$ added top
    WorktreeRemove path removal -> do
        top <- absolute path
        known <- gets (\(OtherTops tops) -> top `elem` tops)
        -- Every file on the disk is a change, an ignored one too: a worktree
        -- is added with none. No worktree has a commit of its own, as
        -- no call makes one, so none holds one a removal would lose.
        changed <- gets @Disk (any (under top) . Map.keys . (.files))
        let removed = do
                modify (\(OtherTops tops) -> OtherTops (filter (/= top) tops))
                modify (forgotten [top])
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
                            <> ( case removal of
                                    Forced -> "--force "
                                    IfClean -> ""
                                    RecordOnly -> "--force --force "
                               )
                            <> Text.pack path
                            <> ": fatal: '"
                            <> Text.pack path
                            <> why
                        )
                    )
        locked <- gets @Checkouts (Map.member top . (.locks))
        standing <- gets @Disk (\d -> Set.member top d.dirs || Map.member top d.files)
        case removal of
            RecordOnly | standing -> refused "' is there"
            _ | not known -> refused "' is not a working tree"
            RecordOnly -> removed
            _ | locked -> refused "' is locked"
            Forced -> removed
            IfClean
                | changed ->
                    refused "' contains modified or untracked files, use --force to delete it"
                | otherwise -> removed
    WorktreePrune -> do
        dirs <- gets @Disk (.dirs)
        locks <- gets @Checkouts (.locks)
        OtherTops tops <- get
        let (kept, gone) = partition (\top -> Set.member top dirs || Map.member top locks) tops
        put (OtherTops kept)
        modify (forgotten gone)
        pure (Right ())
    WorktreePlace reason path start -> do
        top <- absolute path
        here <- gitDirHere worktree
        taken <- pathTaken top
        let refused why = pure (Left ("git worktree add " <> Text.pack path <> ": fatal: " <> why))
            place at
                | taken = refused "the path already exists"
                | otherwise = do
                    added top
                    modify @Checkouts
                        ( \c ->
                            c
                                { heads = Map.insert top at c.heads
                                , locks = Map.insert top (Just reason) c.locks
                                }
                        )
                    pure (Right ())
            create branch tip = modify @Checkouts (\c -> c {branches = (branch, tip) : c.branches})
            fetched branch@(Branch name) use = case tipOnOrigin worktree branch of
                Just tip -> use tip
                Nothing ->
                    pure
                        (Left ("git fetch origin: fatal: couldn't find remote ref refs/heads/" <> name))
        case (here, start) of
            (Left why, _) -> pure (Left why)
            (Right _, NewBranch cut) -> fetched cut.base $ \tip ->
                branchIn worktree cut.branch >>= \case
                    Just _ -> refused "a branch of that name already exists"
                    -- As in git, the branch stays when the path is then refused.
                    Nothing -> create cut.branch tip >> place (OnBranch cut.branch)
            (Right _, AtOrigin branch) -> fetched branch (place . Detached)
            (Right _, Existing (Detached sha)) ->
                has worktree sha >>= \case
                    True -> place (Detached sha)
                    False -> refused "invalid reference"
            (Right _, Existing (OnBranch branch)) ->
                branchIn worktree branch >>= \case
                    Just (InWorktree _) -> refused "the branch is already used by worktree"
                    Just _ -> place (OnBranch branch)
                    Nothing -> fetched branch $ \tip -> create branch tip >> place (OnBranch branch)
    WorktreeLock reason path -> do
        top <- absolute path
        OtherTops tops <- get
        if top `elem` tops
            then
                Right ()
                    <$ modify @Checkouts
                        (\c -> c {locks = Map.insertWith (\_ held -> held) top (Just reason) c.locks})
            else
                pure $
                    if Right top == (takeDirectory <$> worktree.gitDir)
                        then Right ()
                        else
                            Left ("git worktree lock " <> Text.pack path <> ": fatal: not a working tree")
    WorktreeRecord path -> do
        top <- absolute path
        OtherTops tops <- get
        gitDirHere worktree >>= \case
            Left why -> pure (Left why)
            Right _
                | top `elem` tops || Right top == (takeDirectory <$> worktree.gitDir) ->
                    Right . (<|> sharedHead worktree)
                        <$> gets @Checkouts (Map.lookup top . (.heads))
                | otherwise -> pure (Right Nothing)
    FindBranch branch ->
        gitDirHere worktree >>= \case
            Left why -> pure (Left why)
            Right _ ->
                branchIn worktree branch <&> \case
                    Just found -> Right found
                    Nothing
                        | isNothing worktree.origin ->
                            Left
                                "git ls-remote origin: fatal: 'origin' does not appear to be a git repository"
                        | onOriginNow worktree branch -> Right OnlyOnOrigin
                        | otherwise -> Right Nowhere
    DefaultBranch ->
        pure $ case (worktree.origin, worktree.originBranches) of
            (Nothing, _) ->
                Left
                    "git ls-remote origin: fatal: 'origin' does not appear to be a git repository"
            (Just _, branch : _) -> Right branch
            (Just _, []) -> Left "origin's HEAD names no branch"
    OriginTip branch@(Branch name) ->
        pure
            ( maybe
                (Left ("no branch " <> name <> " on origin"))
                Right
                (tipOnOrigin worktree branch)
            )
    BranchNamed name -> pure (if refName name then Just (Branch name) else Nothing)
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

{- | Whether the path is one git adds no worktree at: a file, a directory
with entries or a worktree it still records, its directory gone or not. It
takes an empty directory.
-}
pathTaken ::
    (State Disk :> es, State OtherTops :> es) => FilePath -> Eff es Bool
pathTaken top = do
    OtherTops tops <- get
    onDisk <-
        gets @Disk
            ( \d ->
                Map.member top d.files
                    || any
                        (\entry -> entry /= top && under top entry)
                        (Set.toList d.dirs <> Map.keys d.files)
            )
    pure (onDisk || top `elem` tops)

-- | A worktree at this top from now on, its directories on the disk.
added :: (State Disk :> es, State OtherTops :> es) => FilePath -> Eff es ()
added top = do
    modify (\(OtherTops known) -> OtherTops (top : known))
    modify @Disk
        (\d -> d {dirs = d.dirs <> Set.fromList ((top </> ".git") : ancestors top)})

-- | What worktrees no longer recorded were on and their locks, dropped.
forgotten :: [FilePath] -> Checkouts -> Checkouts
forgotten tops checkouts =
    checkouts
        { heads = Map.withoutKeys checkouts.heads (Set.fromList tops)
        , locks = Map.withoutKeys checkouts.locks (Set.fromList tops)
        }

-- | What the worktree the current directory is in was placed on, if it was.
headHere ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree -> Eff es (Maybe HeadAt)
headHere worktree =
    gitDirHere worktree >>= \case
        Left _ -> pure Nothing
        Right at -> gets @Checkouts (Map.lookup (takeDirectory at) . (.heads))

-- | What every worktree not placed is on.
sharedHead :: Worktree -> Maybe HeadAt
sharedHead worktree = (OnBranch <$> worktree.branch) <|> (Detached <$> worktree.head)

-- | Where the branch is in this repo, 'Nothing' when it has none of the name.
branchIn ::
    (State Checkouts :> es) => Worktree -> Branch -> Eff es (Maybe BranchAt)
branchIn worktree branch =
    gets @Checkouts $ \checkouts ->
        let placed = [top | (top, OnBranch on) <- Map.toList checkouts.heads, on == branch]
            main' =
                [ takeDirectory at | worktree.branch == Just branch, Right at <- [worktree.gitDir]
                ]
         in case main' <> placed of
                top : _ -> Just (InWorktree top)
                []
                    | branch `elem` map fst checkouts.branches -> Just NotCheckedOut
                    | otherwise -> Nothing

onOriginNow :: Worktree -> Branch -> Bool
onOriginNow worktree branch = isJust worktree.origin && branch `elem` worktree.originBranches

tipOnOrigin :: Worktree -> Branch -> Maybe Sha
tipOnOrigin worktree branch
    | onOriginNow worktree branch =
        lookup branch worktree.originTips <|> worktree.head
    | otherwise = Nothing

-- | Git's rules for a branch's name (git-check-ref-format(1)).
refName :: Text -> Bool
refName name =
    name /= "HEAD"
        && not ("-" `Text.isPrefixOf` name)
        && not ("." `Text.isSuffixOf` name)
        && all component (Text.splitOn "/" name)
        && not (any (`Text.isInfixOf` name) ["..", "@{"])
        && Text.all (\c -> c > ' ' && c `notElem` ("\DEL~^:?*[\\" :: String)) name
  where
    component part =
        not (Text.null part)
            && not ("." `Text.isPrefixOf` part)
            && not (".lock" `Text.isSuffixOf` part)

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
