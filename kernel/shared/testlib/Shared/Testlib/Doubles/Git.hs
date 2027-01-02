{- | A worktree as git reports it: its git dir, HEAD, branch, the
@--numstat@ of each commit against each base the repo has, the commits it
has and origin can send, the files at its commits and their merge bases. Or no git on the
@PATH@ at all. A directory in one of the other worktrees ('OtherTops') is
in that one; a worktree added or removed joins or leaves them, its
directories on the disk with it. Every worktree shares HEAD and branch, but
one placed on a branch or a commit has its own; each has its own lock
('Checkouts' both) and its own 'Reach'.
-}
module Shared.Testlib.Doubles.Git (
    Worktree (..),
    OtherTops (..),
    Trees (..),
    noTrees,
    Reach (..),
    Checkouts (..),
    noCheckouts,
    runGitScripted,
    Fetched (..),
    runGitFetching,
    runGitMissing,
    interceptingGit,
) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, guard)
import Data.ByteString qualified as ByteString
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (find, toList)
import Data.Functor (($>), (<&>))
import Data.List (isPrefixOf, partition, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (
    interpose,
    interpret,
    passthrough,
    reinterpret,
 )
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, get, gets, modify, put, runState)
import Numeric (readHex, showHex)
import Numeric.Natural (Natural)
import Shared.Effects.Git (
    BranchAt (..),
    BranchUse (..),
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
import Shared.Stored.FilePath (parsePath, pathText)
import Shared.Stored.GitTree (
    BlobId (..),
    Listed (..),
    Mode (Regular),
    Spec (..),
 )
import Shared.Stored.MergedTree (Merged, TreeId (..))
import Shared.Stored.StepArtifact (Branch (..), Sha (..))
import Shared.Testlib.Doubles.FileSystem (Disk (..), absolute, ancestors)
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
runGitScripted worktree = fmap fst . runGitFetching worktree

-- | The same, with what 'FetchCommit' and 'FetchCommits' brought.
runGitFetching ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree ->
    Eff (Git : es) a ->
    Eff es (a, Fetched)
runGitFetching worktree = reinterpret (runState (Fetched [])) $ \_ -> \case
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
        gitDirHere worktree <&> \here -> either (const Nothing) Just (here *> worktree.gitDir)
    -- Every ref at HEAD, origin's branches too while there is an origin.
    CommitAt (Branch ref)
        | "origin/" `Text.isPrefixOf` ref -> pure (worktree.head <* worktree.origin)
        | otherwise -> pure worktree.head
    Numstat since head' -> pure (numstat worktree since head')
    OriginUrl ->
        pure $
            maybe
                (Left "git remote get-url origin: error: No such remote 'origin'")
                Right
                worktree.origin
    WorktreeAdd path sha -> addWorktree worktree path sha
    WorktreeRemove path removal -> removeWorktree path removal
    WorktreePrune -> do
        dirs <- gets @Disk (.dirs)
        locks <- gets @Checkouts (.locks)
        OtherTops tops <- get
        let (kept, gone) = partition (\top -> Set.member top dirs || Map.member top locks) tops
        put (OtherTops kept)
        modify (forgotten gone)
        pure (Right ())
    WorktreePlace reason path start -> placeWorktree worktree reason path start
    WorktreeLock reason path -> lockWorktree worktree reason path
    WorktreeRecord path -> do
        top <- absolute path
        OtherTops tops <- get
        placedOn <- gets @Checkouts (Map.lookup top . (.heads))
        gitDirHere worktree <&> \here ->
            here $> do
                guard $ top `elem` tops || isMainTop worktree top
                placedOn <|> sharedHead worktree
    SwitchTo use target -> switchHere worktree use target
    FindBranch branch -> findBranchIn worktree branch
    DefaultBranch ->
        pure $ case (worktree.origin, worktree.originBranches) of
            (Nothing, _) -> Left lsRemoteFailed
            (Just _, branch : _) -> Right branch
            (Just _, []) -> Left "origin's HEAD names no branch"
    OriginTip branch@(Branch name) ->
        pure $
            maybe
                (Left ("no branch " <> name <> " on origin"))
                Right
                (tipOnOrigin worktree branch)
    BranchNamed name -> pure (if refName name then Just (Branch name) else Nothing)
    FetchCommit sha from ->
        has worktree sha >>= \case
            True -> pure (Right ())
            False -> traverse (\() -> fetchedNow [sha]) (fromOrigin worktree sha from)
    FetchCommits shas ->
        filterM (fmap not . has worktree) shas >>= \case
            [] -> pure (Right ())
            lacking -> traverse (\() -> fetchedNow lacking) (servedBySha worktree lacking)
    ListBlobs sha@(Sha text) specs ->
        whenHeld worktree sha ("git ls-tree: fatal: not a tree object " <> text) $
            listBlobs worktree sha specs
    BlobText (BlobId object) -> case [drop n (texts worktree) | (n, "") <- readHex (Text.unpack object)] of
        [found : _] -> pure found
        _ -> gitThrows ("git cat-file blob " <> object <> ": exit 128")
    -- Origin's every branch is at HEAD, as 'CommitAt' reads it before and after.
    FetchBranch (Branch branch) ->
        pure $
            maybe
                (Left ("git fetch --quiet origin " <> branch <> noOrigin))
                (const (Right ()))
                worktree.origin
    MergeBase sha@(Sha text) base ->
        whenHeld
            worktree
            sha
            ("git merge-base: fatal: Not a valid commit name " <> text)
            $ lookup (sha, base) worktree.mergeBases
    MergeTree commits -> pure (scripted "merge-tree" commits worktree.trees.merged)
    TreeOf sha -> pure (scripted "rev-parse" sha worktree.trees.ofCommits)
    TreeDiff shape tree sha ->
        pure (scripted "diff-tree" (shape, tree, sha) worktree.trees.diffs)
    LocalWork merged ->
        gitDirHere worktree >>= either (pure . Unreadable) (localWork worktree merged)
    LockAt path -> do
        lock <- lockOn =<< absolute path
        fmap (const (maybe NotLocked (maybe LockedNoReason LockedFor) lock))
            <$> gitDirHere worktree
    WorktreeUnlock reason path -> unlockWorktree worktree reason path

numstat :: Worktree -> Since -> Sha -> Either Text Text
numstat worktree since head' =
    maybe (Left unknown) Right $ lookup (since, head') worktree.numstats
  where
    range = numstatRange since head'
    unknown =
        "git diff --numstat -M "
            <> range
            <> ": fatal: ambiguous argument '"
            <> range
            <> "': unknown revision or path not in the working tree."

switchHere ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree -> BranchUse -> HeadAt -> Eff es (Either Text ())
switchHere worktree use target =
    gitDirHere worktree >>= \case
        Left why -> pure (Left why)
        Right at -> do
            let top = takeDirectory at
            holder <- case target of
                OnBranch branch -> branchIn worktree branch
                Detached _ -> pure (Just NotCheckedOut)
            case holder of
                Just (InWorktree other)
                    | other /= top && use == Alone ->
                        pure
                            ( Left
                                ("git switch: fatal: already used by worktree at '" <> Text.pack other <> "'")
                            )
                Nothing -> pure (Left "git switch: fatal: invalid reference")
                _ -> Right () <$ modify (\c -> c {heads = Map.insert top target c.heads})

addWorktree ::
    (State Disk :> es, State OtherTops :> es) =>
    Worktree -> FilePath -> Sha -> Eff es (Either Text ())
addWorktree worktree path (Sha sha) = do
    top <- absolute path
    taken <- pathTaken top
    gitDirHere worktree >>= \case
        Left why -> pure (Left why)
        Right _
            | taken -> pure (Left exists)
            | otherwise -> Right () <$ added top
  where
    exists =
        "git worktree add --detach "
            <> Text.pack path
            <> " "
            <> sha
            <> ": fatal: '"
            <> Text.pack path
            <> "' already exists"

removeWorktree ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    FilePath -> Removal -> Eff es (Either Text ())
removeWorktree path removal = do
    top <- absolute path
    known <- gets (\(OtherTops tops) -> top `elem` tops)
    -- Every file on the disk is a change, an ignored one too: a worktree
    -- is added with none. No worktree has a commit of its own, as
    -- no call makes one, so none holds one a removal would lose.
    changed <- gets @Disk (any (under top) . Map.keys . (.files))
    locked <- gets @Checkouts (Map.member top . (.locks))
    standing <- gets @Disk (\d -> Set.member top d.dirs || Map.member top d.files)
    case removal of
        RecordOnly | standing -> refused "' is there"
        _ | not known -> refused "' is not a working tree"
        RecordOnly -> removed top
        _ | locked -> refused "' is locked"
        Forced -> removed top
        IfClean
            | changed ->
                refused "' contains modified or untracked files, use --force to delete it"
            | otherwise -> removed top
  where
    refused why =
        pure . Left $
            "git worktree remove "
                <> flags
                <> Text.pack path
                <> ": fatal: '"
                <> Text.pack path
                <> why
    flags = case removal of
        Forced -> "--force "
        IfClean -> ""
        RecordOnly -> "--force --force "

-- | No worktree at this top from now on, nor anything of it on the disk.
removed ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    FilePath -> Eff es (Either Text ())
removed top = do
    modify (\(OtherTops tops) -> OtherTops (filter (/= top) tops))
    modify (forgotten [top])
    modify @Disk $ \d ->
        d
            { dirs = Set.filter (not . under top) d.dirs
            , files = Map.filterWithKey (\file _ -> not (under top file)) d.files
            }
    pure (Right ())

placeWorktree ::
    ( State Disk :> es
    , State OtherTops :> es
    , State Checkouts :> es
    , State Fetched :> es
    ) =>
    Worktree -> LockReason -> FilePath -> StartPoint -> Eff es (Either Text ())
placeWorktree worktree reason path start = do
    top <- absolute path
    taken <- pathTaken top
    here <- gitDirHere worktree
    begun <- begin worktree refused start
    case here *> begun of
        Left why -> pure (Left why)
        Right (made, at) -> do
            -- As in git, the branch stays when the path is then refused.
            modify @Checkouts (\c -> c {branches = toList made <> c.branches})
            if taken
                then pure . Left . refused $ "the path already exists"
                else do
                    added top
                    modify @Checkouts $ \c ->
                        c
                            { heads = Map.insert top at c.heads
                            , locks = Map.insert top (Just reason) c.locks
                            }
                    pure (Right ())
  where
    refused why = "git worktree add " <> Text.pack path <> ": fatal: " <> why

{- | The branch a placement makes and its tip, if it makes one, and what the
worktree is then on. Or why git refuses, its words told by the given function.
-}
begin ::
    (State Checkouts :> es, State Fetched :> es) =>
    Worktree ->
    (Text -> Text) ->
    StartPoint ->
    Eff es (Either Text (Maybe (Branch, Sha), HeadAt))
begin worktree refused = \case
    NewBranch cut ->
        branchIn worktree cut.branch <&> \held -> do
            tip <- fetched cut.base
            if isJust held
                then Left (refused "a branch of that name already exists")
                else Right (Just (cut.branch, tip), OnBranch cut.branch)
    AtOrigin branch -> pure ((Nothing,) . Detached <$> fetched branch)
    Existing at@(Detached sha) ->
        has worktree sha <&> \case
            True -> Right (Nothing, at)
            False -> Left (refused "invalid reference")
    Existing at@(OnBranch branch) ->
        branchIn worktree branch <&> \case
            Just (InWorktree _) -> Left (refused "the branch is already used by worktree")
            Just _ -> Right (Nothing, at)
            Nothing -> fetched branch <&> \tip -> (Just (branch, tip), at)
  where
    fetched branch@(Branch name) =
        maybe
            (Left ("git fetch origin: fatal: couldn't find remote ref refs/heads/" <> name))
            Right
            (tipOnOrigin worktree branch)

lockWorktree ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree -> LockReason -> FilePath -> Eff es (Either Text ())
lockWorktree worktree reason path = do
    top <- absolute path
    OtherTops tops <- get
    if top `elem` tops
        then
            Right ()
                <$ modify @Checkouts
                    (\c -> c {locks = Map.insertWith (\_ held -> held) top (Just reason) c.locks})
        else
            pure $
                if isMainTop worktree top
                    then Right ()
                    else
                        Left ("git worktree lock " <> Text.pack path <> ": fatal: not a working tree")

unlockWorktree ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree -> LockReason -> FilePath -> Eff es (Either Text Unlock)
unlockWorktree worktree reason path = do
    top <- absolute path
    lock <- lockOn top
    gitDirHere worktree >>= traverse (const (unlocked top lock))
  where
    unlocked top = \case
        Nothing -> pure WasNotLocked
        Just held
            | held == Just reason ->
                Unlocked <$ modify @Checkouts (\c -> c {locks = Map.delete top c.locks})
            | otherwise -> pure (KeptLocked held)

-- | The lock of the worktree at this top, with its reason if it has one.
lockOn ::
    (State Checkouts :> es) => FilePath -> Eff es (Maybe (Maybe LockReason))
lockOn top = gets @Checkouts (Map.lookup top . (.locks))

findBranchIn ::
    (State Disk :> es, State OtherTops :> es, State Checkouts :> es) =>
    Worktree -> Branch -> Eff es (Either Text BranchAt)
findBranchIn worktree branch = do
    here <- gitDirHere worktree
    held <- branchIn worktree branch
    pure (here *> maybe notHere Right held)
  where
    notHere
        | isNothing worktree.origin = Left lsRemoteFailed
        | onOriginNow worktree branch = Right OnlyOnOrigin
        | otherwise = Right Nowhere

listBlobs :: Worktree -> Sha -> NonEmpty Spec -> [Listed]
listBlobs worktree sha specs =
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
  where
    names at = \case
        Exact path -> at == path
        Children dir -> case Text.breakOnEnd "/" (pathText at) of
            (parent, _) -> parent == pathText dir <> "/"
    bytes = ByteString.length . encodeUtf8

-- | The work only the worktree with this git dir holds, these heads merged.
localWork ::
    (State Disk :> es, State Fetched :> es) =>
    Worktree -> [Sha] -> FilePath -> Eff es LocalWork
localWork worktree merged at = do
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
  where
    top = takeDirectory at
    unset = maybe Remoteless (const Pushed) worktree.origin

scripted :: (Eq k) => Text -> k -> [(k, v)] -> Either Text v
scripted command key =
    maybe (Left ("git " <> command <> ": fatal: bad object")) Right . lookup key

-- | The answer when the repo holds the commit, else git throws this.
whenHeld :: (State Fetched :> es) => Worktree -> Sha -> Text -> a -> Eff es a
whenHeld worktree sha why answer =
    has worktree sha >>= \case
        True -> pure answer
        False -> gitThrows why

gitThrows :: Text -> Eff es a
gitThrows = throwIO . userError . Text.unpack

lsRemoteFailed :: Text
lsRemoteFailed = "git ls-remote origin" <> noOrigin

-- | How git ends its error for a call to an origin the repo has not.
noOrigin :: Text
noOrigin = ": fatal: 'origin' does not appear to be a git repository"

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

-- | Whether this is the main worktree's top.
isMainTop :: Worktree -> FilePath -> Bool
isMainTop worktree top = Right top == (takeDirectory <$> worktree.gitDir)

-- | Where the branch is in this repo, 'Nothing' when it has none of the name.
branchIn ::
    (State Checkouts :> es) => Worktree -> Branch -> Eff es (Maybe BranchAt)
branchIn worktree branch =
    gets @Checkouts $ \checkouts ->
        let placed = [top | (top, OnBranch on) <- Map.toList checkouts.heads, on == branch]
            isLocal = branch `elem` map fst checkouts.branches
         in (InWorktree <$> listToMaybe (main' <> placed))
                <|> (NotCheckedOut <$ guard isLocal)
  where
    main' =
        [ takeDirectory at | worktree.branch == Just branch, Right at <- [worktree.gitDir]
        ]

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

{- | The commits origin sent this run of the double, one list per git fetch, the
first one first: the repo has each commit since.
-}
newtype Fetched = Fetched [[Sha]]
    deriving stock (Eq, Show)

fetchedNow :: (State Fetched :> es) => [Sha] -> Eff es ()
fetchedNow shas = modify (\(Fetched before) -> Fetched (before <> [shas]))

-- | Whether the repo holds the commit: one it was given or one it fetched.
has :: (State Fetched :> es) => Worktree -> Sha -> Eff es Bool
has worktree sha =
    (hasCommit worktree sha ||)
        <$> gets (\(Fetched fetches) -> any (sha `elem`) fetches)

-- | Origin's answer to a fetch of a commit the repo lacks.
fromOrigin :: Worktree -> Sha -> Fetch -> Either Text ()
fromOrigin worktree sha@(Sha text) from = case (worktree.origin, from) of
    (_, ShaOnOrigin) -> servedBySha worktree [sha]
    (Nothing, PullHead _) -> fetchFailed [ref] noOrigin
    (Just _, PullHead n) -> case lookup n worktree.pullHeads of
        Just tip | tip == sha -> Right ()
        Just _ -> Left (text <> " is not on origin's " <> ref)
        Nothing -> fetchFailed [ref] (": fatal: couldn't find remote ref " <> ref)
  where
    ref = fetchRef sha from

-- | Origin's answer to one fetch of these commits by sha: all of them, or none.
servedBySha :: Worktree -> [Sha] -> Either Text ()
servedBySha worktree shas = case (worktree.origin, filter (`notElem` worktree.onOrigin) shas) of
    (Nothing, _) -> failing noOrigin
    (Just _, []) -> Right ()
    (Just _, Sha gone : _) ->
        failing (": fatal: remote error: upload-pack: not our ref " <> gone)
  where
    failing = fetchFailed (map (`fetchRef` ShaOnOrigin) shas)

-- | Git's error for a fetch of these refs, ended by why.
fetchFailed :: [Text] -> Text -> Either Text a
fetchFailed refs why =
    Left
        ("git fetch --quiet --no-write-fetch-head origin " <> Text.unwords refs <> why)

{- | Each text committed, once. Its blob is its place here, in hex: one
text has one blob, as git names a blob by its content.
-}
texts :: Worktree -> [Text]
texts worktree = nubOrd (map snd worktree.committed)

blobId :: Worktree -> Text -> BlobId
blobId worktree text =
    BlobId . Text.pack . (`showHex` "") . length . takeWhile (/= text) $
        texts worktree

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
    pure $ maybe worktree.gitDir (Right . (</> ".git")) (find (`under` cwd) tops)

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

{- | The git as this handler answers: it takes each call, and the git
below, to pass a call on to.
-}
interceptingGit ::
    (Git :> es) =>
    (forall m b. (Git m b -> Eff es b) -> Git m b -> Eff es b) ->
    Eff es a ->
    Eff es a
interceptingGit handler = interpose $ \env -> handler (passthrough env)
