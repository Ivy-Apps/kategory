-- | The @git@ on PATH, and what its output says.
module Shared.Effects.Impl.Git (
    runGitIO,
    runGitWithin,
) where

import Control.Applicative ((<|>))
import Control.Exception (throwIO)
import Control.Monad (filterM, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isRight)
import Data.Functor (void, (<&>))
import Data.List (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Effectful (Eff, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Shared.Effects.FileSystem (RoFileSystem, exists, resolved)
import Shared.Effects.Git (
    BranchAt (..),
    BranchUse (..),
    Cut (..),
    DiffShape (..),
    Fetch (..),
    Git (..),
    HeadAt (..),
    LocalWork (..),
    Lock (..),
    LockReason (..),
    Reapply (..),
    Removal (..),
    StartPoint (..),
    Unlock (..),
    fetchRef,
    numstatRange,
 )
import Shared.Effects.Impl.FileSystem (procHere)
import Shared.Show (firstLine)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.Field qualified as Field
import Shared.Stored.GitTree (BlobId (..), parseListing, pathspec)
import Shared.Stored.MergedTree (Merged (..), TreeId (..), parseTreeId)
import Shared.Stored.StepArtifact (
    Branch (..),
    Sha (..),
    branchText,
    headRef,
    shaText,
    trackingBranch,
 )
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
import System.Timeout (timeout)

runGitIO :: (IOE :> es, RoFileSystem :> es) => Eff (Git : es) a -> Eff es a
runGitIO = runGitWithin 60

-- | The same, with the seconds origin has to answer 'fetchCommits'. No other call has a limit.
runGitWithin ::
    (IOE :> es, RoFileSystem :> es) => Int -> Eff (Git : es) a -> Eff es a
runGitWithin limit = interpret $ \_ -> \case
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
    SwitchTo use target ->
        void
            <$> git
                ( ["switch", "--no-guess"]
                    <> ["--ignore-other-worktrees" | use == Shared]
                    <> case target of
                        OnBranch (Branch name) -> [name]
                        Detached sha -> ["--detach", shaText sha]
                )
    FindBranch branch -> branchAt branch
    DefaultBranch -> branchOfOriginHead
    OriginTip branch -> tipOnOrigin branch
    BranchNamed name ->
        git ["check-ref-format", "--branch", name] <&> \case
            Right out | out == name <> "\n" -> Just (Branch name)
            _ -> Nothing
    FetchCommit sha from -> fetchMissing sha from
    FetchCommits shas -> fetchAllMissing limit shas
    -- Told by the branch's name, as a reader knows it, not by the refspec.
    FetchBranch branch@(Branch name) ->
        void . first snd . said (fetching name)
            <$> gitRan id (fetching (refspec branch))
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
  where
    fetching what = ["fetch", "--quiet", "origin", what]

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
        _ <- ExceptT (git (fetchOf [ref]))
        came <- lift (hasCommit sha)
        unless came . throwE $ shaText sha <> " is not on origin's " <> ref
  where
    ref = fetchRef sha from

fetchAllMissing ::
    (IOE :> es, RoFileSystem :> es) => Int -> [Sha] -> Eff es (Either Text ())
fetchAllMissing limit shas =
    filterM (fmap not . hasCommit) shas >>= \case
        [] -> pure (Right ())
        lacking -> void <$> gitWithin limit (fetchOf (map (`fetchRef` ShaOnOrigin) lacking))

-- | The arguments that fetch these refs. An agent may be using its own FETCH_HEAD.
fetchOf :: [Text] -> [Text]
fetchOf refs = ["fetch", "--quiet", "--no-write-fetch-head", "origin"] <> refs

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
treeIn out = maybe (Left ("git named no tree: " <> out)) Right (parseTreeId out)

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
full. No maintenance: it would run on in the background, holding a lock the
caller's process passed down.
-}
freshFromOrigin ::
    (IOE :> es, RoFileSystem :> es) => Branch -> Eff es (Either Text Text)
freshFromOrigin branch =
    fmap (const (trackingRef branch))
        <$> git
            [ "fetch"
            , "--quiet"
            , "--no-auto-maintenance"
            , "origin"
            , refspec branch
            ]

{- | What a fetch of origin's branch moves: its remote-tracking ref, also in a
clone that fetches less, and never a tag of the name.
-}
refspec :: Branch -> Text
refspec branch = "+" <> headRef branch <> ":" <> trackingRef branch

trackingRef :: Branch -> Text
trackingRef branch = "refs/remotes/" <> branchText (trackingBranch branch)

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

hasCommit :: (IOE :> es, RoFileSystem :> es) => Sha -> Eff es Bool
hasCommit sha = isRight <$> git ["cat-file", "-e", shaText sha <> "^{commit}"]

-- | Stdout, or the first line of why git failed.
git :: (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (Either Text Text)
git = fmap (first snd) . gitExit

-- | Stdout, or git's exit code and the first line of why it failed.
gitExit ::
    (IOE :> es, RoFileSystem :> es) => [Text] -> Eff es (Either (Int, Text) Text)
gitExit args = said args <$> gitRan id args

{- | Stdout, or the first line of why git failed, or that these seconds passed:
git is then ended, and the helpers it started with it.
-}
gitWithin ::
    (IOE :> es, RoFileSystem :> es) => Int -> [Text] -> Eff es (Either Text Text)
gitWithin limit args =
    maybe (Left late) (first snd . said args)
        <$> gitRan (timeout (limit * 1000000)) args
  where
    late = failure args ("no reply in " <> tshow limit <> " s")

said :: [Text] -> (ExitCode, String, String) -> Either (Int, Text) Text
said args = \case
    (ExitSuccess, out, _) -> Right (Text.pack out)
    (ExitFailure code, _, err) -> Left (code, failed args code err)

-- | Git's exit code, stdout and stderr, its run wrapped by the first argument.
gitRan ::
    (IOE :> es, RoFileSystem :> es) =>
    (IO (ExitCode, String, String) -> IO a) -> [Text] -> Eff es a
gitRan around args =
    procHere "git" (map Text.unpack args)
        >>= liftIO . around . (`readCreateProcessWithExitCode` "")

-- | Why git failed: the first line of its stderr, or its exit code when it said nothing.
failed :: [Text] -> Int -> String -> Text
failed args code err = failure args $ case firstLine err of
    "" -> "exit " <> tshow code
    line -> line

failure :: [Text] -> Text -> Text
failure args why = "git " <> Text.unwords args <> ": " <> why
