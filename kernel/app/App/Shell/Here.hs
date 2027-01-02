-- | Where a command runs: its session, worktree and checkout, git's origin and the worktrees it adds.
module App.Shell.Here (
    contextLimits,
    runDeadline,
    toolsOffered,
    harnessTools,
    relayLauncher,
    toplevelAt,
    gitAt,
    checkoutAt,
    loadSteps,
    stateHomeHere,
    userHome,
    launchFolder,
    ownWorktree,
    noStateHome,
    cdLine,
    commonDirAt,
    nextAt,
    ownWorktreeAdded,
    whyNotAdded,
    worktreeAdded,
    isWorktree,
    topPath,
    worktreeAt,
    inWorktree,
    stateSession,
    newSession,
    newRunId,
    worktreeHere,
) where

import App.Next (HarnessTool (..), Tools)
import App.Route (cdThen)
import App.Shell.Program (Shell)
import Control.Exception (IOException)
import Control.Monad qualified as Monad
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Aeson qualified as Aeson
import Data.Bifunctor (bimap)
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Functor ((<&>))
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Exception (throwIO, try, tryJust)
import Engine.Run.Deadline (epochDeadline)
import Engine.Run.Stored.Principal qualified as Ask (Op (..))
import Engine.Run.Stored.Span (Checkout (..))
import Engine.Store.Path (stateHome)
import Processes.Handover.Api (ContextLimits)
import Processes.Hooks.Api (ToolName (..))
import Run.Place qualified as Place
import Run.Table (Steps, parseRoles, parseSteps)
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Random (Random, randomBytes)
import Shared.Id qualified as Event (newSessionId)
import Shared.Stored.Artifact (AbsPath, absPath, absPathText, pathText)
import Shared.Stored.Id (RunId, SessionId (..), parseRunId, parseSessionId)
import Shared.Stored.StepArtifact (Branch (..), Sha)
import Shared.Stored.Words (hexText)
import System.FilePath (isAbsolute)
import System.IO.Error (isDoesNotExistError)

{- | The context limits @AGENT_CONTEXT_LIMITS@ names (@hooks/context.json@):
none when it names no file, so the hook records nothing. A file that does not
read is told.
-}
contextLimits ::
    (Environment :> es, RoFileSystem :> es) =>
    Eff es (Either Text (Maybe ContextLimits))
contextLimits =
    lookupEnv "AGENT_CONTEXT_LIMITS" >>= \case
        Nothing -> pure (Right Nothing)
        Just path ->
            FileSystem.readText path <&> \case
                Nothing -> Left (unread path "no such file")
                Just text ->
                    bimap
                        (unread path . Text.pack)
                        Just
                        (Aeson.eitherDecodeStrict (encodeUtf8 text))
  where
    unread path why =
        "state hook context: AGENT_CONTEXT_LIMITS "
            <> Text.pack path
            <> ": "
            <> why
            <> "\n"

{- | The deadline @REVIEW_DEADLINE@ gives the run: none when unset. A
value that is no deadline is refused, never read as none: a run would
then outlive its job.
-}
runDeadline :: (Environment :> es) => Eff es (Either Failure (Maybe UTCTime))
runDeadline =
    traverse (deadline . Text.pack) <$> lookupEnv "REVIEW_DEADLINE"
  where
    deadline raw = maybe (Left (noDeadline raw)) Right (epochDeadline raw)
    noDeadline raw =
        Failure
            BadInput
            ("REVIEW_DEADLINE " <> raw)
            "it is no whole number of seconds since the Unix epoch"
            ( pure
                "unset REVIEW_DEADLINE  # a run with no deadline; else export it as epoch seconds"
            )

{- | The op of each tool the harness names ('harnessTools'): the tool's
name, which only the harness knows, is read where it is printed.
-}
toolsOffered :: (Environment :> es) => Eff es (Set Ask.Op)
toolsOffered = Set.fromList . map toolOp . Map.keys <$> harnessTools

-- | The tools the harness names, each in its variable ('toolVariable'): none when unset or empty.
harnessTools :: (Environment :> es) => Eff es Tools
harnessTools = Map.fromList . catMaybes <$> traverse named [minBound .. maxBound]
  where
    named tool =
        lookupEnv (toolVariable tool) <&> \case
            Just name@(_ : _) -> Just (tool, ToolName (Text.pack name))
            _ -> Nothing

toolVariable :: HarnessTool -> String
toolVariable = \case
    SpawnerTool -> "STATE_SPAWNER"
    ContinuerTool -> "STATE_CONTINUER"

toolOp :: HarnessTool -> Ask.Op
toolOp = \case
    SpawnerTool -> Ask.Spawner
    ContinuerTool -> Ask.Continuer

-- | The launcher @AGENT_RELAY@ names, which starts a successor session: none when unset or empty.
relayLauncher :: (Shell es) => Eff es (Maybe Text)
relayLauncher =
    fmap Text.pack . Monad.mfilter (not . null) <$> lookupEnv "AGENT_RELAY"

-- | The top of the git worktree a directory is in, as 'gitAt' reads it.
toplevelAt ::
    (Git :> es, RoFileSystem :> es) => FilePath -> Eff es (Maybe FilePath)
toplevelAt dir = gitAt dir (either (const Nothing) Just <$> Git.toplevel)

{- | What git reads in a directory; none for one in no worktree, or no
directory. Only entering the directory may fail as gone: git failing to
start throws too, a missing binary as does-not-exist, so it is caught apart
and rethrown, a fault to tell, never a removed worktree.
-}
gitAt ::
    (Git :> es, RoFileSystem :> es) =>
    FilePath -> Eff es (Maybe a) -> Eff es (Maybe a)
gitAt dir read' =
    tryJust
        (Monad.guard . isDoesNotExistError)
        (FileSystem.inDirectory dir (try read'))
        >>= \case
            Right (Right found) -> pure found
            Right (Left (e :: IOException)) -> throwIO e
            Left () -> pure Nothing

-- | The common dir of the repo a directory is in, as 'gitAt' reads it.
commonDirAt ::
    (Git :> es, RoFileSystem :> es) => AbsPath -> Eff es (Maybe Place.CommonDir)
commonDirAt dir = fmap Place.CommonDir <$> gitAt (absPathText dir) Git.commonDir

{- | The checkout a directory is in, as 'gitAt' reads it: its worktree's top
and HEAD, or none in no worktree, or one with no commit yet.
-}
checkoutAt :: (Git :> es, RoFileSystem :> es) => FilePath -> Eff es Checkout
checkoutAt dir =
    fromMaybe NoRepo
        <$> gitAt
            dir
            ( (\top head' -> InRepo <$> either (const Nothing) absPath top <*> head')
                <$> Git.toplevel
                <*> Git.headSha
            )

{- | The flows' step table and the roles' families, which the installed
@state@ names in @STATE_STEPS@ and @STATE_ROLES@: its wrapper sets both, so
a hook, a sandbox or a bare @env -i@ call reads them as any other.
-}
loadSteps ::
    (Environment :> es, RoFileSystem :> es) => Eff es (Either Failure Steps)
loadSteps = runExceptT $ do
    roles <- table "STATE_ROLES" "the roles' families" parseRoles
    table "STATE_STEPS" "the flows' step table" (parseSteps roles)
  where
    table ::
        (Environment :> es, RoFileSystem :> es) =>
        Text ->
        Text ->
        (LBS.ByteString -> Either [Text] a) ->
        ExceptT Failure (Eff es) a
    table name what parse = do
        path <-
            ExceptT $ maybe (Left (unset name what)) Right <$> lookupEnv (Text.unpack name)
        raw <- lift (FileSystem.readBytes path)
        except . Bifunctor.first (unparsed what path) . parse $ LBS.fromStrict raw
    unset name what =
        Failure
            Outage
            (name <> " is not set")
            ("it names " <> what)
            (pure "run the installed state, which sets it")
    unparsed what path whys =
        Failure
            Outage
            (what <> " " <> Text.pack path)
            (Text.intercalate "; " whys)
            (pure "rebuild the installed state")

{- | The kernel's directory ('stateHome'), its symlinks resolved, as a child
run's own worktree is named under it ('Place.StateHome'); none where neither
@XDG_STATE_HOME@ nor @HOME@ is absolute.
-}
stateHomeHere ::
    (Environment :> es, RoFileSystem :> es) => Eff es (Maybe Place.StateHome)
stateHomeHere =
    (stateHome <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME")
        >>= traverse (fmap Place.StateHome . FileSystem.resolved)

-- | @$HOME@ with its links followed, as git names a worktree's top; none where it is unset or not absolute.
userHome :: (Environment :> es, RoFileSystem :> es) => Eff es (Maybe AbsPath)
userHome =
    traverse FileSystem.resolved . Monad.mfilter isAbsolute =<< lookupEnv "HOME"

{- | A run's launch folder settled ('Place.Launch'). The relay and the end of
the run both read it here, so the end finds the relay worktree the relay made.
-}
launchFolder :: (RoFileSystem :> es) => AbsPath -> Eff es AbsPath
launchFolder dir = do
    followed <- FileSystem.resolved (absPathText linked)
    FileSystem.absolute (Place.launchJoined followed rest)
  where
    (linked, rest) = Place.launchSplit dir

-- | The run's own worktree, were it a child placed in one ('Place.childWorktree').
ownWorktree :: Maybe Place.StateHome -> RunId -> Maybe AbsPath
ownWorktree home run = (`Place.childWorktree` run) =<< home

noStateHome :: Failure
noStateHome =
    Failure
        Outage
        "the child's own worktree"
        "neither XDG_STATE_HOME nor HOME is an absolute path, so it has no place"
        (pure "export HOME, then retry the same state init")

{- | The next line of a run in a worktree of its own, its @cd@ in the
command: a lead that chains its next calls behind init in the parent's
directory would hit the parent run with a bare @cd@ line.
-}
cdLine :: AbsPath -> Text
cdLine at = "next: " <> nextAt at <> "\n"

-- | @state next@ in the run's worktree, from any directory.
nextAt :: AbsPath -> Text
nextAt at = cdThen (absPathText at) "state next"

-- | A child run's own worktree at its path, detached at HEAD ('worktreeAdded').
ownWorktreeAdded ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> Maybe Sha -> Eff es (Either Failure ())
ownWorktreeAdded at sha =
    Bifunctor.first failed <$> worktreeAdded at sha
  where
    failed = \case
        NoCommit ->
            refused
                "HEAD names no commit to start it at"
                (pure "commit, then retry the same state init")
        GitRefused why -> refused why (pure "retry the same state init")
    refused = Failure Outage ("the child's own worktree " <> pathText at)

-- | Why git added no worktree: no commit to start it at, or git refused, and why.
data NotAdded = NoCommit | GitRefused Text

-- | Why git added no worktree at a commit the ref names.
whyNotAdded :: Branch -> NotAdded -> Text
whyNotAdded (Branch ref) = \case
    NoCommit -> ref <> " names no commit to start it at"
    GitRefused why -> why

{- | A worktree of the repo the directory is in, at its path, detached at
the commit, where git has none: a retry finds the one it added. A worktree
removed by hand, which git still records, is pruned first, as git refuses
its path.
-}
worktreeAdded ::
    (Git :> es, RoFileSystem :> es) =>
    AbsPath -> Maybe Sha -> Eff es (Either NotAdded ())
worktreeAdded at sha =
    isWorktree at >>= \case
        True -> pure (Right ())
        False -> runExceptT $ do
            commit' <- except (maybe (Left NoCommit) Right sha)
            byGit Git.worktreePrune
            byGit (Git.worktreeAdd (absPathText at) commit')
  where
    byGit = ExceptT . fmap (Bifunctor.first GitRefused)

-- | Whether a worktree's top is at this path.
isWorktree :: (Git :> es, RoFileSystem :> es) => AbsPath -> Eff es Bool
isWorktree at = (== Just (absPathText at)) <$> toplevelAt (absPathText at)

{- | The worktree's top as the log keeps it. Git names its top absolute and
normalised, so a refusal is git's fault, told as an outage.
-}
topPath :: FilePath -> Either Failure AbsPath
topPath top =
    maybe
        ( Left
            ( Failure
                Outage
                ("git's worktree top " <> Text.pack top)
                "it is not an absolute, normalised path"
                (pure "run state from a worktree git names by its absolute path")
            )
        )
        Right
        (absPath top)

-- | The top of the worktree a directory is in.
worktreeAt ::
    (Git :> es, RoFileSystem :> es) =>
    FilePath -> Eff es (Either Failure FilePath)
worktreeAt dir =
    maybe (Left noWorktree) Right <$> toplevelAt dir
  where
    noWorktree =
        Failure
            BadInput
            (Text.pack dir <> " is in no git worktree")
            "git finds none there"
            (pure "git worktree add <dir> <branch>, then state move <dir>")

inWorktree ::
    (Git :> es) =>
    (FilePath -> Eff es (Either Failure a)) -> Eff es (Either Failure a)
inWorktree act = worktreeHere >>= either (pure . Left) act

-- | The session @STATE_SESSION@ names, if any.
stateSession :: (Environment :> es) => Eff es (Maybe SessionId)
stateSession = (parseSessionId . Text.pack =<<) <$> lookupEnv "STATE_SESSION"

-- | The id of a session the kernel starts, from its entropy.
newSession :: (Random :> es) => Eff es SessionId
newSession = Event.newSessionId <$> randomBytes 16

-- | Short and random: eight hex digits from the kernel's entropy.
newRunId :: (Random :> es) => Eff es RunId
newRunId = do
    hex <- hexText . BS.unpack <$> randomBytes 4
    maybe (throwIO (userError "a hex run id did not parse")) pure (parseRunId hex)

-- | The top of the worktree the current directory is in, where the store places its run.
worktreeHere :: (Git :> es) => Eff es (Either Failure FilePath)
worktreeHere =
    Bifunctor.first
        ( \why ->
            Failure
                BadInput
                "not inside a git work tree"
                why
                (pure "cd <worktree>; state keeps one run per worktree")
        )
        <$> Git.toplevel
