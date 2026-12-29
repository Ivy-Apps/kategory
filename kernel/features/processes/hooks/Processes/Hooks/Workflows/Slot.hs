-- | The slots of a session's bindings, read and written.
module Processes.Hooks.Workflows.Slot (
    callerBinding,
    callerSpan,
    slotFor,
    slotBinding,
    slotSpan,
    skillBegun,
    ledRun,
    slotRead,
    sessionRuns,
    sessionAgents,
    bindSelf,
    readBinding,
    writeBinding,
    writeLink,
    writeWhole,
) where

import Control.Monad qualified as Monad
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Processes.Hooks.Data.Derived.Call (Call (..))
import Processes.Hooks.Data.Derived.Job (LeadSkill (..))
import Processes.Hooks.Logic.Binding (
    Slot,
    SpanLink (..),
    bindingFile,
    bindingIn,
    keyOf,
    leadFile,
    ledFile,
    renderSpanLink,
    sessionDir,
    slotOf,
    slottedAgents,
    spanFile,
    spanLinkIn,
    storeRoot,
 )
import Processes.Hooks.Logic.LeadSkill (leadSkill)
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem, WrFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Stored.Id (
    AgentId (..),
    Key (..),
    RunId,
    SessionId (..),
    parseRunId,
    renderBinding,
    runIdText,
 )
import System.FilePath (takeDirectory)

-- | The lead skill the slot's agent began, if any ('App.Shell.HookAnswer.markLead').
skillBegun :: (RoFileSystem :> es) => Maybe Slot -> Eff es (Maybe LeadSkill)
skillBegun = slotRead leadFile (leadSkill . Text.strip)

-- | The caller's slot in the session's bindings, and the binding it holds.
callerBinding ::
    (Environment :> es, RoFileSystem :> es) =>
    Call -> Eff es (Maybe Slot, Maybe RunId)
callerBinding call = do
    slot <- slotFor call.session (keyOf call.agent)
    (slot,) <$> slotBinding slot

-- | The binding a slot holds, if any.
slotBinding :: (RoFileSystem :> es) => Maybe Slot -> Eff es (Maybe RunId)
slotBinding = maybe (pure Nothing) (readBinding . bindingFile)

-- | The span a slot's agent is linked to, if any.
slotSpan :: (RoFileSystem :> es) => Maybe Slot -> Eff es (Maybe SpanLink)
slotSpan = slotRead spanFile spanLinkIn

-- | What a file of the slot holds: none without a slot or the file, or when it does not parse.
slotRead ::
    (RoFileSystem :> es) =>
    (Slot -> FilePath) -> (Text -> Maybe a) -> Maybe Slot -> Eff es (Maybe a)
slotRead file parse =
    maybe (pure Nothing) (fmap (>>= parse) . FileSystem.readText . file)

-- | The span of the caller, if it is a subagent linked to one.
callerSpan ::
    (Environment :> es, RoFileSystem :> es) => Call -> Eff es (Maybe SpanLink)
callerSpan call = slotSpan =<< slotFor call.session (keyOf call.agent)

-- | The agent bound to the run its own init printed, and marked its lead ('ledFile').
bindSelf :: (WrFileSystem :> es) => RunId -> Slot -> Eff es ()
bindSelf run slot = do
    writeBinding (bindingFile slot) run
    writeWhole (ledFile slot) (runIdText run <> "\n")

-- | The runs the session's bindings name, each once: its lead's and its agents'.
sessionRuns ::
    (Environment :> es, RoFileSystem :> es) => Maybe SessionId -> Eff es [RunId]
sessionRuns session = do
    agents <- sessionAgents session
    slots <- catMaybes <$> traverse (slotFor session) (Main : map AgentKey agents)
    Set.toList . Set.fromList . catMaybes
        <$> traverse (readBinding . bindingFile) slots

-- | The subagents with a slot in the session's bindings.
sessionAgents ::
    (Environment :> es, RoFileSystem :> es) => Maybe SessionId -> Eff es [AgentId]
sessionAgents session =
    maybe (pure []) (fmap slottedAgents . FileSystem.listDirectory . sessionDir)
        =<< slotFor session Main

{- | The run the slot's agent leads: the one it is bound to, when its own init
bound it there. A worker bound to its spawner's run, or a session from before
the marker, leads none.
-}
ledRun :: (RoFileSystem :> es) => Slot -> Eff es (Maybe RunId)
ledRun slot = do
    bound <- readBinding (bindingFile slot)
    led <- (>>= parseRunId . Text.strip) <$> FileSystem.readText (ledFile slot)
    pure (Monad.mfilter (`elem` led) bound)

-- | A key's slot in the session's bindings; none without a session or a store root.
slotFor :: (Environment :> es) => Maybe SessionId -> Key -> Eff es (Maybe Slot)
slotFor session key =
    (\root -> do at <- root; named <- session; slotOf at named key) <$> bindingsRoot

bindingsRoot :: (Environment :> es) => Eff es (Maybe FilePath)
bindingsRoot = storeRoot <$> lookupEnv "XDG_STATE_HOME" <*> lookupEnv "HOME"

-- | A binding file's binding; a file that holds none is no binding.
readBinding :: (RoFileSystem :> es) => FilePath -> Eff es (Maybe RunId)
readBinding path = (>>= bindingIn) <$> FileSystem.readText path

writeBinding :: (WrFileSystem :> es) => FilePath -> RunId -> Eff es ()
writeBinding path run = writeWhole path (renderBinding run <> "\n")

{- | A file of the bindings' store, whole, as hooks of one session may run at
once. Its directory is in the run store's, which this may be the first to
create: for the user only, as "Engine.Store.Effects.Impl.Connection" does.
-}
writeWhole :: (WrFileSystem :> es) => FilePath -> Text -> Eff es ()
writeWhole path text = do
    FileSystem.createPrivateDirectory (takeDirectory path)
    FileSystem.writeTextAtomic path text

-- | The only writer of a link file: each caller logs its 'SpanBound' line first.
writeLink :: (WrFileSystem :> es) => SpanLink -> Slot -> Eff es ()
writeLink link at = writeWhole (spanFile at) (renderSpanLink link <> "\n")
