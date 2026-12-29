-- | The file artifacts a run registers: their bytes read, stored beside the log, and kept in step with the files.
module App.Shell.Artifacts (
    readAt,
    registerArtifact,
    artifactLine,
    artifactsWritten,
    Reread (..),
    rereadable,
    keptFiles,
    readBytes,
    ending,
    recordedWithBlobs,
    resnapshotted,
) where

import App.Command (CommandRefusal (..))
import App.Shell.Commit (
    Loaded (..),
    Output (..),
    Plan (..),
    Stamp,
    Unplanned (..),
    Written (..),
    commit,
    printed,
    record,
    unlogged,
 )
import App.Shell.OnRun (Ran (..), appendingOn, onRun, orNoRun)
import App.Shell.Program (Shell)
import App.Store.Log (Appending (..))
import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import Data.Foldable (for_, toList)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Effectful (Eff, (:>))
import Engine.Run.Stored.Event (EngineEvent (..), Session (..))
import Facts.Notes.Api (Location (..), NoteEvent (..))
import Numeric.Natural (Natural)
import Processes.Hooks.Api (spanEndedSource)
import Run.Event (Envelope (..), Event (..), Source (..), artifactsOf, spansOf)
import Run.Event qualified as Event
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (..),
    Contents (..),
    FileArtifact (..),
    FileKind (Transcript),
    FileRef (..),
    Size (..),
    Snapshot (..),
    blobsOf,
    digestText,
    fileKindText,
    keepsContent,
    newest,
    pathText,
    register,
    resnapshot,
    snapshotted,
    uriText,
    urlKindText,
 )
import Shared.Stored.Id (RunId, SpanId (..), numberedText, runIdText)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.Tier (Tier (..), tierChoice)
import Shared.Stored.Words (tshow)

readAt :: (RoFileSystem :> es) => FilePath -> Eff es (AbsPath, Contents)
readAt raw = FileSystem.absolute raw >>= \path -> (path,) <$> FileSystem.readContents path

-- | A file read before the lock, or the refusal logged for one that may not be read.
readable :: (AbsPath, Contents) -> Either Unplanned (AbsPath, ByteString)
readable (path, contents) = case contents of
    Readable bytes -> Right (path, bytes)
    Unreadable -> Left (Refusing (FileUnreadable path))

{- | @state artifact <path|url> --kind <k> [--from <seq>] [--span <seq>]
[--label <l>]... --tier <tier>@: the worktree's run registers a file or a URL. A file is read once, before
the lock, and its digest and blob come from those bytes, in the append that
logs it; a file that may not be read logs a refusal.
-}
registerArtifact ::
    (Shell es) =>
    Location FilePath ->
    Maybe Natural ->
    Maybe SpanId ->
    Set RunLabel ->
    Tier ->
    Eff es (Either Failure Text)
registerArtifact location from by labels tier = do
    named <- traverse readAt location
    fmap (.text) . orNoRun <$> appendingOn (registering named)
  where
    registering named stamp run =
        withBlobs (readBytes (toList named)) . record stamp run (repeat Cli) $ do
            found <- traverse readable named
            unlogged (registerPlan run found from by labels tier)

{- | The artifact a location read gives, derived from the run's artifact of
this seq and made by the agent of this span, if any, under these labels, at this tier. A span is any the run
started, open or ended: a lead often registers a report after its hand-back.
-}
registerPlan ::
    Loaded ->
    Location (AbsPath, ByteString) ->
    Maybe Natural ->
    Maybe SpanId ->
    Set RunLabel ->
    Tier ->
    Either Failure Plan
registerPlan run found from by labels tier = do
    for_ from derivable
    for_ by spanned
    pure $
        Plan
            [OfNote (ArtifactLogged (artifactAt found) from by labels tier)]
            (\_ -> printed . foldMap (uncurry registeredLines) . artifactsWritten)
  where
    registeredLines n logged =
        artifactLine run.state.run n logged
            <> "show: state artifact show "
            <> numberedText run.state.run n
            <> "\n"
    derivable n
        | n `elem` map fst (artifactsOf run.logged) = Right ()
        | otherwise =
            notThere "--from" n "is no artifact" "<the seq state artifact printed>"
    spanned span'
        | span' `elem` map fst (spansOf run.logged) = Right ()
        | otherwise =
            notThere
                "--span"
                span'.spanSeq
                "starts no span"
                "<the seq of the agent's span_started>"
    notThere option n why value =
        Left
            ( Failure
                BadInput
                (option <> " " <> tshow n)
                ("line " <> tshow n <> " of run " <> runIdText run.state.run <> " " <> why)
                ( pure $
                    "state artifact <path|url> --kind <k> "
                        <> tierChoice
                        <> " "
                        <> option
                        <> " "
                        <> value
                )
            )

-- | The artifact at a location, a file's named by the bytes read.
artifactAt :: Location (AbsPath, ByteString) -> Artifact
artifactAt = \case
    AtUrl kind uri -> Url kind uri
    AtPath kind (path, bytes) -> File (register kind path bytes).file

{- | @artifact 7f3a:14 plan sha256:3b9c... 14212 bytes, content stored@, or
@path only@ when its bytes are not kept; a URL's names the URL instead.
-}
artifactLine :: RunId -> Natural -> Artifact -> Text
artifactLine run n artifact =
    "artifact " <> numberedText run n <> " " <> case artifact of
        File file ->
            fileKindText file.kind
                <> " "
                <> digestText file.ref.sha256
                <> " "
                <> tshow file.ref.size.bytes
                <> " bytes, "
                <> (if snapshotted file.kind file.ref.size then "content stored" else "path only")
                <> "\n"
        Url kind uri -> urlKindText kind <> " " <> uriText uri <> "\n"

-- | The artifacts these lines log, each with its seq.
artifactsWritten :: [Written] -> [(Natural, Artifact)]
artifactsWritten written = artifactsOf [w.envelope | w <- written]

{- | The append of these lines and the blobs of the files they register,
from the bytes read before the lock: a refusal registers none.
-}
withBlobs :: [ByteString] -> ([Envelope], a) -> (Appending, a)
withBlobs bytesRead (new, result) =
    (Appending new (blobsOf bytesRead (map snd (artifactsOf new))), result)

{- | What the one re-snapshot step reads before the lock: the files the run
registered, to register again, and the session transcripts it has yet to
register once.
-}
data Reread = Reread
    { files :: [(FileArtifact, Contents)]
    , transcripts :: [(AbsPath, Contents)]
    }

{- | The newest file of each path the worktree's run registered, of a kind
that keeps its bytes, and each 'unregistered' transcript, each read now:
before the lock, as GitHub is. A run that does not load reads none: the
command's own load tells why.
-}
rereadable :: (Shell es) => Eff es Reread
rereadable =
    onRun (\_ run -> ([], Right (keptFiles run.logged, unregistered run))) >>= \case
        Ran (Right (files, transcripts)) ->
            Reread
                <$> traverse (\file -> (file,) <$> FileSystem.readContents file.ref.path) files
                <*> traverse (\path -> (path,) <$> FileSystem.readContents path) transcripts
        Ran (Left _) -> pure (Reread [] [])
        NoRun -> pure (Reread [] [])

-- | The newest file of each path these lines registered, of a kind that keeps its bytes.
keptFiles :: (Foldable t) => t Envelope -> [FileArtifact]
keptFiles logged =
    [ file
    | (_, file) <- Map.elems (newest (artifactsOf logged))
    , keepsContent file.kind
    ]

{- | The transcripts the run's sessions name that no artifact of the run
names yet: each is registered once, the first time it is read (S9).
-}
unregistered :: Loaded -> [AbsPath]
unregistered run =
    -- A set: each path once, in path order.
    Set.toList . Set.fromList $
        [ path
        | line <- toList run.logged
        , OfEngine (SessionStarted session) <- [line.event]
        , Just path <- [session.transcript]
        , Map.notMember path (newest (artifactsOf run.logged))
        ]

{- | The files to register again, from those read before the lock: each whose
bytes changed, derived from the newest artifact of its path, and the paths
that could not be read, skipped; and each transcript read that is still
'unregistered', by path and digest alone. A file registered again since it
was read waits for the next handover or end (#552 ruling 5). A transcript
not yet readable is no skip: it waits for the next one.
-}
resnapshotOf :: Loaded -> Reread -> ([Event], [AbsPath])
resnapshotOf run again =
    (rewritten <> firstRead, skipped)
  where
    rewritten =
        [ OfNote
            ( ArtifactLogged
                (File fresh.file)
                (Just from)
                Nothing
                (labelsAt from)
                (tierAt from)
            )
        | fresh <- snapshots
        , Just (from, _) <- [Map.lookup fresh.file.ref.path latest]
        ]
    firstRead =
        [ OfNote
            ( ArtifactLogged
                (File (register Transcript path bytes).file)
                Nothing
                Nothing
                mempty
                Archive
            )
        | (path, Readable bytes) <- again.transcripts
        , path `elem` unregistered run
        ]
    latest = newest (artifactsOf run.logged)
    source n = filter ((== n) . (.seq)) (toList run.logged)
    -- A snapshot keeps the labels of the one it derives from.
    labelsAt n = foldMap (Event.labelsOf . (.event)) (source n)
    {- And its tier: the latest the run gave it, else, as a voided source
    has none in the run's state, the one it was logged at. -}
    tierAt n =
        fromMaybe
            Useful
            ( Map.lookup n run.state.tiers
                <|> listToMaybe
                    [tier | line <- source n, OfNote (ArtifactLogged _ _ _ _ tier) <- [line.event]]
            )
    (snapshots, skipped) =
        resnapshot
            [ (file, contents)
            | (file, contents) <- again.files
            , (snd <$> Map.lookup file.ref.path latest) == Just file
            ]

-- | The bytes of the files read that could be read.
readBytes :: [(a, Contents)] -> [ByteString]
readBytes files = [bytes | (_, Readable bytes) <- files]

{- | 'record' with the blobs of the files it registers, its plan
'resnapshotting' first, from the files read before the lock.
-}
ending ::
    Reread ->
    [ByteString] ->
    Stamp ->
    Loaded ->
    Either Unplanned Plan ->
    (Appending, Either Failure Output)
ending again bytesRead stamp run plan =
    recordedWithBlobs
        again
        bytesRead
        stamp
        run
        (resnapshotted stamp again run <$> plan)

-- | 'record' with the blobs of the files it registers, from the files read before the lock.
recordedWithBlobs ::
    Reread ->
    [ByteString] ->
    Stamp ->
    Loaded ->
    Either Unplanned Plan ->
    (Appending, Either Failure Output)
recordedWithBlobs again bytesRead stamp run plan =
    withBlobs
        (bytesRead <> readBytes again.files)
        ( record
            stamp
            run
            (foldMap (map (plannedSource run.state.run) . (.events)) plan)
            plan
        )

{- | Who writes an event a command planned: the CLI, but a span's end is
keyed on its span as the hook keys it ('spanEndedSource'), so the store
logs it once, whoever ends the span first. A command ends only an open span
('Fold.returnOf'), never one a hand-back replaces.
-}
plannedSource :: RunId -> Event -> Source
plannedSource run event =
    maybe
        Cli
        (spanEndedSource run)
        (listToMaybe [ended | OfEngine (SpanEnded ended _ _ _) <- [event]])

-- | The plan, its events 'resnapshotting' first, saying the files skipped first.
resnapshotted :: Stamp -> Reread -> Loaded -> Plan -> Plan
resnapshotted stamp again run planned =
    let (events, skipped) = resnapshotting stamp again run planned.events
     in Plan events (\after written -> printed skipped <> planned.say after written)

{- | The events a command writes, the run's changed files registered again,
and its sessions' new transcripts registered, ahead of them when they hand the run over or end it, as it leaves its flow
or stops (R8); and the lines naming the files skipped. 'ArtifactLogged'
moves no run, so whether the events end it does not depend on them. Only
the writes an agent asks for run it: @state next@, a hook and 'handedUp'
read no file, so a flow they end re-snapshots none (a known gap).
-}
resnapshotting ::
    Stamp -> Reread -> Loaded -> [Event] -> ([Event], Text)
resnapshotting stamp again run events
    | handsOver || ends =
        let (snapshots, skipped) = resnapshotOf run again
         in (snapshots <> events, foldMap skippedLine skipped)
    | otherwise = (events, "")
  where
    handsOver = not (null [() | HandedOver _ <- events])
    ends = case commit stamp run (map (Cli,) events) of
        Right (_, after) -> not (State.over run.state) && State.over after.state
        Left _ -> False
    skippedLine path =
        "skipped " <> pathText path <> ": gone or unreadable, its last snapshot kept\n"
