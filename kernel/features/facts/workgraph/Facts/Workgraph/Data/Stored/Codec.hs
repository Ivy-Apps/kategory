{- | How the log writes the work graph's events and reads them back, how the log
and the CLI spell a task's state, as @state record task@ names it, and how a
slice's worker ended.
-}
module Facts.Workgraph.Data.Stored.Codec (
    workgraphEventData,
    workgraphEventReaders,
    prStates,
    taskStateName,
    taskStateKind,
    taskStateArgs,
    sliceEndingText,
) where

import Data.Aeson (Object, Value, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, list, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Codec (
    goneData,
    goneOf,
    saidData,
    saidOf,
    spawnedData,
    spawnedOf,
 )
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Event (WorkgraphEvent (..))
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceEnding (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit (..), TaskState (..))
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.Codec (
    bothOrNeither,
    breakdownSeqOf,
    childOf,
    childTaskRefOf,
    headShaAt,
    ijsonNatural,
    linesData,
    linesOf,
    named,
    nonBlankAt,
    pathOf,
    tag,
    tagged,
    taskEncoding,
    taskRefData,
    taskRefOf,
    unknownCase,
    urlData,
    urlOf,
 )
import Shared.Stored.Codec qualified as Artifact
import Shared.Stored.Field qualified as Field
import Shared.Stored.Fuel (Area, parseByName)
import Shared.Stored.Id (SliceId, parseSliceId, runIdText, sliceIdText)
import Shared.Stored.LineCounts (LineCounts (..))
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    Check (..),
    EpicName,
    Label (..),
    TaskId (..),
    Url (..),
    areaName,
    parseRepo,
    repoText,
    taskIdText,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact

workgraphEventData :: WorkgraphEvent -> Series
workgraphEventData = \case
    Spawned child -> spawnedData child
    Spawning ref -> taskRefData ref
    Resumed child ref -> "child" .= runIdText child <> foldMap taskRefData ref
    Gone child cause -> "child" .= runIdText child <> goneData cause
    HandedBack child ref said -> "child" .= runIdText child <> foldMap taskRefData ref <> saidData said
    TaskMoved ref moved -> taskRefData ref <> pair "state" (taskStateEncoding moved)
    Held ref url -> taskRefData ref <> urlData url
    ActedOn ref url -> taskRefData ref <> urlData url
    TaskAdded n task -> "breakdown" .= n <> pair "task" (taskEncoding task)
    TaskChanged n task -> "breakdown" .= n <> pair "task" (taskEncoding task)
    TaskDropped ref -> taskRefData ref
    EpicMoved epic move ->
        "epic" .= Artifact.epicNameText epic <> case move of
            Opens repo branch -> "repo" .= repoText repo <> "branch" .= Artifact.branchText branch
            Readies pr -> "pr_url" .= urlText pr
            Merges -> mempty
    TaskHead ref sha -> taskRefData ref <> "head_sha" .= Field.encode Field.sha sha
    TaskBaseChanged ref base reason deps ->
        taskRefData ref
            <> Artifact.baseData base
            <> "reason" .= Artifact.nonBlankText reason
            <> depsData deps
    SliceAdded slice -> sliceData slice
    SliceChanged slice -> sliceData slice
    SliceDropped slice -> "slice" .= sliceIdText slice
    SliceMoved slice move ->
        "slice" .= sliceIdText slice <> case move of
            WorkerSent version -> "version" .= version
            WorkerStopped -> mempty
            WorkerEnded version ending touches ->
                "version" .= version
                    <> "ending" .= sliceEndingText ending
                    <> touchedData touches
            SliceMerged sha counted ->
                "head_sha" .= Field.encode Field.sha sha <> foldMap lineCountsData counted
            WorktreeCut worktree -> "worktree" .= absPathText worktree

workgraphEventReaders :: [(Text, Object -> Parser WorkgraphEvent)]
workgraphEventReaders =
    [ {- The required @breakdown@ beside a task, through @task_added@, changes v1
      in place, as @refused@'s @code@ does: no store with the older shape shipped.
      -}
      ("spawned", fmap Spawned . spawnedOf)
    , ("spawning", fmap Spawning . taskRefOf)
    ,
        ( "resumed"
        , \obj -> Resumed <$> childOf obj <*> childTaskRefOf obj
        )
    ,
        ( "gone"
        , \obj -> Gone <$> childOf obj <*> goneOf obj
        )
    ,
        ( "handed_back"
        , \obj ->
            HandedBack
                <$> childOf obj
                <*> childTaskRefOf obj
                <*> saidOf obj
        )
    ,
        ( "task"
        , \obj ->
            TaskMoved
                <$> taskRefOf obj
                <*> (obj .: "state" >>= taskStateOf)
        )
    ,
        ( "held"
        , \obj -> Held <$> taskRefOf obj <*> urlOf obj
        )
    ,
        ( "acted"
        , \obj -> ActedOn <$> taskRefOf obj <*> urlOf obj
        )
    ,
        ( "task_added"
        , \obj ->
            TaskAdded
                <$> breakdownSeqOf obj
                <*> (obj .: "task" >>= Artifact.taskOf)
        )
    ,
        ( "task_changed"
        , \obj ->
            TaskChanged
                <$> breakdownSeqOf obj
                <*> (obj .: "task" >>= Artifact.taskOf)
        )
    , ("task_dropped", fmap TaskDropped . taskRefOf)
    ,
        ( "epic_opened"
        , \obj ->
            EpicMoved
                <$> epicOf obj
                <*> ( Opens
                        <$> (obj .: "repo" >>= named "repo" parseRepo)
                        <*> (Branch <$> obj .: "branch")
                    )
        )
    ,
        ( "epic_ready"
        , \obj ->
            EpicMoved
                <$> epicOf obj
                <*> (Readies . Url <$> obj .: "pr_url")
        )
    ,
        ( "epic_merged"
        , \obj -> EpicMoved <$> epicOf obj <*> pure Merges
        )
    ,
        ( "task_head"
        , \obj ->
            TaskHead
                <$> taskRefOf obj
                <*> headShaAt obj
        )
    ,
        ( "task_base_changed"
        , \obj ->
            TaskBaseChanged
                <$> taskRefOf obj
                <*> (obj .: "base" >>= Artifact.baseOf)
                <*> (obj .: "reason" >>= named "reason" Artifact.parseNonBlank)
                <*> (maybe DepsKept (DepsSet . Set.fromList . map TaskId) <$> obj .:? "deps")
        )
    , ("slice_added", fmap SliceAdded . sliceOf)
    , ("slice_changed", fmap SliceChanged . sliceOf)
    , ("slice_dropped", fmap SliceDropped . sliceIdAt)
    ,
        ( "slice_spawned"
        , \obj ->
            SliceMoved
                <$> sliceIdAt obj
                <*> (WorkerSent <$> (obj .: "version" >>= ijsonNatural))
        )
    ,
        ( "slice_stopped"
        , \obj ->
            SliceMoved <$> sliceIdAt obj <*> pure WorkerStopped
        )
    ,
        ( "slice_handed_back"
        , \obj ->
            SliceMoved
                <$> sliceIdAt obj
                <*> ( WorkerEnded
                        <$> (obj .: "version" >>= ijsonNatural)
                        <*> (obj .: "ending" >>= named "slice ending" (parseByName sliceEndingText))
                        <*> touchedOf obj
                    )
        )
    ,
        ( "slice_merged"
        , \obj ->
            SliceMoved
                <$> sliceIdAt obj
                <*> ( SliceMerged
                        <$> headShaAt obj
                        <*> lineCountsIn obj
                    )
        )
    ,
        ( "slice_worktree"
        , \obj ->
            SliceMoved
                <$> sliceIdAt obj
                <*> (WorktreeCut <$> (obj .: "worktree" >>= pathOf))
        )
    ]

epicOf :: Object -> Parser EpicName
epicOf obj = obj .: "epic" >>= named "epic name" Artifact.parseEpicName

{- | Kept dependencies write no key, so a row from before the key reads as
kept; set ones write the list, @[]@ for none, never null (decision 2).
-}
depsData :: DepsEdit -> Series
depsData = \case
    DepsKept -> mempty
    DepsSet deps -> "deps" .= map taskIdText (Set.toList deps)

{- | The areas a slice's worker touched: none writes no @touches@ key, so a
row from before the key reads as none.
-}
touchedData :: Set Area -> Series
touchedData touches
    | Set.null touches = mempty
    | otherwise = "touches" .= map areaName (Set.toList touches)

touchedOf :: Object -> Parser (Set Area)
touchedOf obj =
    maybe Set.empty Set.fromList
        <$> (obj .:? "touches" >>= traverse (traverse (named "area" (parseByName areaName))))

{- | A slice, flat: its id under @slice@, as every slice event names it. A
build slice writes no @rows@ key, so a row from before the key reads as one.
-}
sliceData :: Slice -> Series
sliceData slice =
    "slice" .= sliceIdText slice.id
        <> "deps" .= map sliceIdText slice.deps
        <> "brief" .= Artifact.nonBlankText slice.brief
        <> case slice.job of
            Builds -> mempty
            Fixes problems -> pair "rows" (list problemEncoding (toList problems))

sliceOf :: Object -> Parser Slice
sliceOf obj =
    Slice
        <$> sliceIdAt obj
        <*> (obj .: "deps" >>= traverse sliceIdNamed)
        <*> nonBlankAt "brief" obj
        <*> (obj .:? "rows" >>= maybe (pure Builds) sliceJobOf)

sliceJobOf :: [Value] -> Parser SliceJob
sliceJobOf raw =
    traverse problemOf raw
        >>= maybe (fail "a fix slice fixes one problem at least") (pure . Fixes)
            . NonEmpty.nonEmpty

{- | A problem is the union by @kind@: a review row by its label, or a
requirement unmet, its verdict key under @key@. A failing check is written as
@failing@ but never read: a fix slice fixes what a review pick names.
-}
problemEncoding :: Problem -> Encoding
problemEncoding =
    pairs . \case
        Row (Label label) -> tag "row" <> "label" .= label
        Unmet key -> tag "unmet" <> pair "key" (pairs (Artifact.verdictKeyData key))
        Failing (Check check) -> tag "failing" <> "check" .= check

problemOf :: Value -> Parser Problem
problemOf = tagged "problem" $ \obj -> \case
    "row" -> Row . Label <$> obj .: "label"
    "unmet" -> Unmet <$> (obj .: "key" >>= withObject "verdict key" Artifact.verdictKeyOf)
    "failing" ->
        fail
            "a fix slice fixes review rows and unmet requirements, never a failing check"
    other -> unknownCase "problem" other

sliceIdAt :: Object -> Parser SliceId
sliceIdAt obj = obj .: "slice" >>= sliceIdNamed

sliceIdNamed :: Text -> Parser SliceId
sliceIdNamed = either (fail . Text.unpack) pure . parseSliceId

-- | A diff's @files@ and its lines ('linesData').
lineCountsData :: LineCounts -> Series
lineCountsData counted = "files" .= counted.files <> linesData counted.lines

-- | @files@ and both line counts, or none of them where no count is known.
lineCountsIn :: Object -> Parser (Maybe LineCounts)
lineCountsIn obj =
    (,) <$> obj .:? "files" <*> linesOf obj
        >>= bothOrNeither "files" "lines added and removed"
        >>= traverse (\(files, counted) -> (`LineCounts` counted) <$> ijsonNatural files)

taskStateEncoding :: TaskState -> Encoding
taskStateEncoding moved =
    pairs . (tag (taskStateKind moved) <>) $ case moved of
        InCi url -> prUrl url
        InReview url -> prUrl url
        Merged url -> prUrl url
        Kept url -> prUrl url
        Round url -> prUrl url
        Parked why pr -> "reason" .= why <> foldMap prUrl pr
        Delivered url -> prUrl url
  where
    prUrl url = "pr_url" .= urlText url

taskStateOf :: Value -> Parser TaskState
taskStateOf = tagged "task state" $ \obj -> \case
    "in_ci" -> InCi <$> prUrlOf obj
    "in_review" -> InReview <$> prUrlOf obj
    "merged" -> Merged <$> prUrlOf obj
    "kept" -> Kept <$> prUrlOf obj
    "round" -> Round <$> prUrlOf obj
    "parked" -> Parked <$> obj .: "reason" <*> (fmap Url <$> obj .:? "pr_url")
    "delivered" -> Delivered <$> prUrlOf obj
    other -> unknownCase "task state" other
  where
    prUrlOf obj = Url <$> obj .: "pr_url"

-- | The states that name their PR, by the name 'taskStateName' gives each: @state record task@'s.
prStates :: [(Text, Url -> TaskState)]
prStates =
    [ ("ci", InCi)
    , ("review", InReview)
    , ("merged", Merged)
    , ("kept", Kept)
    , ("round", Round)
    , ("delivered", Delivered)
    ]

-- | As @state record task@ names it.
taskStateName :: TaskState -> Text
taskStateName = \case
    InCi _ -> "ci"
    InReview _ -> "review"
    Merged _ -> "merged"
    Kept _ -> "kept"
    Round _ -> "round"
    Parked _ _ -> "parked"
    Delivered _ -> "delivered"

{- | A task state as its status (#552's Appendix B section F) and the log's
@kind@ spell it; @state record task@'s name is 'taskStateName'.
-}
taskStateKind :: TaskState -> Text
taskStateKind = \case
    InCi _ -> "in_ci"
    InReview _ -> "in_review"
    Merged _ -> "merged"
    Kept _ -> "kept"
    Round _ -> "round"
    Parked _ _ -> "parked"
    Delivered _ -> "delivered"

-- | The arguments @state record task@ takes after the task's id for this state.
taskStateArgs :: TaskState -> Text
taskStateArgs moved =
    Text.unwords $
        taskStateName moved : case moved of
            InCi pr -> [urlText pr]
            InReview pr -> [urlText pr]
            Merged pr -> [urlText pr]
            Kept pr -> [urlText pr]
            Round pr -> [urlText pr]
            Parked why pr -> why : maybe [] (\url -> ["--pr", urlText url]) pr
            Delivered pr -> [urlText pr]

-- | How a slice's worker handed back, as the log spells it.
sliceEndingText :: SliceEnding -> Text
sliceEndingText = \case
    BriefDone -> "done"
    BriefFailed -> "failed"
    BriefHandedOver -> "handed_over"
