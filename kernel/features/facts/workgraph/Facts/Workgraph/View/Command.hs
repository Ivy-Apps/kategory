{- | The commands on epics, tasks and slices, and the retry of a stopped
child: their arguments and their help. App runs the edits it reads.
-}
module Facts.Workgraph.View.Command (
    EpicEdit (..),
    epicInfo,
    TaskEdit (..),
    taskInfo,
    SliceEdit (..),
    sliceInfo,
    Retrial (..),
    Retrying (..),
    retryInfo,
    taskNamed,
) where

import Control.Applicative (many, optional, some)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Function (applyWhen)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Facts.Workgraph.Data.Stored.Slice (
    Slice (Slice),
    SliceJob (..),
    SliceMove (..),
 )
import Numeric.Natural (Natural)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.Arguments (
    absoluteWorktree,
    flowNamed,
    freeText,
    fuelOf,
    named,
    oneLine,
    parsedOr,
    repoOf,
    requirementIdOf,
    sentence,
    sliceIdOf,
    sub,
    textArgument,
    textOption,
    titleOf,
    usage,
 )
import Shared.Console (Failure)
import Shared.FixLine (Slot (WhySlot), slotName)
import Shared.Repaired (Repair, Repaired (..), readAs)
import Shared.Show (onOneLine)
import Shared.Stored.FlowName (defaultFlow, flowText)
import Shared.Stored.Fuel (Fuel, choices, fuelName, parseByName)
import Shared.Stored.Id (SliceId, newSliceId)
import Shared.Stored.Problem (Problem)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (
    Base,
    Branch (..),
    EpicName,
    Label (..),
    NonBlank,
    PlanCall (..),
    Sha,
    Shape (..),
    Task (..),
    TaskId (..),
    Url,
    baseTextForms,
    nonBlankText,
    parseBase,
    parseEpicName,
    parseNamesOrNone,
    parseNonBlank,
    parsePrUrl,
    parseSha,
    parseTaskId,
    planName,
    prUrlRule,
    shaRule,
    shellPath,
    shellPathRule,
    topicText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (OneLine)
import Shared.Stored.Words (breaksLine)

-- | An epic of the run opened, made ready for review or merged.
data EpicEdit = EpicEdit EpicName EpicMove

epicInfo :: ParserInfo (Either Failure EpicEdit)
epicInfo =
    Optparse.info
        (Optparse.hsubparser (epicOpen <> epicReady <> epicMerged))
        (Optparse.progDesc "Open an epic, mark it ready for review, or merged")

epicOpen :: Optparse.Mod Optparse.CommandFields (Either Failure EpicEdit)
epicOpen =
    sub "open" "Open an epic: the branch its tasks build on" $
        ( \name repo branch ->
            (\epic r -> EpicEdit epic (Opens r (Branch branch)))
                <$> epicOf name
                <*> repoOf repo
        )
            <$> textArgument "<name>"
            <*> textOption "repo" "<owner/name>" "the GitHub repo of the epic's branch"
            <*> textOption "branch" "<b>" "the epic's branch"

epicReady :: Optparse.Mod Optparse.CommandFields (Either Failure EpicEdit)
epicReady =
    sub "ready" "An epic's final PR is open for review" $
        ( \name pr ->
            (\epic url -> EpicEdit epic (Readies url))
                <$> epicOf name
                <*> epicPr pr
        )
            <$> textArgument "<name>"
            <*> textOption "pr" "<url>" "the epic's final PR"

epicMerged :: Optparse.Mod Optparse.CommandFields (Either Failure EpicEdit)
epicMerged =
    sub "merged" "An epic's final PR merged" $
        fmap (`EpicEdit` Merges) . epicOf <$> textArgument "<name>"

epicOf :: Text -> Either Failure EpicName
epicOf raw =
    parsedOr
        ("epic " <> raw)
        "an epic's name is ASCII letters, digits and ._-"
        (parseEpicName raw)

epicPr :: Text -> Either Failure Url
epicPr raw = parsedOr ("--pr " <> raw) ("the PR is " <> prUrlRule) (parsePrUrl raw)

-- | A task of the breakdown added, changed in the fields given, or dropped.
data TaskEdit
    = AddTask Task
    | ChangeTask TaskId (Task -> Task)
    | DropTask TaskId

taskInfo :: ParserInfo (Either Failure TaskEdit)
taskInfo =
    Optparse.info
        (Optparse.hsubparser (taskAdd <> taskChange <> taskDrop))
        (Optparse.progDesc "Add a task to the breakdown, change one, or drop one")

taskAdd :: Optparse.Mod Optparse.CommandFields (Either Failure TaskEdit)
taskAdd =
    sub
        "add"
        "Add a task: at the breakdown step it drafts the plan, past it the task joins the plan"
        $ ( \raw title base branch fuel edits -> do
                taskId <- first (usage raw) (Artifact.newTaskId raw)
                task <-
                    newTask taskId
                        <$> titleOf title
                        <*> baseOf base
                        <*> pure (Branch branch)
                        <*> fuelOf fuel
                edit <- edits
                Right (AddTask (edit task))
          )
            <$> textArgument "<id>"
            <*> sentence "<title>"
            <*> baseOption
            <*> branchOption
            <*> fuelOption
            <*> taskOptions TakesDefault

taskChange :: Optparse.Mod Optparse.CommandFields (Either Failure TaskEdit)
taskChange =
    sub "change" "Change a task at any step: each option given replaces its field" $
        ( \raw title base branch fuel edits ->
            ChangeTask (TaskId raw) . foldr (.) id
                <$> sequenceA
                    [ setting titleOf (\t task -> task {title = t}) title
                    , setting baseOf (\b task -> task {base = b}) base
                    , setting (Right . Branch) (\b task -> task {branch = b}) branch
                    , setting fuelOf (\f task -> task {Artifact.fuel = f}) fuel
                    , edits
                    ]
        )
            <$> textArgument "<id>"
            <*> optional (textOption "title" "<title>" "the task's title, one line")
            <*> optional baseOption
            <*> optional branchOption
            <*> optional fuelOption
            <*> taskOptions KeepsField

taskDrop :: Optparse.Mod Optparse.CommandFields (Either Failure TaskEdit)
taskDrop =
    sub "drop" "Drop a task no agent works on and no live task builds on" $
        Right . DropTask . TaskId
            <$> textArgument "<id>"

{- | A task @state task add@ adds, its options not given at their defaults:
no dependency, no QA, light, no security work, its own PR, a plan its child
confirms, in the run's repo and a worktree of its child's choosing, an
engineer's flow.
-}
newTask :: TaskId -> NonBlank -> Base -> Branch -> Fuel -> Task
newTask taskId title base branch fuel =
    Task
        { id = taskId
        , title
        , deps = []
        , base
        , branch
        , fuel
        , qa = False
        , heavy = False
        , security = Set.empty
        , shape = OwnPr
        , plan = ChildConfirms
        , repo = Nothing
        , worktree = Nothing
        , flow = defaultFlow
        }

{- | The options @state task add@ and @state task change@ share: each given
sets its field, the rest are left as they are. A repo or worktree once set
is not unset: a task's next breakdown names it afresh.
-}
taskOptions :: Absent -> Optparse.Parser (Either Failure (Task -> Task))
taskOptions absent =
    fmap (foldr (.) id) . sequenceA
        <$> sequenceA
            [ setting afterOf (\deps task -> task {deps})
                <$> optional
                    ( textOption
                        "after"
                        "<id>,...|none"
                        (defaulted "none" "the tasks it waits on to merge")
                    )
            , setting (yesNo "--qa") (\qa task -> task {qa})
                <$> optional (textOption "qa" "yes|no" (defaulted "no" "its child runs QA"))
            , setting (yesNo "--heavy") (\heavy task -> task {heavy})
                <$> optional
                    (textOption "heavy" "yes|no" (defaulted "no" "advisory: the work is heavy"))
            , setting securityOf (\security task -> task {security})
                <$> optional
                    ( textOption
                        "security"
                        ("<" <> choices topicText <> ">,...|none")
                        (defaulted "none" "the security-sensitive work its brief flags")
                    )
            , setting shapeOf (\shape task -> task {shape})
                <$> optional
                    ( textOption
                        "shape"
                        "own_pr|round_on:<url>"
                        (defaulted "own_pr" "its own PR, or a round on an open one")
                    )
            , setting (named "plan" (parseByName planName)) (\plan task -> task {plan})
                <$> optional
                    ( textOption
                        "plan"
                        (choices planName)
                        (defaulted "child_confirms" "who settles its plan: its child, or you already")
                    )
            , setting repoOf (\repo task -> task {repo = Just repo})
                <$> optional (textOption "repo" "<owner/name>" "the GitHub repo its work lands in")
            , setting worktreeOf (\worktree task -> task {Artifact.worktree = Just worktree})
                <$> optional (textOption "worktree" "<path>" "the worktree its child run starts in")
            , setting flowNamed (\flow task -> task {Artifact.flow})
                <$> optional
                    ( textOption
                        "flow"
                        (choices flowText)
                        (defaulted "engineer" "the flow its child run follows")
                    )
            ]
  where
    defaulted value about = case absent of
        TakesDefault -> about <> " (default " <> value <> ")"
        KeepsField -> about
    afterOf raw = first (usage ("--after " <> raw)) (toList <$> depsOf raw)
    yesNo flag = \case
        "yes" -> Right True
        "no" -> Right False
        raw -> Left (usage (flag <> " " <> raw) "it is yes or no")
    securityOf raw =
        parsedOr
            ("--security " <> raw)
            ("the topics are " <> choices topicText <> ", comma-separated, or none")
            ( either
                (const Nothing)
                Just
                (parseNamesOrNone (\t -> maybe (Left t) Right (parseByName topicText t)) raw)
            )
    shapeOf raw = case Text.breakOn ":" raw of
        ("own_pr", "") -> Right OwnPr
        ("round_on", url) | Just pr <- parsePrUrl (Text.drop 1 url) -> Right (RoundOn pr)
        _ ->
            Left
                ( usage
                    ("--shape " <> raw)
                    ("a shape is own_pr or round_on:<" <> prUrlRule <> ">")
                )
    worktreeOf raw =
        parsedOr
            ("--worktree " <> raw)
            ("a worktree is " <> Text.pack shellPathRule)
            (shellPath (Text.unpack raw))

{- | What an option left out does: @add@ gives the field 'newTask''s
default, @change@ keeps the field as it is, so its help names no default.
-}
data Absent = TakesDefault | KeepsField

-- | An option's edit: given, its parse sets the field; absent, the task is as it was.
setting ::
    (Text -> Either Failure a) ->
    (a -> Task -> Task) ->
    Maybe Text ->
    Either Failure (Task -> Task)
setting parse set = maybe (Right id) (fmap set . parse)

baseOption :: Optparse.Parser Text
baseOption =
    textOption
        "base"
        "on_default|on_epic:<name>|on_task:<id>"
        "what the task's branch starts from"

branchOption :: Optparse.Parser Text
branchOption = textOption "branch" "<branch>" "the task's branch"

fuelOption :: Optparse.Parser Text
fuelOption = textOption "fuel" (choices fuelName) "the Fuel its child run takes"

baseOf :: Text -> Either Failure Base
baseOf raw = parsedOr ("--base " <> raw) ("a base is " <> baseTextForms) (parseBase raw)

{- | A slice of the plan added, changed, dropped or moved. The rows and the
unmet requirements a fix slice names come as typed: the run holds the
problems they stand for. A brief typed on more lines than one comes with its
repair.
-}
data SliceEdit
    = AddSlice
        [Label]
        [RequirementId]
        (Maybe Repair)
        (Maybe (NonEmpty Problem) -> Slice)
    | ChangeSlice
        SliceId
        [Label]
        [RequirementId]
        (Maybe Repair)
        (Maybe (NonEmpty Problem) -> Slice -> Slice)
    | DropSlice SliceId
    | -- | The move at the slice's live version.
      MoveSlice SliceId (Natural -> SliceMove)
    | -- | The slice's branch merged at this commit, its size not read yet.
      MergedSlice SliceId Sha

sliceInfo :: ParserInfo (Either Failure SliceEdit)
sliceInfo =
    Optparse.info
        ( Optparse.hsubparser
            ( sliceAdd
                <> sliceChange
                <> sliceDrop
                <> sliceWorktree
                <> sliceMerged
                <> sliceMove
                    "spawned"
                    "A worker was sent to the slice, at its live version: when the spawn hook missed it"
                    WorkerSent
                <> sliceMove
                    "stopped"
                    "The slice's worker was stopped: when the stop hook missed it"
                    (const WorkerStopped)
            )
        )
        ( Optparse.progDesc
            "Add, change or drop a slice; record its worktree, its worker or its merge"
        )

sliceAdd :: Optparse.Mod Optparse.CommandFields (Either Failure SliceEdit)
sliceAdd =
    freeText
        "add"
        "Add a slice at any step: it joins the plan, last. Line breaks in its brief are joined"
        $ ( \raw after (rows, unmet) given ->
                ( \one deps brief rids ->
                    AddSlice
                        rows
                        rids
                        brief.repair
                        (Slice one deps brief.value . maybe Builds Fixes)
                )
                    <$> sliceIdOf raw
                    <*> maybe (Right []) sliceDeps after
                    <*> briefOf given
                    <*> unmet
          )
            <$> textArgument "<id>"
            <*> optional sliceAfter
            <*> fixOptions
            <*> sentence "<brief>"

sliceChange :: Optparse.Mod Optparse.CommandFields (Either Failure SliceEdit)
sliceChange =
    freeText
        "change"
        "Change a slice at any step: once a worker was sent, its brief's next version. Line breaks in the brief are joined"
        $ ( \raw after (rows, unmet) given ->
                ( \slice waits brief rids ->
                    ChangeSlice
                        slice
                        rows
                        rids
                        ((.repair) =<< brief)
                        (rebriefed waits ((.value) <$> brief))
                )
                    <$> sliceIdOf raw
                    <*> traverse sliceDeps after
                    <*> traverse (briefOf . Text.unwords) given
                    <*> unmet
          )
            <$> textArgument "<id>"
            <*> optional sliceAfter
            <*> fixOptions
            <*> optional (some (textArgument "<brief>"))

-- | The slice with each part given in place of its own.
rebriefed ::
    Maybe [SliceId] -> Maybe NonBlank -> Maybe (NonEmpty Problem) -> Slice -> Slice
rebriefed waits brief fixes (Slice one deps old job) =
    Slice one (fromMaybe deps waits) (fromMaybe old brief) (maybe job Fixes fixes)

-- | Either flag makes a fix slice: the review rows and unmet requirements its fixer fixes.
fixOptions :: Optparse.Parser ([Label], Either Failure [RequirementId])
fixOptions =
    (\rows unmet -> (map Label rows, traverse requirementIdOf unmet))
        <$> many (textOption "row" "<label>" "a review row the slice's fixer fixes")
        <*> many
            (textOption "unmet" "R<number>" "an unmet requirement the slice's fixer fixes")

sliceDrop :: Optparse.Mod Optparse.CommandFields (Either Failure SliceEdit)
sliceDrop =
    sub "drop" "Drop a slice no worker runs on and no live slice waits on" $
        fmap DropSlice . sliceIdOf
            <$> textArgument "<id>"

sliceWorktree :: Optparse.Mod Optparse.CommandFields (Either Failure SliceEdit)
sliceWorktree =
    sub
        "worktree"
        "The slice's worktree, cut by git worktree add before its worker is spawned: its workers' commits are read there"
        $ ( \raw path ->
                (\slice worktree -> MoveSlice slice (const (WorktreeCut worktree)))
                    <$> sliceIdOf raw
                    <*> absoluteWorktree "worktree" path
          )
            <$> textArgument "<id>"
            <*> textArgument "<path>"

sliceMerged :: Optparse.Mod Optparse.CommandFields (Either Failure SliceEdit)
sliceMerged =
    sub "merged" "The slice's branch merged into the PR branch, at this commit" $
        ( \raw sha ->
            MergedSlice
                <$> sliceIdOf raw
                <*> parsedOr ("sha " <> sha) shaRule (parseSha sha)
        )
            <$> textArgument "<id>"
            <*> textArgument "<sha>"

sliceMove ::
    String ->
    String ->
    (Natural -> SliceMove) ->
    Optparse.Mod Optparse.CommandFields (Either Failure SliceEdit)
sliceMove name about move =
    sub name about $
        fmap (`MoveSlice` move) . sliceIdOf
            <$> textArgument "<id>"

sliceAfter :: Optparse.Parser Text
sliceAfter = textOption "after" "<id>,...|none" "the slices it waits on to merge"

sliceDeps :: Text -> Either Failure [SliceId]
sliceDeps raw =
    first (usage ("--after " <> raw)) (toList <$> parseNamesOrNone newSliceId raw)

{- | A brief is one line: one typed on more lines has its line breaks joined,
while one already on one line stays as typed.
-}
briefOf :: Text -> Either Failure (Repaired NonBlank)
briefOf raw =
    readAs "<brief>" nonBlankText raw
        <$> parsedOr
            ("brief " <> raw)
            "a brief is not blank"
            (parseNonBlank (applyWhen (Text.any breaksLine raw) onOneLine raw))

-- | A stopped child's task taken again: how, and why another try may succeed.
data Retrial = Retrial TaskId Retrying OneLine

-- | How a retry takes the task again: a new child, or the stopped one reopened under its id.
data Retrying = Afresh | Reopen
    deriving stock (Eq, Show)

retryInfo :: ParserInfo (Either Failure Retrial)
retryInfo =
    Optparse.info
        ( (\task retrying why -> Retrial (TaskId task) retrying <$> oneLine why)
            <$> textArgument "<task>"
            <*> Optparse.flag
                Afresh
                Reopen
                ( Optparse.long "reopen"
                    <> Optparse.help "reopen the stopped child under its id, to go on where it stopped"
                )
            <*> textOption "why" (slotName WhySlot) "why another try may succeed"
        )
        (Optparse.progDesc "Retry a stopped child's task, printing its brief")

-- | @--after@: the tasks a task waits on, or @none@ ('parseNamesOrNone').
depsOf :: Text -> Either Text (Set TaskId)
depsOf =
    parseNamesOrNone
        (taskNamed "a dependency's task id, as --after t1,t2 or --after none")

-- | A task id a flag names, or the given error.
taskNamed :: Text -> Text -> Either Text TaskId
taskNamed missing = maybe (Left missing) Right . parseTaskId
