{- | The JSON of the shared words and of what the steps report, and I-JSON
(RFC 7493): the JSON every reader reads alike. A stopgap's value is one,
parsed here before any write; the log's integers keep to its bound.
-}
module Shared.Stored.Codec (
    ijsonNatural,
    nonBlankAt,
    headShaAt,
    headShaIn,
    sessionAt,
    spanIdOf,
    planFileAt,
    childOf,
    taskIdOf,
    taskRefData,
    taskRefOf,
    requirementIdData,
    requirementIdAt,
    lineKeyAt,
    pathNamed,
    breakdownSeqOf,
    linesData,
    linesOf,
    bothOrNeither,
    childTaskRefOf,
    reviewsData,
    runFlowOf,
    pathOf,
    repoData,
    repoOf,
    labelsData,
    labelsOf,
    tierData,
    tierOf,
    tierNamed,
    qidData,
    qidOf,
    itemIdNamed,
    verbatimAt,
    replyData,
    replyOf,
    oneLineAt,
    runIdOf,
    headData,
    urlData,
    draftData,
    commitData,
    picksData,
    verdictsData,
    verdictKeyData,
    requirementGroupData,
    tasksData,
    breakdownTasksData,
    taskEncoding,
    baseData,
    shapeData,
    planData,
    headOf,
    urlOf,
    draftOf,
    commitOf,
    picksOf,
    verdictsOf,
    verdictKeyOf,
    requirementGroupOf,
    breakdownOf,
    breakdownTasksOf,
    taskOf,
    baseOf,
    shapeOf,
    planOf,
    distinct,
    keyed,
    named,
    unknownCase,
    tag,
    tagged,
    closed,
    baseForms,
    IJson,
    ijsonValue,
    IJsonRefusal (..),
    parseIJson,
    ijsonOf,
    ijsonCap,
    maxIJsonInteger,
    repeatedKeys,
) where

import Data.Aeson (
    KeyValue,
    Object,
    Value (..),
    eitherDecodeStrictText,
    encode,
    parseJSON,
    withObject,
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Decoding.Text (textToTokens)
import Data.Aeson.Decoding.Tokens (TkArray (..), TkRecord (..), Tokens (..))
import Data.Aeson.Encoding (
    Encoding,
    encodingToLazyByteString,
    list,
    pair,
    pairs,
 )
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, Series)
import Data.Bifunctor (first)
import Data.Bits ((.&.))
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (ord)
import Data.Foldable (toList, traverse_)
import Data.Int (Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Scientific (
    Scientific,
    isInteger,
    toBoundedInteger,
    toBoundedRealFloat,
 )
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Lazy qualified as LazyText
import Data.Text.Lazy.Encoding qualified as LazyText
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath, absPath, parseSha256)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath (Line, Path, lineFrom, parsePath)
import Shared.Stored.FlowName (
    FlowName,
    defaultFlow,
    flowKind,
    flowText,
    namedFlowText,
 )
import Shared.Stored.Fuel (fuelName, parseByName, parseFuel)
import Shared.Stored.Id (
    RunId,
    SessionId,
    SpanId (..),
    TaskRef (..),
    parseRunId,
 )
import Shared.Stored.ItemId (ItemId, parseItemId)
import Shared.Stored.LineCounts (Lines (..))
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId, parseQId, qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RequirementId (
    RequirementId,
    Version (..),
    parseRequirementId,
    requirementIdText,
 )
import Shared.Stored.RunLabel (RunLabel, parseRunLabel, runLabelText)
import Shared.Stored.StepArtifact (
    Base (..),
    Branch (..),
    BreakdownError (..),
    BreakdownTasks (..),
    Commit (..),
    DraftPr (..),
    Judgement,
    Label (..),
    NonBlank,
    Picks (..),
    PlanCall,
    Repo,
    ReviewTarget (..),
    RunFlow (..),
    Sha (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Tasks,
    Url (..),
    VerdictKey (..),
    areaName,
    baseFormsBy,
    branchText,
    breakdown,
    epicNameText,
    judgementName,
    nonBlankText,
    parseEpicName,
    parseNonBlank,
    parseRepo,
    planName,
    repoText,
    shaText,
    shellPath,
    shellPathRule,
    shellPathText,
    taskIdText,
    taskList,
    topicText,
    urlText,
 )
import Shared.Stored.Text (OneLine, Verbatim, parseOneLine, parseVerbatim)
import Shared.Stored.Tier (Tier (..), tierText)

{- | An I-JSON integer (RFC 7493 s2.2): under 2^53, so every JSON reader
reads it exactly. One at or above does not fit, so its row reads as
'Run.Codec.Unknown'. The bound is sound for a voided seq: @appendTo@
("Run.Fold") logs a void only of a seq the run already logged, and no
run logs 2^53 events.
-}
ijsonNatural :: Natural -> Parser Natural
ijsonNatural n
    | toInteger n <= maxIJsonInteger = pure n
    | otherwise = fail (show n <> " is no I-JSON integer: it is 2^53 or more")

nonBlankAt :: Key -> Object -> Parser NonBlank
nonBlankAt key obj = obj .: key >>= named "non-blank line" parseNonBlank

headShaAt :: Object -> Parser Sha
headShaAt obj = obj .: "head_sha" >>= headShaNamed

-- | The commit, when the row names one.
headShaIn :: Object -> Parser (Maybe Sha)
headShaIn obj = obj .:? "head_sha" >>= traverse headShaNamed

headShaNamed :: Text -> Parser Sha
headShaNamed = named "head sha" (Field.decode Field.sha)

sessionAt :: Object -> Parser SessionId
sessionAt obj = obj .: "session_id" >>= named "session" (Field.decode Field.session)

spanIdOf :: Natural -> Parser SpanId
spanIdOf n = SpanId <$> ijsonNatural n

planFileAt :: Key -> Key -> Object -> Parser PlanFile
planFileAt path sha obj =
    PlanFile
        <$> (obj .: path >>= pathOf)
        <*> (obj .: sha >>= named "sha256" parseSha256)

childOf :: Object -> Parser RunId
childOf obj = obj .: "child" >>= runIdOf

taskIdOf :: Object -> Parser TaskId
taskIdOf obj = TaskId <$> obj .: "task"

-- | A task by its identity: its id under @task@, beside its breakdown's seq.
taskRefData :: TaskRef -> Series
taskRefData ref = "task" .= taskIdText ref.task <> "breakdown" .= ref.breakdown

taskRefOf :: Object -> Parser TaskRef
taskRefOf obj = TaskRef <$> taskIdOf obj <*> breakdownSeqOf obj

requirementIdData :: RequirementId -> Series
requirementIdData rid = "requirement" .= requirementIdText rid

requirementIdAt :: Object -> Parser RequirementId
requirementIdAt obj =
    obj .: "requirement" >>= named "requirement id" parseRequirementId

-- | A line from 1 under @line@.
lineKeyAt :: Object -> Parser Line
lineKeyAt obj =
    obj .: "line"
        >>= maybe (fail "\"line\" is a line from 1") pure . lineFrom

pathNamed :: Text -> Parser Path
pathNamed = named "path, no space or colon" parsePath

breakdownSeqOf :: Object -> Parser Natural
breakdownSeqOf obj = obj .: "breakdown" >>= ijsonNatural

-- | Lines added and removed, as OpenTelemetry's @vcs.line_change.type@ names them.
linesData :: Lines -> Series
linesData counted = "lines_added" .= counted.added <> "lines_removed" .= counted.removed

-- | @lines_added@ and @lines_removed@ both, or neither where no count is known.
linesOf :: Object -> Parser (Maybe Lines)
linesOf obj =
    (,) <$> obj .:? "lines_added" <*> obj .:? "lines_removed"
        >>= bothOrNeither "lines added" "lines removed"
        >>= traverse
            (\(added, removed) -> Lines <$> ijsonNatural added <*> ijsonNatural removed)

{- | Two keys that come together: both, or neither. One alone is refused,
the refusal naming the one missing.
-}
bothOrNeither :: String -> String -> (Maybe a, Maybe b) -> Parser (Maybe (a, b))
bothOrNeither oneKey otherKey = \case
    (Just one, Just other) -> pure (Just (one, other))
    (Nothing, Nothing) -> pure Nothing
    (Just _, Nothing) -> fail (oneKey <> " with no " <> otherKey)
    (Nothing, Just _) -> fail (otherKey <> " with no " <> oneKey)

-- | A child's task, copied from its @spawned@: @task@ and @breakdown@ both, or neither for an untasked child.
childTaskRefOf :: Object -> Parser (Maybe TaskRef)
childTaskRefOf obj =
    (,) <$> obj .:? "task" <*> obj .:? "breakdown"
        >>= bothOrNeither "task" "breakdown"
        >>= traverse (\(task, n) -> TaskRef (TaskId task) <$> ijsonNatural n)

{- | What a review run reviews: its PR's url, or the base its diff is from.
Flat keys beside @flow@ admit exactly the valid runs, so the wire needs no
nesting.
-}
reviewsData :: RunFlow -> Series
reviewsData = \case
    Leads _ -> mempty
    Reviews _ (ReviewsPr (Url url)) -> "review_pr" .= url
    Reviews _ (ReviewsFrom (Branch base)) -> "review_base" .= base

{- | A review run's one target; any other run has none. Which review flow
it is comes from @flow@ itself, so an old @"review"@ start reads as one.
-}
runFlowOf :: Object -> FlowName -> Parser RunFlow
runFlowOf obj name = do
    pr <- obj .:? "review_pr"
    base <- obj .:? "review_base"
    case (flowKind name, pr, base) of
        (Left reviewed, Just url, Nothing) -> pure (Reviews reviewed (ReviewsPr (Url url)))
        (Left reviewed, Nothing, Just ref) -> pure (Reviews reviewed (ReviewsFrom (Branch ref)))
        (Left _, _, _) -> fail "a review run reviews one PR or one base"
        (Right led, Nothing, Nothing) -> pure (Leads led)
        (Right _, _, _) -> fail "only a review run reviews a PR or a base"

-- | An absolute, normalised path, as 'absPath' takes it.
pathOf :: Text -> Parser AbsPath
pathOf = named "absolute normalised path" (absPath . Text.unpack)

-- | A run's GitHub repo, @OWNER/REPO@: left out when it has none.
repoData :: Maybe Repo -> Series
repoData = foldMap (("repo" .=) . repoText)

repoOf :: Object -> Parser (Maybe Repo)
repoOf obj = obj .:? "repo" >>= traverse (named "repo" parseRepo)

{- | An event's labels, an optional key: none is left out, so a log written
before labels reads as none, and an event with none writes as it did then.
-}
labelsData :: Set RunLabel -> Series
labelsData labels
    | Set.null labels = mempty
    | otherwise = "labels" .= map runLabelText (Set.toList labels)

labelsOf :: Object -> Parser (Set RunLabel)
labelsOf obj =
    Set.fromList . fromMaybe []
        <$> (obj .:? "labels" >>= traverse (traverse (named "label" parseRunLabel)))

tierData :: Tier -> Series
tierData tier = "tier" .= tierText tier

{- | A note's or an artifact's tier, written always: a log written before
tiers has no key, and its items read as 'Useful' (#651).
-}
tierOf :: Object -> Parser Tier
tierOf obj = fromMaybe Useful <$> (obj .:? "tier" >>= traverse tierNamed)

tierNamed :: Text -> Parser Tier
tierNamed = named "tier" (parseByName tierText)

qidData :: QId -> Series
qidData qid = "qid" .= qidText qid

qidOf :: Object -> Parser QId
qidOf obj = obj .: "qid" >>= named "question id" parseQId

itemIdNamed :: Text -> Parser ItemId
itemIdNamed = either (fail . Text.unpack) pure . parseItemId

verbatimAt :: Key -> Object -> Parser Verbatim
verbatimAt key obj = obj .: key >>= named "verbatim words" parseVerbatim

-- | @"reply": "chose"@ or @"other"@, beside the @answer@ text.
replyData :: Reply -> Series
replyData = \case
    Chose answer -> "reply" .= ("chose" :: Text) <> "answer" .= answer
    Other answer -> "reply" .= ("other" :: Text) <> "answer" .= answer

replyOf :: Object -> Parser Reply
replyOf obj =
    obj .: "reply" >>= \case
        "chose" -> Chose <$> obj .: "answer"
        "other" -> Other <$> obj .: "answer"
        other -> fail ("reply \"chose\" or \"other\", not " <> show (other :: Text))

oneLineAt :: Key -> Object -> Parser OneLine
oneLineAt key obj = obj .: key >>= oneLineOf

oneLineOf :: Text -> Parser OneLine
oneLineOf raw = maybe (fail (show raw <> " holds a line break")) pure (parseOneLine raw)

runIdOf :: Text -> Parser RunId
runIdOf raw =
    maybe
        (fail ("run id " <> show raw <> " is empty, h, or holds a colon or a line break"))
        pure
        (parseRunId raw)

headData :: Sha -> Series
headData sha = "head_sha" .= shaText sha

urlData :: Url -> Series
urlData url = "url" .= urlText url

draftData :: DraftPr -> Series
draftData draft =
    urlData draft.url
        <> "base" .= branchText draft.base
        <> "branch" .= branchText draft.branch

commitData :: Commit -> Series
commitData commit = headData commit.head <> "touches" .= map areaName (Set.toList commit.touches)

picksData :: Picks -> Series
picksData picks =
    "rows" .= map (\(Label label) -> label) (Set.toList picks.rows)
        <> verdictsData picks.verdicts

-- | The verdicts under @verdicts@, each keyed by its requirement's version or its legacy text.
verdictsData :: Map VerdictKey Judgement -> Series
verdictsData verdicts = pair "verdicts" (list verdictEncoding (Map.toList verdicts))
  where
    verdictEncoding (key, judgement) =
        pairs (verdictKeyData key <> "outcome" .= judgementName judgement)

-- | A verdict key, flat: tagged @keyed@ with its requirement and version, or @legacy@ with its text.
verdictKeyData :: VerdictKey -> Series
verdictKeyData = \case
    Keyed rid (Version version) ->
        tag "keyed"
            <> "requirement" .= requirementIdText rid
            <> "version" .= version
    Legacy text -> tag "legacy" <> "text" .= text

tasksData :: Tasks -> Series
tasksData tasks = pair "tasks" (list taskEncoding (taskList tasks))

-- | No key for the tasks added, the legacy @tasks@ list for the tasks listed.
breakdownTasksData :: BreakdownTasks -> Series
breakdownTasksData = \case
    TasksAdded -> mempty
    TasksListed tasks -> tasksData tasks

taskEncoding :: Task -> Encoding
taskEncoding task =
    pairs $
        "id" .= taskIdText task.id
            <> "title" .= nonBlankText task.title
            <> "deps" .= map taskIdText task.deps
            <> baseData task.base
            <> "branch" .= branchText task.branch
            <> "fuel" .= fuelName task.fuel
            <> "qa" .= task.qa
            <> "heavy" .= task.heavy
            <> "security" .= map topicText (Set.toList task.security)
            <> shapeData task.shape
            <> planData task.plan
            <> foldMap (("repo" .=) . repoText) task.repo
            <> foldMap (("worktree" .=) . shellPathText) task.worktree
            <> flowData task.flow

-- | The default flow is omitted: @flow@ is an optional key.
flowData :: FlowName -> Series
flowData = foldMap ("flow" .=) . namedFlowText

planData :: PlanCall -> Series
planData plan = "plan" .= planName plan

-- | A union under @base@: @{kind: on_default}@, @{kind: on_epic, epic}@ or @{kind: on_task, task}@.
baseData :: Base -> Series
baseData = pair "base" . baseEncoding

baseEncoding :: Base -> Encoding
baseEncoding base = pairs $ case base of
    OnDefault -> tag "on_default"
    OnEpic epic -> tag "on_epic" <> "epic" .= epicNameText epic
    OnTask task -> tag "on_task" <> "task" .= taskIdText task

-- | A union under @shape@: @{kind: own_pr}@ or @{kind: round_on, pr_url}@.
shapeData :: Shape -> Series
shapeData shape = pair "shape" . pairs $ case shape of
    OwnPr -> tag "own_pr"
    RoundOn url -> tag "round_on" <> "pr_url" .= urlText url

headOf :: Object -> Parser Sha
headOf obj = Sha <$> obj .: "head_sha"

urlOf :: Object -> Parser Url
urlOf obj = Url <$> obj .: "url"

draftOf :: Object -> Parser DraftPr
draftOf obj =
    DraftPr
        <$> urlOf obj
        <*> (Branch <$> obj .: "base")
        <*> (Branch <$> obj .: "branch")

commitOf :: Object -> Parser Commit
commitOf obj =
    Commit
        <$> headOf obj
        <*> ( Set.fromList
                <$> (obj .: "touches" >>= traverse (named "area" (parseByName areaName)))
            )

picksOf :: Object -> Parser Picks
picksOf obj =
    Picks
        <$> (obj .: "rows" >>= distinct "row" . map Label)
        <*> verdictsOf obj

-- | The verdicts 'verdictsData' writes: one per key.
verdictsOf :: Object -> Parser (Map VerdictKey Judgement)
verdictsOf obj =
    obj .: "verdicts"
        >>= traverse (withObject "verdict" verdictOf)
        >>= keyed "requirement"
  where
    verdictOf verdict =
        (,)
            <$> verdictKeyOf verdict
            <*> (verdict .: "outcome" >>= named "outcome" (parseByName judgementName))

-- | The verdict key 'verdictKeyData' writes.
verdictKeyOf :: Object -> Parser VerdictKey
verdictKeyOf obj =
    obj .: "kind" >>= \case
        "keyed" ->
            Keyed
                <$> (obj .: "requirement" >>= named "requirement id" parseRequirementId)
                <*> (Version <$> obj .: "version")
        "legacy" -> Legacy <$> obj .: "text"
        other -> unknownCase "verdict key" other

-- | A requirement group as the log lists it: its ids.
requirementGroupData :: NonEmpty RequirementId -> [Text]
requirementGroupData = map requirementIdText . toList

-- | A requirement group the log lists: one id at least.
requirementGroupOf :: [Text] -> Parser (NonEmpty RequirementId)
requirementGroupOf raw =
    traverse (named "requirement id" parseRequirementId) raw
        >>= maybe (fail "a requirement group is empty") pure . NonEmpty.nonEmpty

-- | A breakdown as a legacy @breakdown.done@ lists it.
breakdownOf :: Value -> Parser Tasks
breakdownOf value = do
    tasks <- parseJSON value >>= traverse taskOf
    case NonEmpty.nonEmpty tasks of
        Nothing -> fail "a breakdown has a task at least"
        Just some -> either (fail . Text.unpack . breakdownErrorText) pure (breakdown some)
  where
    breakdownErrorText = \case
        TaskTwice (TaskId task) -> "task " <> task <> " is named twice"
        DependsLater (TaskId task) (TaskId dep) ->
            "unknown_task - task "
                <> task
                <> " depends on "
                <> dep
                <> ", which is not an earlier task"
        BaseLater (TaskId task) (TaskId base) ->
            "unknown_task - task "
                <> task
                <> " has base "
                <> base
                <> ", which is not an earlier task"

{- | A breakdown's tasks: none listed for the tasks added, else the legacy
list ('BreakdownTasks').
-}
breakdownTasksOf :: Object -> Parser BreakdownTasks
breakdownTasksOf obj = maybe TasksAdded TasksListed <$> (obj .:? "tasks" >>= traverse breakdownOf)

-- | A task as the log holds it.
taskOf :: Value -> Parser Task
taskOf = withObject "task" taskFieldsOf

{- | By name, as a field a later breakdown adds is one more line; an optional
one is omitted when absent. The id @head@ is refused: @state record task
head@ takes that word's place.
-}
taskFieldsOf :: Object -> Parser Task
taskFieldsOf obj = do
    taskId <- obj .: "id" >>= newIdOf
    title <- obj .: "title" >>= titleOf
    deps <- map TaskId <$> obj .: "deps"
    base <- obj .: "base" >>= baseOf
    branch <- Branch <$> obj .: "branch"
    fuel <- obj .: "fuel" >>= named "fuel" parseFuel
    qa <- obj .: "qa"
    heavy <- obj .: "heavy"
    security <-
        obj .: "security"
            >>= traverse (named "topic" (parseByName topicText))
            >>= distinct "topic"
    shape <- shapeOf obj
    plan <- planOf obj
    repo <- obj .:? "repo" >>= traverse (named "repo" parseRepo)
    worktree <- obj .:? "worktree" >>= traverse worktreeOf
    flow <-
        fromMaybe defaultFlow
            <$> (obj .:? "flow" >>= traverse (named "flow" (parseByName flowText)))
    pure
        Task
            { id = taskId
            , title
            , deps
            , base
            , branch
            , fuel
            , qa
            , heavy
            , security
            , shape
            , plan
            , repo
            , worktree
            , flow
            }
  where
    newIdOf raw
        | raw == "head" =
            fail
                ( "task id "
                    <> show raw
                    <> " is taken by state record task "
                    <> Text.unpack raw
                    <> ": name the task otherwise"
                )
        | otherwise = pure (TaskId raw)
    titleOf raw =
        maybe
            (fail ("a title is one line, not blank, not " <> show raw))
            pure
            (parseNonBlank raw)
    worktreeOf path =
        maybe
            (fail ("a worktree is " <> shellPathRule <> ", not " <> show path))
            pure
            (shellPath path)

{- | A task's base, the union by @kind@. A bare branch name, as a base once
was, is refused with the three forms: a base names no branch itself.
-}
baseOf :: Value -> Parser Base
baseOf = \case
    value@(Object _) -> tagged "base" caseOf value
    String raw -> fail ("a base is " <> forms <> ", not the bare name " <> show raw)
    _ -> fail ("a base is " <> forms)
  where
    forms = Text.unpack baseForms
    caseOf obj = \case
        "on_default" -> pure OnDefault
        "on_epic" -> obj .: "epic" >>= fmap OnEpic . named "epic name" parseEpicName
        "on_task" -> OnTask . TaskId <$> obj .: "task"
        other -> unknownCase "base" other

shapeOf :: Object -> Parser Shape
shapeOf obj =
    obj .: "shape" >>= tagged "shape" caseOf
  where
    caseOf shape = \case
        "own_pr" -> pure OwnPr
        "round_on" -> RoundOn . Url <$> shape .: "pr_url"
        other -> unknownCase "shape" other

planOf :: Object -> Parser PlanCall
planOf obj = obj .: "plan" >>= named "plan" (parseByName planName)

{- | A list read as a set, refusing a repeat: a set would keep one copy
silently, and a log naming one twice is a bug in its writer.
-}
distinct :: (Ord a) => String -> [a] -> Parser (Set a)
distinct what = fmap Map.keysSet . keyed what . map (,())

-- | Pairs read as a map, refusing a repeated key, where a map would keep the last.
keyed :: (Ord k) => String -> [(k, v)] -> Parser (Map k v)
keyed what entries
    | Map.size byKey == length entries = pure byKey
    | otherwise = fail ("repeated " <> what)
  where
    byKey = Map.fromList entries

named :: String -> (Text -> Maybe a) -> Text -> Parser a
named what parse raw = maybe (unknownCase what raw) pure (parse raw)

-- | The refusal of a word, or a union's @kind@, that names no case.
unknownCase :: String -> Text -> Parser a
unknownCase what raw = fail ("unknown " <> what <> " " <> show raw)

{- | A union's tag, RFC 8927's discriminator: the one key named @kind@. A
'Series' for an encoding, a pair for a 'Value'.
-}
tag :: (KeyValue e kv) => Text -> kv
tag = ("kind" .=)

-- | The case of a union by its @kind@: each case reads the object's other keys.
tagged :: String -> (Object -> Text -> Parser a) -> Value -> Parser a
tagged what caseOf = withObject what (\obj -> obj .: "kind" >>= caseOf obj)

{- | An object of these keys alone: another may be a typo, and the
reader would go on without what it was meant to say.
-}
closed :: String -> [Key] -> (Object -> Parser a) -> Value -> Parser a
closed what known parser = withObject what $ \obj -> do
    traverse_
        (fail . ("unknown key: " <>) . Key.toString)
        (filter (`notElem` known) (KeyMap.keys obj))
    parser obj

-- | The three bases a refusal names, as a task file spells them.
baseForms :: Text
baseForms =
    baseFormsBy
        "<earlier task id>"
        ( LazyText.toStrict
            . LazyText.decodeUtf8
            . encodingToLazyByteString
            . baseEncoding
        )

-- | A JSON value that is I-JSON, no top-level null, within 'ijsonCap': built only by 'ijsonOf'.
newtype IJson = IJson Value
    deriving stock (Eq, Show)

ijsonValue :: IJson -> Value
ijsonValue (IJson value) = value

-- | Why a text is no stopgap value: one case per rule.
data IJsonRefusal
    = {- | No JSON text, as aeson reads it: bad syntax, text after the value,
      invalid UTF-8 or a lone surrogate, escaped or not (RFC 7493 s2.1).
      -}
      NotJson Text
    | -- | An object repeats this key, at any depth (RFC 7493 s2.3).
      RepeatedKey Key
    | -- | An integer past 2^53-1 in magnitude: not every reader reads it exactly (RFC 7493 s2.2).
      BigInteger Scientific
    | -- | A number past a double's range, too large or too small to be one (RFC 7493 s2.2).
      OutOfRange Scientific
    | -- | A key or a string holds this Unicode noncharacter (RFC 7493 s2.1).
      Noncharacter Char
    | -- | A null value: a stopgap is unset, never set to null.
      TopLevelNull
    | -- | The value's encoding takes this many octets, past 'ijsonCap'.
      OverCap Int64
    deriving stock (Eq, Show)

{- | The value of a JSON text, or the first rule it breaks. aeson reads it
first: it refuses bad syntax, trailing text and lone surrogates, but keeps
one of a repeated key and any number, which the checks after it catch.
-}
parseIJson :: Text -> Either IJsonRefusal IJson
parseIJson raw = do
    value <- first (NotJson . Text.pack) (eitherDecodeStrictText raw)
    case repeatedKeys raw of
        Right [] -> ijsonOf value
        Right (key : _) -> Left (RepeatedKey key)
        Left why -> Left (NotJson (Text.pack why))

{- | A decoded value as a stopgap's: what a repeated key would have been is
gone by now, so a text is read by 'parseIJson'; the log's own value, by this.
-}
ijsonOf :: Value -> Either IJsonRefusal IJson
ijsonOf = \case
    Null -> Left TopLevelNull
    value -> do
        valid value
        let octets = Lazy.length (encode value)
        if octets > ijsonCap then Left (OverCap octets) else Right (IJson value)

{- | The most octets a value takes as the log stores it, aeson's encoding:
the same bytes whatever spacing or escapes the text it came from had.
-}
ijsonCap :: Int64
ijsonCap = 1024

-- | The largest integer every JSON reader reads exactly: 2^53-1 (RFC 7493 s2.2).
maxIJsonInteger :: Integer
maxIJsonInteger = 2 ^ (53 :: Int) - 1

valid :: Value -> Either IJsonRefusal ()
valid = \case
    Object members ->
        traverse_
            (\(key, member) -> text (Key.toText key) >> valid member)
            (KeyMap.toList members)
    Array items -> traverse_ valid items
    String s -> text s
    Number n -> number n
    Bool _ -> Right ()
    Null -> Right ()
  where
    text = traverse_ (Left . Noncharacter) . Text.find isNoncharacter

{- | Bounded checks only: an exponent as large as @1e1000000000@ is never
expanded into the integer it names.
-}
number :: Scientific -> Either IJsonRefusal ()
number n
    | isInteger n = case toBoundedInteger @Int64 n of
        Just i | abs (toInteger i) <= maxIJsonInteger -> Right ()
        _ -> Left (BigInteger n)
    | otherwise = case toBoundedRealFloat @Double n of
        Right _ -> Right ()
        Left _ -> Left (OutOfRange n)

-- | One of Unicode's 66 noncharacters: U+FDD0..U+FDEF, and the last two of each plane.
isNoncharacter :: Char -> Bool
isNoncharacter c = (c >= '\xFDD0' && c <= '\xFDEF') || ord c .&. 0xFFFE == 0xFFFE

{- | The keys some object of this JSON text repeats, at any depth, from
aeson's token stream: a decoded 'Value' keeps one of them and hides the rest.
-}
repeatedKeys :: Text -> Either String [Key]
repeatedKeys = fmap fst . value . textToTokens
  where
    value :: Tokens k String -> Either String ([Key], k)
    value = \case
        TkLit _ rest -> Right ([], rest)
        TkText _ rest -> Right ([], rest)
        TkNumber _ rest -> Right ([], rest)
        TkArrayOpen items -> array items
        TkRecordOpen members -> record Set.empty members
        TkErr err -> Left err
    array :: TkArray k String -> Either String ([Key], k)
    array = \case
        TkItem item -> do
            (inItem, items) <- value item
            (inRest, rest) <- array items
            pure (inItem <> inRest, rest)
        TkArrayEnd rest -> Right ([], rest)
        TkArrayErr err -> Left err
    record :: Set.Set Key -> TkRecord k String -> Either String ([Key], k)
    record seen = \case
        TkPair key member -> do
            (inMember, members) <- value member
            (inRest, rest) <- record (Set.insert key seen) members
            pure ([key | Set.member key seen] <> inMember <> inRest, rest)
        TkRecordEnd rest -> Right ([], rest)
        TkRecordErr err -> Left err
