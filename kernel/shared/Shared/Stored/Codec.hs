-- | The JSON of the shared words.
module Shared.Stored.Codec (
    ijsonNatural,
    nonBlankAt,
    headShaAt,
    headShaIn,
    sessionAt,
    spanIdOf,
    planFileAt,
    childOf,
    taskOf,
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
) where

import Data.Aeson (Key, Object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (AbsPath, absPath, parseSha256)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath (Line, Path, lineFrom, parsePath)
import Shared.Stored.FlowName (FlowName, flowKind)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.IJson (maxIJsonInteger)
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
    parseRequirementId,
    requirementIdText,
 )
import Shared.Stored.RunLabel (RunLabel, parseRunLabel, runLabelText)
import Shared.Stored.StepArtifact (
    Branch (..),
    NonBlank,
    Repo,
    ReviewTarget (..),
    RunFlow (..),
    Sha,
    TaskId (..),
    Url (..),
    named,
    parseNonBlank,
    parseRepo,
    repoText,
    taskIdText,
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

taskOf :: Object -> Parser TaskId
taskOf obj = TaskId <$> obj .: "task"

-- | A task by its identity: its id under @task@, beside its breakdown's seq.
taskRefData :: TaskRef -> Series
taskRefData ref = "task" .= taskIdText ref.task <> "breakdown" .= ref.breakdown

taskRefOf :: Object -> Parser TaskRef
taskRefOf obj = TaskRef <$> taskOf obj <*> breakdownSeqOf obj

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
