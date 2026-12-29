-- | Values a test spells as text, parsed: a bad one is the test's bug, so it errors.
module Shared.Testlib.Spelled (
    text,
    requirementId,
    fromRight',
    lenient,
    spelled,
    replacing,
    oneLine,
    titled,
    verbatim,
    epicNamed,
    runId,
    run,
    absolutePath,
    uri,
    httpStatus,
    response,
    responded,
    ijson,
    sliceId,
    shardId,
    shardIds,
    tasksOf,
    listedOf,
) where

import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.Artifact (AbsPath, Uri, absPath, parseUri)
import Shared.Stored.HttpStatus (HttpStatus, parseHttpStatus)
import Shared.Stored.IJson (IJson, parseIJson)
import Shared.Stored.Id (
    RunId,
    ShardId,
    SliceId,
    newShardId,
    newSliceId,
    parseRunId,
 )
import Shared.Stored.RequirementId (RequirementId, parseRequirementId)
import Shared.Stored.StepArtifact (
    BreakdownTasks (..),
    EpicName,
    NonBlank,
    Task (..),
    Tasks,
    breakdown,
    knownNonBlank,
    parseEpicName,
 )
import Shared.Stored.Text (OneLine, Verbatim, parseOneLine, parseVerbatim)

-- | A literal as text, where nothing else gives its type, as after @.=@.
text :: Text -> Text
text = id

-- | @R<n>@, n from 1.
requirementId :: Natural -> RequirementId
requirementId =
    fromMaybe (error "R<n> from 1 is an id")
        . parseRequirementId
        . ("R" <>)
        . Text.pack
        . show

-- | Every id 'Shared.Testlib.IdGen.genShardId' draws.
shardIds :: [ShardId]
shardIds = map shardId ["api", "ui", "db", "docs"]

shardId :: Text -> ShardId
shardId = fromRight' . newShardId

-- | The fixture's value: a refusal is a broken fixture.
fromRight' :: (Show e) => Either e a -> a
fromRight' = either (error . show) id

-- | The steps taken in order from this state, each refused one skipped.
lenient :: (step -> s -> Either e s) -> s -> [step] -> s
lenient take' = foldl (\now step -> fromRight now (take' step now))

-- | The slice of this id, which a test spells right.
sliceId :: Text -> SliceId
sliceId = either (error . show) id . newSliceId

-- | A title for a test's task, which is not blank.
titled :: Text -> NonBlank
titled = knownNonBlank

-- | A user's words for a test's instruction, which are not blank.
verbatim :: Text -> Verbatim
verbatim = fromMaybe (error "a test's instruction is not blank") . parseVerbatim

-- | An epic name for a test, a slug.
epicNamed :: Text -> EpicName
epicNamed = fromMaybe (error "a test's epic name is a slug") . parseEpicName

-- | A breakdown the test spells, which must be one 'breakdown' accepts.
tasksOf :: NonEmpty Task -> Tasks
tasksOf = either (error . show) id . breakdown

-- | A legacy @breakdown.done@'s tasks, listed in the event itself ('tasksOf').
listedOf :: NonEmpty Task -> BreakdownTasks
listedOf = TasksListed . tasksOf

-- | A line the test spells, which must hold no line break.
oneLine :: Text -> OneLine
oneLine = spelled "not one line" parseOneLine

-- | What the test spells, parsed: a bad one is the test's bug, told as this and shown.
spelled :: (Show raw) => String -> (raw -> Maybe a) -> raw -> a
spelled why parse raw = fromMaybe (error (why <> ": " <> show raw)) (parse raw)

{- | Errors when @old@ is absent, so a stale pattern fails its test instead of
quietly checking the unchanged line.
-}
replacing :: Text -> (Text, Text) -> Text
replacing whole (old, new)
    | old `Text.isInfixOf` whole = Text.replace old new whole
    | otherwise = error ("replacing: " <> show old <> " is not in " <> show whole)

-- | A run id the test spells, which must be one the kernel accepts.
runId :: Text -> RunId
runId = spelled "not a run id" parseRunId

-- | A path the test spells, which must be absolute and normalised.
absolutePath :: FilePath -> AbsPath
absolutePath = spelled "not an absolute path" absPath

-- | A stopgap value the test spells, which must be I-JSON.
ijson :: Text -> IJson
ijson raw =
    either
        (error . (("not I-JSON: " <> show raw <> " ") <>) . show)
        id
        (parseIJson raw)

-- | A URL the test spells, which must be an absolute URI.
uri :: Text -> Uri
uri = spelled "not a URI" parseUri

-- | A status code the test spells, which must be one of HTTP.
httpStatus :: Natural -> HttpStatus
httpStatus = spelled "not an HTTP status" parseHttpStatus

-- | GitHub's response with this status, these headers and this body.
response :: Natural -> [(Text, Text)] -> ByteString -> RestResponse
response status fields = RestResponse (httpStatus status) (headers fields)

-- | What a call gives when GitHub answers it with this 'response'.
responded :: Natural -> [(Text, Text)] -> ByteString -> RestResult
responded status fields = Responded . response status fields

run :: RunId
run = runId "r7f2"
