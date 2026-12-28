{- | A post plan's JSON: the report's wire format v3,
@kernel/schema/review-report.v3.schema.json@.
-}
module Facts.Review.View.PostPlan (
    reportVersion3,
    postPlanJson,
    postPlanPairs,
    postPlanOf,
    decodePostPlan,
) where

import Control.Monad (unless)
import Data.Aeson (Object, Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Facts.Review.Data.Derived.PostPlan (
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    bodyLimit,
    bodyText,
    commentsPerReview,
    parseBody,
    partFileLevel,
    partInline,
    partSummary,
    postPart,
 )
import Facts.Review.Data.Stored.Finding (
    Lines,
    Progress (..),
    linesEnd,
    linesStart,
    oneLine,
    parseStage,
    rangeEnd,
    roundFrom,
    roundNumber,
    spanning,
    stageName,
 )
import Shared.Stored.FilePath (Path, lineFrom, lineNumber, parsePath, pathText)
import Shared.Stored.StepArtifact (
    named,
    parseSha,
    shaText,
    tag,
    tagged,
    unknownCase,
 )

-- | The wire format's version, in its own schema file.
reportVersion3 :: Int
reportVersion3 = 3

postPlanJson :: PostPlan -> Value
postPlanJson = object . postPlanPairs

{- | The plan's keys of a v3 document, which a report extends with the
optional fields the schema declares.
-}
postPlanPairs :: PostPlan -> [Pair]
postPlanPairs plan =
    [ "version" .= reportVersion3
    , "headSha" .= shaText plan.headSha
    , "round" .= roundNumber plan.round
    , "progress" .= progressJson plan.progress
    , "parts" .= map partJson (toList plan.parts)
    ]

progressJson :: Progress -> Value
progressJson = \case
    InProgress stage -> object [tag "in_progress", "stage" .= stageName stage]
    Complete -> object [tag "complete"]

partJson :: PostPart -> Value
partJson part =
    object
        [ "summary" .= bodyText (partSummary part)
        , "inline" .= map inlineJson (partInline part)
        , "fileLevel" .= map fileJson (partFileLevel part)
        ]

inlineJson :: PartInline -> Value
inlineJson comment =
    object
        ( ["path" .= pathText comment.path, "body" .= bodyText comment.body]
            <> linesPairs comment.lines
        )

fileJson :: PartFile -> Value
fileJson comment =
    object ["path" .= pathText comment.path, "body" .= bodyText comment.body]

{- | GitHub's review comment fields by their names: @line@ the last line,
@startLine@ the first only when the lines are more than one.
-}
linesPairs :: Lines -> [Pair]
linesPairs lines' =
    ["line" .= lineNumber (linesEnd lines')]
        <> ["startLine" .= lineNumber (linesStart lines') | Just _ <- [rangeEnd lines']]

{- | 'linesPairs' read back. A @startLine@ not before @line@ is refused, so
one place has one spelling.
-}
linesOf :: Object -> Parser Lines
linesOf obj = do
    end <- obj .: "line" >>= lineOf
    obj .:? "startLine" >>= \case
        Nothing -> pure (oneLine end)
        Just raw -> do
            start <- lineOf raw
            unless (start < end) (fail "startLine is not before line")
            pure (spanning start end)
  where
    lineOf = maybe (fail "a line counts from 1") pure . lineFrom

-- | The plan in a v3 document, its limits checked.
decodePostPlan :: ByteString -> Either String PostPlan
decodePostPlan raw = Aeson.eitherDecodeStrict raw >>= parseEither postPlanOf

postPlanOf :: Value -> Parser PostPlan
postPlanOf = withObject "post plan" $ \obj -> do
    version <- obj .: "version"
    unless
        (version == reportVersion3)
        (fail ("version " <> show version <> " is not 3"))
    PostPlan
        <$> (obj .: "headSha" >>= named "sha" parseSha)
        <*> (obj .: "round" >>= maybe (fail "a round counts from 1") pure . roundFrom)
        <*> (obj .: "progress" >>= progressOf)
        <*> (obj .: "parts" >>= traverse partOf >>= maybe (fail "no parts") pure . nonEmpty)

progressOf :: Value -> Parser Progress
progressOf = tagged "progress" $ \obj -> \case
    "in_progress" -> InProgress <$> (obj .: "stage" >>= named "stage" parseStage)
    "complete" -> pure Complete
    other -> unknownCase "progress" other

partOf :: Value -> Parser PostPart
partOf = withObject "part" $ \obj -> do
    summary <- obj .: "summary" >>= bodyOf
    inline <- obj .: "inline" >>= traverse (withObject "inline comment" inlineOf)
    fileLevel <- obj .: "fileLevel" >>= traverse (withObject "file comment" fileOf)
    maybe
        (fail ("more than " <> show commentsPerReview <> " inline comments"))
        pure
        (postPart summary inline fileLevel)

inlineOf :: Object -> Parser PartInline
inlineOf obj = PartInline <$> pathOf obj <*> linesOf obj <*> (obj .: "body" >>= bodyOf)

fileOf :: Object -> Parser PartFile
fileOf obj = PartFile <$> pathOf obj <*> (obj .: "body" >>= bodyOf)

pathOf :: Object -> Parser Path
pathOf obj = obj .: "path" >>= named "path" parsePath

-- | Not 'named': a refused body may be 60000 bytes, too long to quote.
bodyOf :: Text -> Parser Body
bodyOf =
    maybe (fail ("a body is blank or over " <> show bodyLimit <> " bytes")) pure
        . parseBody
