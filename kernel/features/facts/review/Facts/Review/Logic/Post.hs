{- | What the poster posts for one review round: the head it reviewed, how far
the review got, and its parts, each one GitHub review within GitHub's limits.
Its JSON is the report's wire format v3,
@programs/agents/kernel/schema/review-report.v3.schema.json@. A part's
marker is derived from its place in the plan, never stored.
-}
module Facts.Review.Logic.Post (
    bodyLimit,
    bodyBytes,
    commentsPerReview,
    Body,
    parseBody,
    bodyText,
    withLine,
    prefixWithin,
    PostPlan (..),
    PostPart,
    postPart,
    partSummary,
    partInline,
    partFileLevel,
    trimFileLevel,
    topUp,
    PartInline (..),
    PartFile (..),
    partMarkers,
    reportVersion3,
    postPlanJson,
    postPlanPairs,
    postPlanOf,
    decodePostPlan,
    linesPairs,
) where

import Control.Monad (unless)
import Data.Aeson (Object, Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Traversable (mapAccumL)
import Facts.Review.Data.Stored.Finding (
    Lines,
    Marker (..),
    PartComments (..),
    Progress (..),
    Round,
    lineFrom,
    lineNumber,
    linesEnd,
    linesStart,
    oneLine,
    parseMarker,
    parseStage,
    partIndices,
    rangeEnd,
    roundFrom,
    roundNumber,
    spanning,
    stageName,
 )
import Shared.Stored.FilePath (Path, parsePath, pathText)
import Shared.Stored.StepArtifact (
    Sha,
    named,
    parseSha,
    shaText,
    tag,
    tagged,
    unknownCase,
 )

{- | The most UTF-8 bytes one body holds. GitHub publishes no limit; its API
refuses a body over 65536 characters
(https://github.com/mshick/add-pr-comment/issues/93), and a byte bounds a
code point and a UTF-16 unit alike. 60000, the adopted body budget, leaves
room under that for the marker and links the poster adds.
-}
bodyLimit :: Int
bodyLimit = 60000

bodyBytes :: Text -> Int
bodyBytes = ByteString.length . encodeUtf8

-- | The most inline comments one posted review carries, the adopted poster number.
commentsPerReview :: Int
commentsPerReview = 30

{- | A review's or a comment's Markdown as GitHub takes it: a character at
least that is no space, line breaks allowed, at most 'bodyLimit' bytes.
Built by 'parseBody' alone.
-}
newtype Body = Body Text
    deriving stock (Eq, Show)

parseBody :: Text -> Maybe Body
parseBody raw
    | Text.all isSpace raw || bodyBytes raw > bodyLimit = Nothing
    | otherwise = Just (Body raw)

bodyText :: Body -> Text
bodyText (Body text) = text

{- | The body, a blank line, then this line: a short note of the poster's.
When both pass 'bodyLimit', the body's own text is cut on a character to
make room, as the note says what is missing and outranks the body's tail.
-}
withLine :: Body -> Text -> Body
withLine (Body text) line = Body (prefixWithin (bodyLimit - bodyBytes after) text <> after)
  where
    after = "\n\n" <> line

-- | The longest start of a text within so many UTF-8 bytes, cut on a character.
prefixWithin :: Int -> Text -> Text
prefixWithin limit raw =
    Text.pack
        ( map
            snd
            ( takeWhile
                ((<= limit) . fst)
                (zip (scanl1 (+) (map charBytes (Text.unpack raw))) (Text.unpack raw))
            )
        )
  where
    charBytes = bodyBytes . Text.singleton

-- | One round's review as the poster posts it, in parts, first to last.
data PostPlan = PostPlan
    { headSha :: Sha
    , round :: Round
    , progress :: Progress
    , parts :: NonEmpty PostPart
    }
    deriving stock (Eq, Show)

{- | One posted review: its summary, its comments anchored on lines of the
diff, at most 'commentsPerReview', and the comments on a whole file the
poster posts after it. Built by 'postPart' alone and exported abstract, so
no record update skips its cap; read it with 'partSummary', 'partInline' and
'partFileLevel'.
-}
data PostPart = PostPart
    { summary :: Body
    , inline :: [PartInline]
    , fileLevel :: [PartFile]
    }
    deriving stock (Eq, Show)

-- | The part, or nothing when it holds more than 'commentsPerReview' inline comments.
postPart :: Body -> [PartInline] -> [PartFile] -> Maybe PostPart
postPart summary inline fileLevel
    | length inline > commentsPerReview = Nothing
    | otherwise = Just (PostPart {summary, inline, fileLevel})

partSummary :: PostPart -> Body
partSummary part = part.summary

partInline :: PostPart -> [PartInline]
partInline part = part.inline

partFileLevel :: PostPart -> [PartFile]
partFileLevel part = part.fileLevel

-- | The part with at most 'commentsPerReview' file-level comments, and those past them.
trimFileLevel :: PostPart -> (PostPart, [PartFile])
trimFileLevel part = (part {fileLevel = kept}, over)
  where
    (kept, over) = splitAt commentsPerReview part.fileLevel

{- | The part topped up, in order, from comments posted with no part of their
own: inline to 'commentsPerReview', file-level to as many. Then the comments
left.
-}
topUp ::
    ([PartInline], [PartFile]) -> PostPart -> (([PartInline], [PartFile]), PostPart)
topUp (inline, fileLevel) part =
    ( (inlineLeft, fileLeft)
    , part
        { inline = part.inline <> inlineHere
        , fileLevel = part.fileLevel <> fileHere
        }
    )
  where
    (inlineHere, inlineLeft) = splitAt (commentsPerReview - length part.inline) inline
    (fileHere, fileLeft) = splitAt (commentsPerReview - length part.fileLevel) fileLevel

-- | A comment on lines of a file's new side.
data PartInline = PartInline {path :: Path, lines :: Lines, body :: Body}
    deriving stock (Eq, Show)

{- | A comment on a whole file. Its body ends with its finding's marker,
the key a later post dedupes on.
-}
data PartFile = PartFile {path :: Path, body :: Body}
    deriving stock (Eq, Show)

{- | Each part with its marker: part @i@ of @n@, by its place in the plan,
with how many distinct findings of the plan's round its comments' markers
name that no earlier part names. So the parts' counts sum to the plan's
distinct finding markers, which the ledger's 'posted' check counts: two
comments of one finding, in one part or in two, count once.
-}
partMarkers :: PostPlan -> NonEmpty (Marker, PostPart)
partMarkers plan = snd (mapAccumL marked [] (partIndices plan.parts))
  where
    marked seen (index, part) =
        let new = filter (`notElem` seen) (nubOrd (findings part))
         in ( seen <> new
            ,
                ( PartMarker
                    plan.headSha
                    plan.round
                    plan.progress
                    index
                    (Counted (genericLength new))
                , part
                )
            )
    findings part =
        [ fid
        | comment <- map (.body) part.inline <> map (.body) part.fileLevel
        , Just (FindingMarker fid posted _) <- [parseMarker (bodyText comment)]
        , posted == plan.round
        ]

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
        [ "summary" .= bodyText part.summary
        , "inline" .= map inlineJson part.inline
        , "fileLevel" .= map fileJson part.fileLevel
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
