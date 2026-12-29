{- | What the poster posts for one review round: the head it reviewed, how far
the review got, and its parts, each one GitHub review within GitHub's limits.
Its JSON is "Facts.Review.View.PostPlan"'s.
-}
module Facts.Review.Data.Derived.PostPlan (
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
) where

import Data.ByteString qualified as ByteString
import Data.Char (isSpace)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Facts.Review.Data.Stored.Finding (Lines, Progress, Round)
import Shared.Stored.FilePath (Path)
import Shared.Stored.StepArtifact (Sha)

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
