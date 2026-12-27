{- | The poster's GitHub REST requests and the lists it reads back, as plain
values: the shell sends them through "Shared.Effects.Github". Pure.

Every review is a @COMMENT@: the poster never approves nor blocks a pull
request. Line comments sit on the diff's new side (@RIGHT@).
-}
module Processes.Poster.Workflows.GitHub (
    Write (..),
    request,
    reviewsPath,
    commentsPath,
    Listing (..),
    decodePosted,
) where

import Control.Monad ((<=<))
import Data.Aeson (Key, Value, object, withArray, withObject, (.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Finding (
    lineNumber,
    linesEnd,
    linesStart,
    rangeEnd,
 )
import Facts.Review.Logic.Post (PartFile (..), PartInline (..), bodyText)
import Processes.Poster.Logic.Ledger (Posted (..), PrNumber, prNumberText)
import Shared.Github.Rest (ApiPath (..))
import Shared.Stored.FilePath (pathText)
import Shared.Stored.Login (Login (..))
import Shared.Stored.StepArtifact (Repo (..), Sha, parseSha, shaText)

-- | One write the poster makes on the pull request.
data Write
    = -- | A review with this body and these line comments.
      Review Text [PartInline]
    | -- | A review of these line comments with no body.
      BareReview (NonEmpty PartInline)
    | -- | A comment on a whole file, which GitHub wraps in a review of its own.
      FileComment PartFile
    deriving stock (Eq, Show)

{- | The write as the endpoint and JSON body of a POST on the pull request,
made on the head @sha@.
-}
request :: Repo -> PrNumber -> Sha -> Write -> (ApiPath, Value)
request repo number sha = \case
    Review body comments -> (reviews, review (("body" .= body) : [lineComments comments]))
    BareReview comments -> (reviews, review [lineComments (toList comments)])
    FileComment comment ->
        ( commentsPath repo number
        , object
            [ "commit_id" .= shaText sha
            , "path" .= pathText comment.path
            , "body" .= bodyText comment.body
            , "subject_type" .= ("file" :: Text)
            ]
        )
  where
    reviews = reviewsPath repo number
    review fields =
        object (["commit_id" .= shaText sha, "event" .= ("COMMENT" :: Text)] <> fields)
    lineComments comments = "comments" .= map lineComment comments

{- | A review's line comment: @line@ its last line, and for a range
@start_line@ its first, both on the new side.
-}
lineComment :: PartInline -> Value
lineComment comment =
    object
        ( [ "path" .= pathText comment.path
          , "line" .= lineNumber (linesEnd comment.lines)
          , "side" .= right
          , "body" .= bodyText comment.body
          ]
            <> rangeStart
        )
  where
    rangeStart :: [Pair]
    rangeStart = case rangeEnd comment.lines of
        Just _ ->
            [ "start_line" .= lineNumber (linesStart comment.lines)
            , "start_side" .= right
            ]
        Nothing -> []
    right = "RIGHT" :: Text

-- | The pull request's reviews: POST creates one, a list reads them.
reviewsPath :: Repo -> PrNumber -> ApiPath
reviewsPath repo number = pullPath repo number "reviews"

-- | The pull request's review comments: POST creates one, a list reads them.
commentsPath :: Repo -> PrNumber -> ApiPath
commentsPath repo number = pullPath repo number "comments"

pullPath :: Repo -> PrNumber -> Text -> ApiPath
pullPath repo number endpoint =
    ApiPath $
        Text.intercalate
            "/"
            ["repos", repo.owner, repo.name, "pulls", prNumberText number, endpoint]

-- | Which of the pull request's lists: its reviews or its review comments.
data Listing = ReviewList | CommentList
    deriving stock (Eq, Show)

{- | The reviews or review comments of a list, as @gh api --paginate
--slurp@ prints it: an array of pages, each an array. An entry with no
author (a deleted account) or no commit (GitHub's schema allows a null one)
is left out: the poster's own posts always have both.
-}
decodePosted :: Listing -> ByteString -> Either String [Posted]
decodePosted listing = parseEither pages <=< Aeson.eitherDecodeStrict
  where
    pages = withArray "pages" (fmap (foldMap catMaybes) . traverse page . toList)
    page = withArray "page" (traverse (posted (commitKey listing)) . toList)

{- | The field naming the commit a post was made on. A push moves a review
comment's @commit_id@ to the new head; its @original_commit_id@ stays. A
review has only @commit_id@, which stays.
-}
commitKey :: Listing -> Key
commitKey = \case
    ReviewList -> "commit_id"
    CommentList -> "original_commit_id"

posted :: Key -> Value -> Parser (Maybe Posted)
posted key = withObject "post" $ \o -> do
    login <- o .:? "user" >>= traverse (withObject "user" (.: "login"))
    commit <- o .:? key
    body <- o .: "body"
    -- A commit that is no SHA cannot be the head the poster posts on.
    pure (Posted <$> fmap Login login <*> (commit >>= parseSha) <*> pure body)
