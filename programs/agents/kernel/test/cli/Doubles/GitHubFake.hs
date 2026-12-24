{- | GitHub as an in-memory pull request behind 'Effects.Gh''s REST
operations, doing what the poster's probes saw GitHub do (research
"GitHub REST facts for posting PR reviews"):

* @POST .../pulls/N/reviews@ creates a review and its line comments, or,
  when any anchor is off the diff, answers 422 with one phrase per bad
  anchor joined by " and ", and creates nothing.
* @POST .../pulls/N/comments@ with @subject_type: file@ creates a
  file-level comment and its own COMMENTED review with an empty body, or
  answers 422 on a path the diff does not touch.
* A list answers as @gh api --paginate --slurp@ prints it: a JSON array
  of pages of at most 100, no status or headers.

Every write is authored by 'botLogin', the token's account. Each request
takes 'latency' on the 'Clock'; a timed-out one 'timedOutAfter'. Faults are
scripted per request, numbered from 1 across lists and posts.

Not modelled: LEFT-side anchors (the diff holds RIGHT-side lines only, so a
LEFT anchor does not resolve), line comments through the comments endpoint,
a commit_id outside the pull request, and throttled lists.
-}
module Doubles.GitHubFake (
    PullRequest (..),
    pullRequest,
    Hunk (..),
    Review (..),
    ReviewState (..),
    Comment (..),
    Anchor (..),
    Fault (..),
    Refusal (..),
    Limited (..),
    Crashed (..),
    runGitHubFake,
    latency,
    timedOutAfter,
) where

import Control.Monad (unless)
import Data.Aeson (Value, encode, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Object, Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Functor (($>))
import Data.List (unfoldr)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (
    NominalDiffTime,
    UTCTime,
    addUTCTime,
    defaultTimeLocale,
    diffUTCTime,
    formatTime,
 )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (reinterpret)
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, gets, modify, runState)
import Effects.Clock (Clock, now, sleep)
import Effects.Gh (
    ApiPath (..),
    Gh (..),
    GhOutage (..),
    ListResult (..),
    RestResponse (..),
    RestResult (..),
    headers,
 )
import Numeric.Natural (Natural)
import State.Cli.Poster.Ledger (Login (..), PrNumber, botLogin, prNumberText)
import State.Run.Observation (HttpStatus, parseHttpStatus)
import State.Show (tshow)

-- | The pull request: the lines its diff touches, and what was posted on it, oldest first.
data PullRequest = PullRequest
    { number :: PrNumber
    , diff :: Map Text [Hunk]
    , reviews :: [Review]
    , comments :: [Comment]
    }
    deriving stock (Eq, Show)

-- | A pull request whose diff touches these hunks of these paths, with nothing posted yet.
pullRequest :: PrNumber -> Map Text [Hunk] -> PullRequest
pullRequest number diff = PullRequest {number, diff, reviews = [], comments = []}

-- | The RIGHT-side lines one hunk spans, both ends included.
data Hunk = Hunk {from :: Natural, to :: Natural}
    deriving stock (Eq, Show)

data Review = Review
    { id :: Natural
    , author :: Login
    , commitId :: Text
    , body :: Text
    , state :: ReviewState
    }
    deriving stock (Eq, Show)

-- | A review's state, from the event it was created with; none leaves it pending.
data ReviewState = Commented | Approved | ChangesRequested | Pending
    deriving stock (Eq, Show)

data Comment = Comment
    { id :: Natural
    , reviewId :: Natural
    , author :: Login
    , commitId :: Text
    -- ^ The head the comment sits on now: a push moves it, which the fake never does.
    , originalCommitId :: Text
    -- ^ The commit the comment was posted on, which stays.
    , path :: Text
    , body :: Text
    , anchor :: Anchor
    }
    deriving stock (Eq, Show)

-- | Where a comment sits: one RIGHT-side line, a range of them, or the whole file.
data Anchor = OnLine Natural | OnLines Natural Natural | OnFile
    deriving stock (Eq, Show)

-- | What goes wrong at one request.
data Fault
    = -- | The poster dies before this request is sent.
      Crash
    | -- | A POST lands but its response never comes; a list never answers.
      TimeOut
    | -- | 502 and nothing lands; on a list gh exits 1, which 'Effects.Gh' hands back as 'ListFailed'.
      BadGateway
    | -- | gh gets no HTTP response at all: 'RestFailed' on a POST, 'ListFailed' on a list.
      Unreachable
    | -- | From this request on, every POST is refused so until the wait has passed. Lists are served.
      Throttle Refusal NominalDiffTime
    deriving stock (Eq, Show)

-- | How GitHub refuses a throttled POST, and what it says of the time left.
data Refusal
    = -- | @retry-after@ in delta-seconds.
      RetryAfterSeconds Limited
    | -- | @retry-after@ as an IMF-fixdate (RFC 9110 s5.6.7); GitHub documents only seconds.
      RetryAfterDate Limited
    | -- | The primary limit: @x-ratelimit-remaining: 0@ and the epoch second it resets at.
      RateLimitReset Limited
    | -- | A secondary limit's message with no hint of the time left.
      SecondaryLimit Limited
    | -- | 422 "was submitted too quickly", no hint of the time left.
      TooQuickly
    deriving stock (Eq, Show)

-- | The status a rate limit answers with: GitHub uses both.
data Limited = Forbidden | TooManyRequests
    deriving stock (Eq, Show)

-- | The run stopped at a scripted 'Crash'.
data Crashed = Crashed
    deriving stock (Eq, Show)

-- | How long a request takes on the 'Clock'.
latency :: NominalDiffTime
latency = 1

-- | How long a request that times out takes: 'Effects.Gh''s REST timeout.
timedOutAfter :: NominalDiffTime
timedOutAfter = 60

{- | Serve the REST operations from this pull request, with these faults at
these request numbers. Returns the pull request as the run left it, also
when it crashed: a rerun starts from it. Any other 'Gh' operation is an
outage.
-}
runGitHubFake ::
    (Clock :> es) =>
    Map Natural Fault ->
    PullRequest ->
    Eff (Gh : es) a ->
    Eff es (Either Crashed a, PullRequest)
runGitHubFake faults start =
    fmap (fmap (.pr))
        . reinterpret
            (runState (Run start 0 Open) . runErrorNoCallStack @Crashed)
            ( \_ -> \case
                RestPost path payload ->
                    met faults >>= \case
                        Answered -> Responded <$> answerPost path payload
                        TimedOut -> answerPost path payload *> sleep (timedOutAfter - latency) $> RestTimeout
                        Failed -> sleep latency $> Responded (response 502 [] badGateway)
                        Unreached -> pure (RestFailed (ghError path unreachable))
                RestList path ->
                    met faults >>= \case
                        Answered -> answerList path
                        TimedOut -> sleep timedOutAfter $> ListTimeout
                        -- gh exits 1 on a list's 502, which 'Effects.Gh' hands back.
                        Failed -> sleep latency $> listFailed path "HTTP 502: Bad Gateway"
                        Unreached -> pure (listFailed path unreachable)
                PrView _ -> throwIO (GhOutage "the GitHub fake serves REST only")
                GraphQlQuery _ -> throwIO (GhOutage "the GitHub fake serves REST only")
                PrMerge _ _ -> throwIO (GhOutage "the GitHub fake serves REST only")
                ReadRateLimit -> throwIO (GhOutage "the GitHub fake serves REST only")
            )

data Run = Run {pr :: PullRequest, served :: Natural, gate :: Gate}

-- | Whether POSTs are refused, and until when.
data Gate = Open | Shut Refusal UTCTime

-- | What a request meets once a crash, an unreachable GitHub or a throttle has had its effect.
data Met = Answered | TimedOut | Failed | Unreached

{- | Count the request and meet its scripted fault: a crash ends it here, a
throttle shuts the gate and is answered.
-}
met ::
    (Clock :> es, State Run :> es, Error Crashed :> es) =>
    Map Natural Fault ->
    Eff es Met
met faults = do
    n <- gets @Run (\run -> run.served + 1)
    modify @Run (\run -> run {served = n})
    case Map.lookup n faults of
        Nothing -> pure Answered
        Just Crash -> throwError Crashed
        Just TimeOut -> pure TimedOut
        Just BadGateway -> pure Failed
        Just Unreachable -> pure Unreached
        Just (Throttle refusal for) -> do
            at <- now
            modify @Run (\run -> run {gate = Shut refusal (addUTCTime for at)})
            pure Answered

answerPost ::
    (Clock :> es, State Run :> es) => ApiPath -> Value -> Eff es RestResponse
answerPost path payload = do
    at <- now
    gate <- gets @Run (.gate)
    result <- case gate of
        Shut refusal opensAt | at < opensAt -> pure (refused at opensAt refusal)
        Shut _ _ -> modify @Run (\r -> r {gate = Open}) *> write at path payload
        Open -> write at path payload
    sleep latency
    pure result

answerList :: (Clock :> es, State Run :> es) => ApiPath -> Eff es ListResult
answerList path = do
    pr <- gets @Run (.pr)
    let result = case route pr.number path of
            Just Reviews -> Listed (slurped (map reviewJson pr.reviews))
            Just Comments -> Listed (slurped (map commentJson pr.comments))
            Nothing -> listFailed path "HTTP 404: Not Found"
    sleep latency
    pure result

-- | What 'Effects.Gh' hands back when gh exits 1 on a list.
listFailed :: ApiPath -> Text -> ListResult
listFailed path = ListFailed . ghError path

-- | gh's error as 'Effects.Gh' hands it back: the call, then gh's words.
ghError :: ApiPath -> Text -> Text
ghError (ApiPath path) why = "gh api " <> path <> ": " <> why

-- | What gh says when no HTTP response comes.
unreachable :: Text
unreachable = "error connecting to api.github.com"

write :: (State Run :> es) => UTCTime -> ApiPath -> Value -> Eff es RestResponse
write at path payload = do
    pr <- gets @Run (.pr)
    let (reply, after) = case route pr.number path of
            Just Reviews -> createReview payload pr
            Just Comments -> createFileComment payload pr
            Nothing -> (Reply 404 notFound, pr)
    modify @Run (\run -> run {pr = after})
    pure (response reply.status (unspent at) reply.json)

data Reply = Reply {status :: Natural, json :: Value}

data Endpoint = Reviews | Comments

-- | The endpoint of @repos/{owner}/{repo}/pulls/N/reviews@ or @.../comments@ for this pull request's N.
route :: PrNumber -> ApiPath -> Maybe Endpoint
route number (ApiPath path) = case Text.splitOn "/" path of
    ["repos", _, _, "pulls", n, endpoint]
        | n == prNumberText number -> case endpoint of
            "reviews" -> Just Reviews
            "comments" -> Just Comments
            _ -> Nothing
    _ -> Nothing

-- * Create a review

data ReviewRequest = ReviewRequest
    { commitId :: Text
    , state :: ReviewState
    , body :: Text
    , drafts :: [Draft]
    }

-- | A line comment of a review being created; @start@ is set for a range.
data Draft = Draft
    { path :: Text
    , start :: Maybe (Natural, Side)
    , end :: (Natural, Side)
    , body :: Text
    }

data Side = LeftSide | RightSide
    deriving stock (Eq)

createReview :: Value -> PullRequest -> (Reply, PullRequest)
createReview payload pr = case parseEither reviewRequest payload of
    Left why -> (unprocessable [Text.pack why], pr)
    Right request -> case mapMaybe (unresolved pr.diff) request.drafts of
        bad@(_ : _) -> (unprocessable [Text.intercalate " and " bad], pr)
        []
            | request.state == Commented && null request.drafts && Text.null request.body ->
                (unprocessable [""], pr)
            | otherwise ->
                let review =
                        Review (nextId reviewIds) botLogin request.commitId request.body request.state
                    reviewIds = map (\r -> r.id) pr.reviews
                    created =
                        zipWith
                            (comment review)
                            [nextId (map (\c -> c.id) pr.comments) ..]
                            request.drafts
                 in ( Reply 200 (reviewJson review)
                    , pr {reviews = pr.reviews <> [review], comments = pr.comments <> created}
                    )
  where
    comment review commentId draft =
        Comment
            { id = commentId
            , reviewId = review.id
            , author = botLogin
            , commitId = review.commitId
            , originalCommitId = review.commitId
            , path = draft.path
            , body = draft.body
            , anchor = case draft.start of
                Just (from, _) -> OnLines from (fst draft.end)
                Nothing -> OnLine (fst draft.end)
            }

-- | Why GitHub cannot place this comment, in its words, or 'Nothing' when it can.
unresolved :: Map Text [Hunk] -> Draft -> Maybe Text
unresolved diff draft = case Map.lookup draft.path diff of
    Nothing -> Just "Path could not be resolved"
    Just hunks
        | any spans hunks -> Nothing
        | otherwise -> Just "Line could not be resolved"
  where
    -- Both ends of a range must sit in one hunk, in order.
    spans hunk = all (inside hunk) ends && ordered
    ends = maybe [] pure draft.start <> [draft.end]
    inside hunk (line, side) = side == RightSide && hunk.from <= line && line <= hunk.to
    ordered = maybe True (\(from, _) -> from <= fst draft.end) draft.start

reviewRequest :: Value -> Parser ReviewRequest
reviewRequest = withObject "review" $ \o -> do
    commitId <- o .: "commit_id"
    state <- o .:? "event" >>= maybe (pure Pending) eventOf
    body <- o .:? "body" .!= ""
    drafts <- o .:? "comments" .!= [] >>= traverse draftOf
    pure ReviewRequest {commitId, state, body, drafts}
  where
    eventOf :: Text -> Parser ReviewState
    eventOf = \case
        "COMMENT" -> pure Commented
        "APPROVE" -> pure Approved
        "REQUEST_CHANGES" -> pure ChangesRequested
        other -> fail ("unknown event " <> Text.unpack other)

draftOf :: Value -> Parser Draft
draftOf = withObject "comment" $ \o -> do
    onlyKeys
        "DraftPullRequestReviewComment"
        ["path", "line", "side", "start_line", "start_side", "body"]
        o
    side <- o .:? "side" >>= maybe (pure RightSide) sideOf
    -- An omitted start_side reads back as the side.
    startSide <- o .:? "start_side" >>= maybe (pure side) sideOf
    startLine <- o .:? "start_line"
    line <- o .: "line"
    path <- o .: "path"
    body <- o .: "body"
    pure Draft {path, start = (,startSide) <$> startLine, end = (line, side), body}
  where
    sideOf :: Text -> Parser Side
    sideOf = \case
        "RIGHT" -> pure RightSide
        "LEFT" -> pure LeftSide
        other -> fail ("unknown side " <> Text.unpack other)

-- * Create a file-level comment

data FileComment = FileComment {commitId :: Text, path :: Text, body :: Text}

createFileComment :: Value -> PullRequest -> (Reply, PullRequest)
createFileComment payload pr = case parseEither fileComment payload of
    Left why -> (unprocessable [Text.pack why], pr)
    Right request
        | Map.member request.path pr.diff ->
            let review =
                    Review
                        (nextId (map (\r -> r.id) pr.reviews))
                        botLogin
                        request.commitId
                        ""
                        Commented
                created =
                    Comment
                        { id = nextId (map (\c -> c.id) pr.comments)
                        , reviewId = review.id
                        , author = botLogin
                        , commitId = request.commitId
                        , originalCommitId = request.commitId
                        , path = request.path
                        , body = request.body
                        , anchor = OnFile
                        }
             in ( Reply 201 (commentJson created)
                , pr {reviews = pr.reviews <> [review], comments = pr.comments <> [created]}
                )
        | otherwise ->
            (validationFailed "pull_request_review_thread.path" "could not be resolved", pr)

fileComment :: Value -> Parser FileComment
fileComment = withObject "file comment" $ \o -> do
    onlyKeys
        "the fake's file-level comment"
        ["commit_id", "path", "body", "subject_type"]
        o
    subject <- o .: "subject_type"
    unless
        (subject == ("file" :: Text))
        (fail "the fake models file-level comments only")
    FileComment <$> o .: "commit_id" <*> o .: "path" <*> o .: "body"

-- | Fails on a key outside these, as GitHub refuses a field a type does not define.
onlyKeys :: String -> [Text] -> Object -> Parser ()
onlyKeys typeName known o = case filter (`notElem` known) (map Key.toText (KeyMap.keys o)) of
    [] -> pure ()
    extra ->
        fail
            ( Text.unpack (Text.intercalate ", " extra)
                <> ": Field is not defined on "
                <> typeName
            )

nextId :: [Natural] -> Natural
nextId = (+ 1) . maximum . (0 :)

-- * Responses

response :: Natural -> [(Text, Text)] -> Value -> RestResponse
response code fields json = RestResponse (statusOf code) (headers fields) (LBS.toStrict (encode json))

-- | The fake answers only with literal statuses, all valid.
statusOf :: Natural -> HttpStatus
statusOf code =
    fromMaybe (error ("not an HTTP status: " <> show code)) (parseHttpStatus code)

-- | What a list prints: every item, in pages of 100, an empty list one empty page.
slurped :: [Value] -> ByteString
slurped items = LBS.toStrict (encode (pages items))
  where
    pages [] = [[]]
    pages xs = unfoldr (\rest -> if null rest then Nothing else Just (splitAt 100 rest)) xs

-- | A throttled POST's refusal at this instant, the gate shut until the other.
refused :: UTCTime -> UTCTime -> Refusal -> RestResponse
refused at opensAt = \case
    RetryAfterSeconds limited ->
        response (limitedStatus limited) (retryAfter (tshow secondsLeft)) secondaryLimit
    RetryAfterDate limited ->
        response
            (limitedStatus limited)
            (retryAfter (httpDate (posixSecondsToUTCTime (fromInteger (epoch opensAt)))))
            secondaryLimit
    RateLimitReset limited ->
        response (limitedStatus limited) (rateLimit "0" (epoch opensAt)) primaryLimit
    SecondaryLimit limited -> response (limitedStatus limited) (unspent at) secondaryLimit
    TooQuickly ->
        response
            422
            (unspent at)
            ( validationFailedJson
                "pull_request_review_thread.base"
                "was submitted too quickly"
            )
  where
    secondsLeft = ceiling (diffUTCTime opensAt at) :: Integer
    retryAfter value = ("retry-after", value) : unspent at

limitedStatus :: Limited -> Natural
limitedStatus = \case
    Forbidden -> 403
    TooManyRequests -> 429

-- | The primary rate limit's fields, which GitHub sends on every response: what remains, and when it resets.
rateLimit :: Text -> Integer -> [(Text, Text)]
rateLimit remaining reset =
    [ ("x-ratelimit-limit", "5000")
    , ("x-ratelimit-remaining", remaining)
    , ("x-ratelimit-reset", tshow reset)
    , ("x-ratelimit-resource", "core")
    ]

-- | The primary limit with budget left, resetting in an hour.
unspent :: UTCTime -> [(Text, Text)]
unspent at = rateLimit "4999" (epoch (addUTCTime 3600 at))

-- | The epoch second at or after this instant.
epoch :: UTCTime -> Integer
epoch = ceiling . utcTimeToPOSIXSeconds

-- | RFC 9110 s5.6.7's preferred form, IMF-fixdate.
httpDate :: UTCTime -> Text
httpDate = Text.pack . formatTime defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT"

-- | The review endpoint's 422: its errors are strings.
unprocessable :: [Text] -> Reply
unprocessable errors =
    Reply
        422
        ( object
            [ "message" .= ("Unprocessable Entity" :: Text)
            , "errors" .= errors
            , "status" .= ("422" :: Text)
            ]
        )

-- | The comment endpoint's 422: its errors are objects.
validationFailed :: Text -> Text -> Reply
validationFailed field message = Reply 422 (validationFailedJson field message)

validationFailedJson :: Text -> Text -> Value
validationFailedJson field message =
    object
        [ "message" .= ("Validation Failed" :: Text)
        , "errors"
            .= [ object
                    [ "resource" .= ("PullRequestReviewComment" :: Text)
                    , "code" .= ("invalid" :: Text)
                    , "field" .= field
                    , "message" .= message
                    ]
               ]
        , "status" .= ("422" :: Text)
        ]

primaryLimit :: Value
primaryLimit =
    object
        [ "message" .= ("API rate limit exceeded for installation." :: Text)
        , "status" .= ("403" :: Text)
        ]

secondaryLimit :: Value
secondaryLimit =
    object
        [ "message"
            .= ( "You have exceeded a secondary rate limit. Please wait a few minutes before you try again." ::
                    Text
               )
        ]

notFound :: Value
notFound = object ["message" .= ("Not Found" :: Text), "status" .= ("404" :: Text)]

badGateway :: Value
badGateway = object ["message" .= ("Server Error" :: Text)]

-- * As GitHub lists them

reviewJson :: Review -> Value
reviewJson review =
    object
        [ "id" .= review.id
        , "user" .= user review.author
        , "body" .= review.body
        , "state" .= stateText review.state
        , "commit_id" .= review.commitId
        ]

commentJson :: Comment -> Value
commentJson c =
    object
        [ "id" .= c.id
        , "pull_request_review_id" .= c.reviewId
        , "user" .= user c.author
        , "body" .= c.body
        , "commit_id" .= c.commitId
        , "original_commit_id" .= c.originalCommitId
        , "path" .= c.path
        , "side" .= ("RIGHT" :: Text)
        , "subject_type" .= subject
        , "line" .= line
        , "start_line" .= start
        , "start_side" .= (("RIGHT" :: Text) <$ start)
        ]
  where
    (subject, line, start) = case c.anchor of
        OnLine end -> ("line" :: Text, end, Nothing)
        OnLines from end -> ("line", end, Just from)
        -- GitHub reads a file-level comment back on line 1.
        OnFile -> ("file", 1, Nothing)

user :: Login -> Value
user (Login login) = object ["login" .= login]

stateText :: ReviewState -> Text
stateText = \case
    Commented -> "COMMENTED"
    Approved -> "APPROVED"
    ChangesRequested -> "CHANGES_REQUESTED"
    Pending -> "PENDING"
