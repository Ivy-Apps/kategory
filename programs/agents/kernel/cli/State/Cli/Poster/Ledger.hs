{- | What the poster already posted on a pull request, read back from
GitHub's lists, and what of a plan is still to post. Pure: the shell lists,
this decides.

Only the bot's own posts on the reviewed head count, so a marker that
another author or another commit carries never hides a part. Dedupe by
marker relies on the workflow's per-PR post concurrency group: two posters
on one PR at once would both see the same part missing.
-}
module State.Cli.Poster.Ledger (
    PrNumber,
    parsePrNumber,
    prNumberText,
    Login (..),
    botLogin,
    Posted (..),
    Observed (..),
    partsCap,
    CappedPlan,
    cappedPlan,
    cappedNotPosted,
    NotPosted (..),
    capPlan,
    notPostedLine,
    PartWork (..),
    Review (..),
    missing,
    posted,
    postedRounds,
) where

import Data.Foldable (toList)
import Data.Functor qualified as Functor
import Data.List (genericLength, nub)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Traversable (mapAccumL)
import Numeric.Natural (Natural)
import State.Review.Finding (
    Marker (..),
    PartComments (..),
    Progress (..),
    Round,
    parseMarker,
    partNumber,
    partTotal,
 )
import State.Review.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPlan (..),
    bodyText,
    commentsPerReview,
    partFileLevel,
    partInline,
    partMarkers,
    partSummary,
    topUp,
    trimFileLevel,
    withLine,
 )
import State.Show (counted, parsePositive, tshow)
import State.Step.Artifact (Sha)

-- | A pull request's number in its repository, from 1.
newtype PrNumber = PrNumber Natural
    deriving stock (Eq, Show)

parsePrNumber :: Text -> Maybe PrNumber
parsePrNumber = fmap PrNumber . parsePositive

prNumberText :: PrNumber -> Text
prNumberText (PrNumber number) = tshow number

-- | A GitHub account's login, as the REST API spells it.
newtype Login = Login Text
    deriving stock (Eq, Show)

{- | The account a workflow's @GITHUB_TOKEN@ posts as. The REST API names it
with the @[bot]@ suffix; GraphQL drops it.
-}
botLogin :: Login
botLogin = Login "github-actions[bot]"

-- | A review or a review comment on the pull request, as GitHub lists it.
data Posted = Posted {author :: Login, commitId :: Sha, body :: Text}
    deriving stock (Eq, Show)

{- | Everything listed on the pull request: its reviews and its review
comments, a file-level comment among them.
-}
data Observed = Observed {reviews :: [Posted], comments :: [Posted]}
    deriving stock (Eq, Show)

-- | The most parts one plan posts: each is a review and a notification.
partsCap :: Int
partsCap = 10

{- | A plan cut to the poster's caps, and what the cut kept off the pull
request. It posts on the head it reviewed, even when the pull request's head
moved since: a push never voids a review. Built by 'capPlan' alone.
-}
data CappedPlan = CappedPlan PostPlan NotPosted
    deriving stock (Eq, Show)

cappedPlan :: CappedPlan -> PostPlan
cappedPlan (CappedPlan plan _) = plan

cappedNotPosted :: CappedPlan -> NotPosted
cappedNotPosted (CappedPlan _ notPosted) = notPosted

-- | What the caps kept off the pull request: parts past 'partsCap', and comments no part had room for.
data NotPosted = NotPosted {droppedParts :: Int, droppedComments :: Int}
    deriving stock (Eq, Show)

{- | The plan within 'partsCap' parts and 'commentsPerReview' file-level
comments a part, each its own notification, which the decoder does not cap.
It degrades, never refuses: it keeps the first parts, the most needed, and
moves the comments of a part it cuts, and a part's file-level comments past
its cap, in order into the kept parts with room, as inline comments outrank
summary text. The parts keep their summaries whole; what finds no room is
counted in 'notPosted'.
-}
capPlan :: PostPlan -> CappedPlan
capPlan plan =
    CappedPlan
        plan {parts = filled}
        NotPosted
            { droppedParts = length cut
            , droppedComments = length inlineLeft + length fileLeft
            }
  where
    first :| rest = plan.parts
    (more, cut) = splitAt (partsCap - 1) rest
    (trimmed, over) = Functor.unzip (trimFileLevel <$> first :| more)
    homeless = (concatMap partInline cut, concat over <> concatMap partFileLevel cut)
    ((inlineLeft, fileLeft), filled) = mapAccumL topUp homeless trimmed

-- | The line part 1's summary gains when the caps kept something off the pull request.
notPostedLine :: NotPosted -> Maybe Text
notPostedLine = \case
    NotPosted {droppedParts = 0, droppedComments = 0} -> Nothing
    NotPosted {droppedParts, droppedComments} ->
        Just
            ( "**Not posted:** "
                <> counted droppedParts "more part" "more parts"
                <> " and "
                <> counted droppedComments "comment" "comments"
                <> " of this review, over the poster's caps of "
                <> tshow partsCap
                <> " parts and "
                <> tshow commentsPerReview
                <> " comments of a kind a part."
            )

{- | One part still to post: its marker, whether its review is on the pull
request, and those of its comments not on it yet.
-}
data PartWork = PartWork
    { marker :: Marker
    , review :: Review
    , fileLevel :: [PartFile]
    , inline :: [PartInline]
    }
    deriving stock (Eq, Show)

-- | A part's review: still to post, with its summary as it posts, or posted.
data Review = Unreviewed Body | Reviewed
    deriving stock (Eq, Show)

{- | The parts still to post, first to last. A part's review, its marker
last, is its first write; its comments follow. A part is done when a review
ends with its marker and every comment is listed. A comment is listed when a
review or a comment ends with its marker: a refused file-level comment is
posted as a review of its own. A comment with no marker cannot be found
again: it counts as posted once its part's review is.
-}
missing :: CappedPlan -> Observed -> [PartWork]
missing capped observed =
    [ work
    | (marker, part) <- toList (partMarkers plan)
    , let work = partWork marker part
    , work.review /= Reviewed || not (null work.fileLevel && null work.inline)
    ]
  where
    plan = cappedPlan capped
    reviewMarkers = ours plan.headSha observed.reviews
    anyMarkers = reviewMarkers <> ours plan.headSha observed.comments
    partWork marker part =
        let reviewed = marker `elem` reviewMarkers
            unposted body =
                maybe (not reviewed) (`notElem` anyMarkers) (parseMarker (bodyText body))
         in PartWork
                { marker
                , review = if reviewed then Reviewed else Unreviewed (summaryOf marker part)
                , fileLevel = filter (\comment -> unposted comment.body) (partFileLevel part)
                , inline = filter (\comment -> unposted comment.body) (partInline part)
                }
    summaryOf marker part = case notPostedLine (cappedNotPosted capped) of
        Just line | marker == firstMarker -> withLine (partSummary part) line
        _ -> partSummary part
    firstMarker = fst (NonEmpty.head (partMarkers plan))

{- | Whether one round's complete review of @sha@ is on the pull request:
for some round and part count n, a review for each part 1..n, and as many
of the round's finding markers as those parts' markers count. A review of a
round still in progress, a part of n missing, or a comment of a part not
listed yet, is not posted.

The parts' counts sum against the round's distinct finding markers on
@sha@, as a finding marker names no part. So a comment an earlier stage of
the same round posted on @sha@ for a finding this review dropped can stand
in for one of this review not listed: a rare miss, as it needs a post that
stopped short after such a stage, and a rerun of the post completes it.
-}
posted :: Sha -> Observed -> Bool
posted sha = not . null . postedRounds sha

-- | The rounds of which a complete review of @sha@ is on the pull request ('posted').
postedRounds :: Sha -> Observed -> [Round]
postedRounds sha observed =
    [round' | (round', _, total, _) <- parts, whole round' total]
  where
    parts =
        [ (round', partNumber index, partTotal index, comments)
        | PartMarker reviewed round' Complete index comments <- ours sha observed.reviews
        , reviewed == sha
        ]
    whole round' total = case traverse (countOf round' total) [1 .. total] of
        Just counts -> sum (map expected counts) <= findings round'
        Nothing -> False
    countOf round' total number =
        listToMaybe
            [ comments
            | (round'', number', total', comments) <- parts
            , (round'', number', total') == (round', number, total)
            ]
    expected = \case
        Uncounted -> 0
        Counted count -> count
    findings round' =
        genericLength
            ( nub
                [ fid
                | FindingMarker fid posted' _ <- ours sha (observed.reviews <> observed.comments)
                , posted' == round'
                ]
            )

-- | The markers the bot posted on @sha@.
ours :: Sha -> [Posted] -> [Marker]
ours sha posts =
    [ marker
    | post <- posts
    , post.author == botLogin
    , post.commitId == sha
    , Just marker <- [parseMarker post.body]
    ]
