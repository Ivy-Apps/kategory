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
    CapError (..),
    checkCaps,
    capErrorText,
    PartWork (..),
    missing,
    posted,
) where

import Control.Monad (unless)
import Data.Foldable (toList, traverse_)
import Data.Text (Text)
import Numeric.Natural (Natural)
import State.Review.Finding (
    Marker (..),
    PartIndex,
    Progress (..),
    parseMarker,
    partIndices,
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
 )
import State.Show (parsePositive, tshow)
import State.Step.Artifact (Sha, shaText)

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

{- | A plan within the poster's caps, for the head it is posted on. Built by
'checkCaps' alone.
-}
newtype CappedPlan = CappedPlan PostPlan
    deriving stock (Eq, Show)

cappedPlan :: CappedPlan -> PostPlan
cappedPlan (CappedPlan plan) = plan

-- | Why a plan is not posted at all.
data CapError
    = -- | The plan reviewed the first head, the poster was asked for the second.
      OtherHead Sha Sha
    | -- | More than 'partsCap' parts: their count.
      TooManyParts Int
    | -- | A part with more than 'commentsPerReview' file-level comments: their count.
      TooManyFileComments PartIndex Int
    deriving stock (Eq, Show)

{- | The plan, when it reviewed @sha@ and keeps within 'partsCap' parts and
'commentsPerReview' file-level comments a part. Each file-level comment is
its own review and notification, which the decoder does not cap.
-}
checkCaps :: Sha -> PostPlan -> Either CapError CappedPlan
checkCaps sha plan = do
    unless (plan.headSha == sha) (Left (OtherHead plan.headSha sha))
    let count = length plan.parts
    unless (count <= partsCap) (Left (TooManyParts count))
    traverse_ fileCap (partIndices plan.parts)
    pure (CappedPlan plan)
  where
    fileCap (index, part) =
        let count = length (partFileLevel part)
         in unless (count <= commentsPerReview) (Left (TooManyFileComments index count))

capErrorText :: CapError -> Text
capErrorText = \case
    OtherHead planned asked ->
        "the plan reviewed " <> shaText planned <> ", not " <> shaText asked
    TooManyParts count ->
        "the plan has " <> tshow count <> " parts, over the cap of " <> tshow partsCap
    TooManyFileComments index count ->
        "part "
            <> tshow (partNumber index)
            <> " has "
            <> tshow count
            <> " file-level comments, over the cap of "
            <> tshow commentsPerReview

{- | One part still to post: its marker, its summary, and those of its
comments not on the pull request yet.
-}
data PartWork = PartWork
    { marker :: Marker
    , summary :: Body
    , fileLevel :: [PartFile]
    , inline :: [PartInline]
    }
    deriving stock (Eq, Show)

{- | The parts still to post, first to last. A part is done when a review
ends with its marker, the poster's last write for that part. Of a part not
done, a comment is still to post unless a review or a comment ends with its
marker: a refused file-level comment is posted as a review of its own. A
comment with no marker cannot be found again, so it stays to post until its
part is done.
-}
missing :: CappedPlan -> Observed -> [PartWork]
missing (CappedPlan plan) observed =
    [ PartWork
        { marker
        , summary = partSummary part
        , fileLevel = filter (\comment -> unposted comment.body) (partFileLevel part)
        , inline = filter (\comment -> unposted comment.body) (partInline part)
        }
    | (marker, part) <- toList (partMarkers plan)
    , marker `notElem` reviewMarkers
    ]
  where
    reviewMarkers = ours plan.headSha observed.reviews
    anyMarkers = reviewMarkers <> ours plan.headSha observed.comments
    unposted body = maybe True (`notElem` anyMarkers) (parseMarker (bodyText body))

{- | Whether one round's complete review of @sha@ is on the pull request:
for some round and part count n, a review for each part 1..n. A review of a
round still in progress, or a part of n missing, is not posted.
-}
posted :: Sha -> Observed -> Bool
posted sha observed = any covered parts
  where
    parts =
        [ (round', partNumber index, partTotal index)
        | PartMarker reviewed round' Complete index <- ours sha observed.reviews
        , reviewed == sha
        ]
    covered (round', _, total) = all (\number -> (round', number, total) `elem` parts) [1 .. total]

-- | The markers the bot posted on @sha@.
ours :: Sha -> [Posted] -> [Marker]
ours sha posts =
    [ marker
    | post <- posts
    , post.author == botLogin
    , post.commitId == sha
    , Just marker <- [parseMarker post.body]
    ]
