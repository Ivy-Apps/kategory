{- | What the poster does next, from the plan, what GitHub listed and what
its last write got. Pure: each 'Action' but the last two holds what follows
once the shell has run it, so the shell is a loop that lists, writes and
sleeps, and every choice is made here.

A part is posted in this order: its file-level comments one by one, then
one review of its summary and its line comments, the part's marker last so
a part with its marker is whole. A write GitHub cannot place ("could not be
resolved") is split: the line comments into two bodiless reviews of half
each, until one comment alone is refused; that one becomes a file-level
comment, and a refused file-level comment a review of its own. No finding is
dropped. A part hit so shows its comments above its summary.
-}
module State.Cli.Poster.Step (
    Action (..),
    Stopped (..),
    post,
) where

import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Effects.Backoff (Fraction)
import State.Cli.Poster.GitHub (Write (..))
import State.Cli.Poster.Ledger (
    CappedPlan,
    Observed,
    PartWork (..),
    cappedPlan,
    missing,
    posted,
 )
import State.Cli.Poster.Wait (
    Class (..),
    Deadline,
    Failures,
    Reason,
    Wait (..),
    classify,
    failedAgain,
    next,
    oneFailure,
 )
import State.Cli.Rest (RestResult)
import State.Review.Finding (Marker, renderMarker)
import State.Review.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPlan (..),
    bodyText,
    partMarkers,
 )

-- | The poster's next move. Each continuation takes the time its result came.
data Action
    = -- | List the pull request's reviews and review comments.
      List (UTCTime -> Observed -> Action)
    | -- | Make this write; the continuation also takes randomness for a backoff.
      Write Write (UTCTime -> Fraction -> RestResult -> Action)
    | Sleep NominalDiffTime (UTCTime -> Action)
    | -- | Everything is on the pull request.
      Done
    | -- | Stopped short: the part-1 summary try, if any, is already made.
      GaveUp Stopped

-- | Why the poster stopped short.
data Stopped
    = -- | A write was throttled or unanswered for too long.
      WaitedOut Reason
    | -- | A write was refused for good: GitHub's answer.
      Refused RestResult
    deriving stock (Eq, Show)

{- | The least time between two writes: GitHub's secondary limits punish
bursts of content creation, and three seconds is octokit's pacing for it.
-}
writeGap :: NominalDiffTime
writeGap = 3

{- | Post the plan: list, and stop at once when one round's complete review is
already posted ('posted'); else write what is missing, part by part.
-}
post :: Deadline -> CappedPlan -> Action
post deadline plan = List $ \at observed ->
    if posted (cappedPlan plan).headSha observed
        then Done
        else listed at observed poster []
  where
    poster = Poster {deadline, plan, lastWrite = Nothing, failures = Nothing}

-- | What holds across the writes.
data Poster = Poster
    { deadline :: Deadline
    , plan :: CappedPlan
    , lastWrite :: Maybe UTCTime
    , failures :: Maybe Failures
    -- ^ Of the write being retried; nothing when its last try is not a failure.
    }

-- | One part still to post.
data PartPlan = PartPlan
    { marker :: Marker
    , summary :: Body
    , comments :: [Task]
    -- ^ The writes before the part's review, the next first.
    , inline :: [PartInline]
    -- ^ The line comments the part's review carries.
    }

-- | A write before a part's review.
data Task
    = -- | A bodiless review of these line comments, a half split off.
      Lines (NonEmpty PartInline)
    | FileLevel PartFile
    | -- | A review of this body alone: a file-level comment GitHub refused.
      Own Body

{- | Carry on from a fresh list: the parts still missing, the current one
keeping its split writes less the comments now listed.
-}
listed :: UTCTime -> Observed -> Poster -> [PartPlan] -> Action
listed at observed poster old = proceed at poster (rebuild (missing poster.plan observed) old)

rebuild :: [PartWork] -> [PartPlan] -> [PartPlan]
rebuild works old = case (works, old) of
    (work : later, part : _) | work.marker == part.marker -> prune work part : map fresh later
    _ -> map fresh works

fresh :: PartWork -> PartPlan
fresh work =
    PartPlan
        { marker = work.marker
        , summary = work.summary
        , comments = map FileLevel work.fileLevel
        , inline = work.inline
        }

-- | The part less its comments the list shows posted.
prune :: PartWork -> PartPlan -> PartPlan
prune work part =
    part
        { comments = mapMaybe task part.comments
        , inline = filter (unposted . (.body)) part.inline
        }
  where
    task = \case
        Lines comments -> Lines <$> nonEmpty (NonEmpty.filter (unposted . (.body)) comments)
        FileLevel comment -> FileLevel comment <$ guard (unposted comment.body)
        Own body -> Own body <$ guard (unposted body)
    unposted body = body `elem` (map (.body) work.inline <> map (.body) work.fileLevel)

-- | The next write, paced, or done when no part is left.
proceed :: UTCTime -> Poster -> [PartPlan] -> Action
proceed at poster = \case
    [] -> Done
    part : rest -> paced at poster.lastWrite (Write write (wrote poster part rest))
      where
        write = case part.comments of
            Lines comments : _ -> BareReview comments
            FileLevel comment : _ -> FileComment comment
            Own body : _ -> Review (bodyText body) []
            [] ->
                Review (bodyText part.summary <> "\n\n" <> renderMarker part.marker) part.inline

-- | The action, after a sleep that leaves 'writeGap' since the last write.
paced :: UTCTime -> Maybe UTCTime -> Action -> Action
paced at lastWrite action = case lastWrite of
    Just before
        | elapsed < writeGap -> Sleep (writeGap - elapsed) (const action)
      where
        elapsed = diffUTCTime at before
    _ -> action

-- | Carry on from what the current part's next write got.
wrote ::
    Poster -> PartPlan -> [PartPlan] -> UTCTime -> Fraction -> RestResult -> Action
wrote poster part rest at share result = case classify result of
    Ok _ -> proceed at settled (advance part rest)
    RateLimited hint -> retry hint proceed
    -- It may have landed: list again before the next try.
    Unknown hint ->
        retry
            hint
            ( \_ again parts -> List (\listedAt observed -> listed listedAt observed again parts)
            )
    Unresolvable -> case split part of
        Just smaller -> proceed at settled (smaller : rest)
        Nothing -> stop (Refused result)
    Failed _ -> stop (Refused result)
  where
    written = poster {lastWrite = Just at}
    settled = written {failures = Nothing}
    retry hint andThen =
        let failures = maybe oneFailure failedAgain poster.failures
         in case next poster.deadline at share failures hint of
                Wait wait ->
                    Sleep
                        wait
                        (\woke -> andThen woke written {failures = Just failures} (part : rest))
                GiveUp reason -> stop (WaitedOut reason)
    stop = giveUp at written (part : rest)

-- | The parts once the current part's next write is made.
advance :: PartPlan -> [PartPlan] -> [PartPlan]
advance part rest = case part.comments of
    _ : later -> part {comments = later} : rest
    [] -> rest

{- | The part with its next write split as GitHub could not place it, or
nothing when the write holds no anchor to split.
-}
split :: PartPlan -> Maybe PartPlan
split part = case part.comments of
    task : later -> (\tasks -> part {comments = tasks <> later}) <$> splitTask task
    [] ->
        (\comments -> part {comments = bisect comments, inline = []})
            <$> nonEmpty part.inline
  where
    splitTask = \case
        Lines comments -> Just (bisect comments)
        FileLevel comment -> Just [Own comment.body]
        Own _ -> Nothing

-- | Two halves of the comments, or one comment alone as a file-level comment.
bisect :: NonEmpty PartInline -> [Task]
bisect comments = case halves comments of
    Right (front, back) -> [Lines front, Lines back]
    Left comment -> [FileLevel (PartFile {path = comment.path, body = comment.body})]

-- | The first and the last half, in order, of two or more; else the one.
halves :: NonEmpty a -> Either a (NonEmpty a, NonEmpty a)
halves items@(first :| rest) = case NonEmpty.reverse items of
    only :| [] -> Left only
    final :| before ->
        Right
            ( first :| take (count - back - 1) rest
            , NonEmpty.reverse (final :| take (back - 1) before)
            )
  where
    count = length items
    back = count `div` 2

{- | Stop short. Before part 1's review is on the pull request, first try
once to post its summary alone, so a verdict is there whatever happened.
-}
giveUp :: UTCTime -> Poster -> [PartPlan] -> Stopped -> Action
giveUp at poster parts why = case parts of
    part : _
        | part.marker == firstMarker ->
            paced
                at
                poster.lastWrite
                (Write (Review (bodyText part.summary) []) (\_ _ _ -> GaveUp why))
    _ -> GaveUp why
  where
    firstMarker = fst (NonEmpty.head (partMarkers (cappedPlan poster.plan)))
