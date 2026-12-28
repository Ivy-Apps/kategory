{- | What the poster does next, from the plan, what GitHub listed and what
its last write got. Pure: each 'Action' but the last two holds what follows
once the shell has run it, so the shell is a loop that lists, writes and
sleeps, and every choice is made here.

A part is posted in this order: one review of its summary, its line
comments and its marker, then its file-level comments one by one. So the
poster's first write is the verdict with the findings on lines, which an
author reads first. A write GitHub cannot place ("could not be resolved") is
split: the review posts its summary alone, then its line comments go in two
bodiless reviews of half each, until one comment alone is refused; that one
becomes a file-level comment, and a refused file-level comment a review of
its own. No finding is dropped.
-}
module Processes.Poster.Workflows.Step (
    Action (..),
    Stopped (..),
    post,
) where

import Control.Monad (guard)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Facts.Review.Data.Stored.Finding (Marker, renderMarker)
import Facts.Review.Logic.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPlan (..),
    bodyText,
    withLine,
 )
import Processes.Poster.Logic.Ledger (
    CappedPlan,
    Observed (..),
    PartWork (..),
    Review (..),
    cappedPlan,
    missing,
    postedRounds,
 )
import Processes.Poster.Logic.Wait (
    Deadline,
    Failures,
    Reason,
    Wait (..),
    failedAgain,
    next,
    oneFailure,
 )
import Processes.Poster.Workflows.GitHub (Write (..))
import Shared.Backoff (Fraction)
import Shared.Github.Answer (Hint (NoHint), NotDone (..), classify, says)
import Shared.Github.Rest (RestResponse (..), RestResult)
import Shared.Show (counted)
import Shared.Stored.HttpStatus (HttpStatus (statusCode))

-- | The poster's next move. Each continuation takes the time its result came.
data Action
    = {- | List the pull request's reviews and review comments: what it shows,
      or why GitHub did not list them. The continuation also takes randomness
      for a backoff.
      -}
      List (UTCTime -> Fraction -> Either Text Observed -> Action)
    | -- | Make this write; the continuation also takes randomness for a backoff.
      Write Write (UTCTime -> Fraction -> RestResult -> Action)
    | Sleep NominalDiffTime (UTCTime -> Action)
    | -- | Everything is on the pull request.
      Done
    | -- | Stopped short: the last tries that say what is not posted are made.
      GaveUp Stopped

-- | Why the poster stopped short.
data Stopped
    = -- | A write was throttled or unanswered for too long.
      WaitedOut Reason
    | -- | A list failed until its tries or the deadline ran out: why the last one failed.
      Unlisted Text Reason
    | -- | A write was refused for good: GitHub's answer.
      Refused RestResponse
    deriving stock (Eq, Show)

{- | The least time between two writes: GitHub's secondary limits punish
bursts of content creation, and three seconds is octokit's pacing for it.
-}
writeGap :: NominalDiffTime
writeGap = 3

{- | Post the plan: list, and stop at once when another round's complete
review of the head is already posted; else write what is missing, part by
part.
-}
post :: Deadline -> CappedPlan -> Action
post deadline plan = listing poster (remaining plan unseen []) $ \at observed ->
    if any (/= reviewed.round) (postedRounds reviewed.headSha observed)
        then Done
        else proceed at poster (remaining plan observed [])
  where
    reviewed = cappedPlan plan
    poster = Poster {deadline, plan, lastWrite = Nothing, failures = Nothing}
    -- With no list, nothing is known posted: a give-up's last try is part 1's.
    unseen = Observed {reviews = [], comments = []}

{- | List, then carry on from what it shows. A failed list is tried again on
a write's backoff and deadline. gh shows no headers for a list, so a
throttled one waits the backoff, at least a minute, as GitHub asks when it
names no time. Past the tries or the deadline, give up on the parts known
before the list: a stop still makes its last tries.
-}
listing :: Poster -> [PartPlan] -> (UTCTime -> Observed -> Action) -> Action
listing poster known andThen = attempt Nothing
  where
    attempt failures = List $ \at share -> \case
        Right observed -> andThen at observed
        Left why ->
            let failed = maybe oneFailure failedAgain failures
             in case next poster.deadline at share failed NoHint of
                    Wait wait -> Sleep wait (const (attempt (Just failed)))
                    GiveUp reason -> giveUp at poster known (Unlisted why reason)

-- | What holds across the writes.
data Poster = Poster
    { deadline :: Deadline
    , plan :: CappedPlan
    , lastWrite :: Maybe UTCTime
    , failures :: Maybe Failures
    -- ^ Of the write being retried; nothing when its last try is not a failure.
    }

-- | One part still to post.
data PartPlan = PartPlan {marker :: Marker, next :: Next}

-- | What of a part is left.
data Next
    = -- | Its review, of this summary and these line comments, then these writes.
      Reviewing Body [PartInline] [Task]
    | -- | Its review is posted: these writes are left.
      Commenting (NonEmpty Task)

-- | A write after a part's review.
data Task
    = -- | A bodiless review of these line comments, a half split off.
      Lines (NonEmpty PartInline)
    | FileLevel PartFile
    | -- | A review of this body alone: a file-level comment GitHub refused.
      Own Body

{- | The parts a fresh list shows still missing, the current one keeping its
split writes less the comments now listed.
-}
remaining :: CappedPlan -> Observed -> [PartPlan] -> [PartPlan]
remaining plan observed = rebuild (missing plan observed)

rebuild :: [PartWork] -> [PartPlan] -> [PartPlan]
rebuild works old = case (works, old) of
    (work : later, part : _)
        | work.marker == part.marker -> toList (prune work part) <> mapMaybe fresh later
    _ -> mapMaybe fresh works

fresh :: PartWork -> Maybe PartPlan
fresh work =
    PartPlan work.marker <$> case work.review of
        Unreviewed summary -> Just (Reviewing summary work.inline files)
        Reviewed -> Commenting <$> nonEmpty (toList (Lines <$> nonEmpty work.inline) <> files)
  where
    files = map FileLevel work.fileLevel

{- | The part less its comments the list shows posted, or nothing when that
leaves none and its review is posted.
-}
prune :: PartWork -> PartPlan -> Maybe PartPlan
prune work part =
    PartPlan part.marker <$> case (work.review, part.next) of
        (Unreviewed _, Reviewing summary inline after) ->
            Just
                (Reviewing summary (filter (unposted . (.body)) inline) (mapMaybe task after))
        -- The review landed, its line comments with it.
        (Reviewed, Reviewing _ _ after) -> Commenting <$> nonEmpty (mapMaybe task after)
        -- Its review is written but not listed yet: GitHub's lists lag a write.
        (Unreviewed _, Commenting tasks) -> commenting tasks
        (Reviewed, Commenting tasks) -> commenting tasks
  where
    commenting tasks = Commenting <$> nonEmpty (mapMaybe task (toList tasks))
    task = \case
        Lines comments -> Lines <$> nonEmpty (NonEmpty.filter (unposted . (.body)) comments)
        FileLevel comment -> FileLevel comment <$ guard (unposted comment.body)
        Own body -> Own body <$ guard (unposted body)
    unposted body = body `elem` (map (.body) work.inline <> map (.body) work.fileLevel)

-- | The next write, paced, or done when no part is left.
proceed :: UTCTime -> Poster -> [PartPlan] -> Action
proceed at poster = \case
    [] -> Done
    part : rest -> paced at poster.lastWrite (Write (nextWrite part) (wrote poster part rest))

-- | The part's next write.
nextWrite :: PartPlan -> Write
nextWrite part = case part.next of
    Reviewing summary inline _ -> Review (bodyText summary <> "\n\n" <> renderMarker part.marker) inline
    Commenting (task :| _) -> case task of
        Lines comments -> BareReview comments
        FileLevel comment -> FileComment comment
        Own body -> Review (bodyText body) []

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
    Right _ -> proceed at settled (advance part rest)
    Left (RateLimited hint) -> retry hint (\woke again -> proceed woke again (part : rest)) stop
    -- It may have landed: list again before the next try, or before the last
    -- try of a review, which must not repeat a landed one. A list that shows
    -- it landed ends its tries: the next write starts afresh, or the poster
    -- is done.
    Left (Unknown hint) ->
        retry
            hint
            ( \_ again -> relist (\listedAt parts -> proceed listedAt (tries parts again) parts)
            )
            ( \why -> relist $ \listedAt -> \case
                [] -> Done
                parts -> giveUp listedAt written parts why
            )
    Left (Failed response)
        | unresolvable response
        , Just smaller <- split part ->
            proceed at settled (smaller : rest)
        | otherwise -> stop (Refused response)
  where
    written = poster {lastWrite = Just at}
    settled = written {failures = Nothing}
    retry hint andThen orElse =
        let failures = maybe oneFailure failedAgain poster.failures
         in case next poster.deadline at share failures hint of
                Wait wait -> Sleep wait (\woke -> andThen woke written {failures = Just failures})
                GiveUp reason -> orElse (WaitedOut reason)
    stop = giveUp at written (part : rest)
    -- The failures count one write's tries.
    tries parts again = case parts of
        upcoming : _ | nextWrite upcoming == nextWrite part -> again
        _ -> settled
    -- A list that never answers gives up on the parts as they stood: its
    -- last try may repeat a summary that landed, which beats posting none.
    relist andThen =
        listing written (part : rest) $ \listedAt observed ->
            andThen listedAt (remaining poster.plan observed (part : rest))

-- | The parts once the current part's next write is made.
advance :: PartPlan -> [PartPlan] -> [PartPlan]
advance part rest = maybe rest (\tasks -> part {next = Commenting tasks} : rest) (nonEmpty after)
  where
    after = case part.next of
        Reviewing _ _ tasks -> tasks
        Commenting (_ :| tasks) -> tasks

-- | Whether GitHub could not place a comment: its anchor is not in the diff.
unresolvable :: RestResponse -> Bool
unresolvable response =
    response.status.statusCode == 422 && says "could not be resolved" response

{- | The part with its next write split as GitHub could not place it, or
nothing when the write holds no anchor to split.
-}
split :: PartPlan -> Maybe PartPlan
split part =
    (\next' -> part {next = next'}) <$> case part.next of
        Reviewing summary inline after ->
            (\comments -> Reviewing summary [] (toList (bisect comments) <> after))
                <$> nonEmpty inline
        Commenting (task :| later) ->
            (\tasks -> Commenting (NonEmpty.appendList tasks later)) <$> splitTask task
  where
    splitTask = \case
        Lines comments -> Just (bisect comments)
        FileLevel comment -> Just (Own comment.body :| [])
        Own _ -> Nothing

-- | Two halves of the comments, or one comment alone as a file-level comment.
bisect :: NonEmpty PartInline -> NonEmpty Task
bisect comments = case halves comments of
    Right (front, back) -> Lines front :| [Lines back]
    Left comment -> FileLevel (PartFile {path = comment.path, body = comment.body}) :| []

-- | The first and the last half, in order, of two or more; else the one.
halves :: NonEmpty a -> Either a (NonEmpty a, NonEmpty a)
halves items@(first :| _) = case NonEmpty.splitAt (count - count `div` 2) items of
    (front : more, back : later) -> Right (front :| more, back :| later)
    -- One item: the back half is empty.
    _ -> Left first
  where
    count = length items

{- | Stop short. When the current part's review is not on the pull request,
first try it once more, with no marker so a rerun still posts the part: with
its line comments, and when GitHub refuses that, alone. Each try's summary
says what it leaves unposted. So the findings found so far are there,
inline first, whatever happened. When the part's review is on it, one review
of that line alone says what is left.
-}
giveUp :: UTCTime -> Poster -> [PartPlan] -> Stopped -> Action
giveUp at poster parts why = case parts of
    [] -> GaveUp why
    part : rest -> paced at poster.lastWrite $ case part.next of
        Commenting tasks -> Write (Review (stopped tasks) []) (lastTry why)
        Reviewing summary inline after ->
            let try' comments = Review (bodyText (withLine summary (left comments))) comments
                left comments =
                    stoppedLine
                        (length inline - length comments + sum (map taskComments after))
                        (length rest)
             in lastReview why try' inline
      where
        stopped tasks = stoppedLine (sum (fmap taskComments tasks)) (length rest)

-- | The last tries of a part's review, this one with the comments it is given.
lastReview :: Stopped -> ([PartInline] -> Write) -> [PartInline] -> Action
lastReview why try' = \case
    [] -> alone
    inline -> Write (try' inline) $ \wroteAt _ result ->
        let alonePaced = paced wroteAt (Just wroteAt) alone
         in case classify result of
                Right _ -> GaveUp why
                -- It may have landed: a second try could post the summary twice.
                Left (Unknown _) -> GaveUp why
                Left (RateLimited _) -> alonePaced
                Left (Failed _) -> alonePaced
  where
    alone = Write (try' []) (lastTry why)

-- | What follows a last try: it ends the post, whatever it got.
lastTry :: Stopped -> UTCTime -> Fraction -> RestResult -> Action
lastTry why _ _ _ = GaveUp why

-- | The comments a write after a review posts.
taskComments :: Task -> Int
taskComments = \case
    Lines comments -> length comments
    FileLevel _ -> 1
    Own _ -> 1

-- | The line a last try's summary ends with: what the poster could not post.
stoppedLine :: Int -> Int -> Text
stoppedLine comments parts =
    "**Posting stopped early:** "
        <> counted comments "comment" "comments"
        <> " of this part and "
        <> counted parts "later part" "later parts"
        <> " are not posted yet. A rerun of the post job posts them."
