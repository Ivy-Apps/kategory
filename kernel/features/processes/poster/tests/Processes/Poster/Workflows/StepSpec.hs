module Processes.Poster.Workflows.StepSpec (spec) where

import Data.Bifunctor (first)
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Effectful (Eff, runPureEff, (:>))
import Facts.Review.Data.Stored.Finding (oneLine, renderMarker)
import Facts.Review.Logic.Post (
    PartInline (..),
    PostPlan (..),
    partInline,
 )
import Facts.Review.Testlib.Fixtures (known, line, round')
import Hedgehog (
    Gen,
    annotate,
    annotateShow,
    assert,
    cover,
    failure,
    forAll,
    (===),
 )
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Poster.Logic.Ledger (
    NotPosted (..),
    Observed (..),
    Posted,
    capPlan,
    cappedNotPosted,
    cappedPlan,
    partsCap,
 )
import Processes.Poster.Logic.Wait (
    Deadline (..),
    Reason (..),
 )
import Processes.Poster.Testlib.Fixtures (
    Place (..),
    aSha,
    bot,
    deadline,
    fileAt,
    findingBody,
    genCrowdedPlan,
    genPlan,
    inlineAt,
    markerCounts,
    midnight,
    notPostedCounts,
    number,
    onePart,
    partComments,
    partMarker,
    partReviews,
    placed,
    placements,
    planOf,
    repo,
    start,
    stoppedNotes,
 )
import Processes.Poster.Testlib.GithubFake (
    Fault (..),
    Limited (..),
    PullRequest,
    Refusal (..),
    runGitHubFake,
 )
import Processes.Poster.Workflows.GitHub (
    Listing (..),
    Write (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
import Processes.Poster.Workflows.Step (Action (..), Stopped (..), post)
import Shared.Backoff (fraction)
import Shared.Effects.Clock (Clock, now, sleep)
import Shared.Effects.Github (Gh, restList, restPost)
import Shared.Github.Answer (NotDone (Unknown), classify)
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Github.Rest qualified as Rest
import Shared.Stored.HttpStatus (parseHttpStatus)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Clock (runClockFake)
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = do
    describe "post" $ do
        it
            "posts the part's review with its line comments first, then its file-level comments"
            $ do
                let plan = planOf ([("a.hs", oneLine (line 2))], ["a.hs"]) []
                    run = posting Map.empty plan
                run.end `shouldBe` Finished
                writes run
                    `shouldBe` [ partReview plan 1 [inlineAt 1 "a.hs" (oneLine (line 2))]
                               , FileComment (fileAt 2 "a.hs")
                               ]
        it "keeps every other comment inline and posts the one off the diff file-level" $ do
            let plan =
                    planOf
                        (
                            [ ("a.hs", oneLine (line 2))
                            , ("a.hs", oneLine (line 12))
                            , ("b.hs", oneLine (line 3))
                            ]
                        , []
                        )
                        []
                run = posting Map.empty plan
            run.end `shouldBe` Finished
            map (placed run.pr . findingBody) [1, 2, 3]
                `shouldBe` [Just Inline, Just File, Just Inline]
        it "posts a comment on a path off the diff as a review of its own" $ do
            let plan = planOf ([("gone.hs", oneLine (line 1))], ["gone.hs"]) []
                run = posting Map.empty plan
            run.end `shouldBe` Finished
            map (placed run.pr . findingBody) [1, 2]
                `shouldBe` [Just OwnReview, Just OwnReview]
        it "lists and stops when the plan is already posted" $ do
            let plan = planOf ([("a.hs", oneLine (line 2))], []) [([], ["b.hs"])]
                again = posting' Map.empty (posting Map.empty plan).pr plan
            again.end `shouldBe` Finished
            again.events `shouldBe` [Listed]
        it
            "lists and posts nothing when a later round's complete review of the head is posted"
            $ do
                let later = (planOf ([], []) []) {round = round' 3}
                    plan = onePart
                    again = posting' Map.empty (posting Map.empty later).pr plan
                again.end `shouldBe` Finished
                again.events `shouldBe` [Listed]
        it "waits as long as a throttle asks, then posts" $ do
            let plan = onePart
                run =
                    posting (Map.singleton 3 (Throttle (RetryAfterSeconds TooManyRequests) 30)) plan
            run.end `shouldBe` Finished
            [wait | Slept wait <- run.events] `shouldBe` [30]
            placed run.pr (findingBody 1) `shouldBe` Just Inline
        it "lists again after a server error before it writes again" $ do
            let plan = onePart
                run = posting (Map.singleton 3 BadGateway) plan
            run.end `shouldBe` Finished
            map shape run.events `shouldBe` ["list", "write", "sleep", "list", "write"]
        it "lists again after a backoff when a list fails, then posts" $ do
            let plan = onePart
                run = posting (Map.singleton 1 BadGateway) plan
            run.end `shouldBe` Finished
            map shape run.events `shouldBe` ["unlisted", "sleep", "list", "write"]
            -- GitHub names no wait for a list: at least a minute, as it asks then.
            [wait | Slept wait <- run.events] `shouldSatisfy` all (>= 60)
            placed run.pr (findingBody 1) `shouldBe` Just Inline
        it "tries part 1's review, inline first, when no list answers in six tries" $ do
            let plan = onePart
                -- Each failed list is one request: its reviews.
                run = posting (Map.fromList [(n, BadGateway) | n <- [1 .. 6]]) plan
            case run.end of
                Stopped (Unlisted _ OutOfTries) -> pure ()
                other -> expectationFailure ("a stop after six lists, not " <> show other)
            writes run
                `shouldBe` [ Review
                                ("Summary 1\n\n" <> stoppedNote 0 0)
                                [inlineAt 1 "a.hs" (oneLine (line 2))]
                           ]
            placed run.pr (findingBody 1) `shouldBe` Just Inline
            stoppedNotes run.pr `shouldBe` [(0, 0)]
        it
            "gives up on a server wait over 15 minutes after a last try of part 1's review, inline first"
            $ do
                let plan = onePart
                    inline = [inlineAt 1 "a.hs" (oneLine (line 2))]
                    run =
                        posting
                            (Map.singleton 3 (Throttle (RetryAfterSeconds TooManyRequests) 1000))
                            plan
                run.end `shouldBe` Stopped (WaitedOut (ServerWaitTooLong 1000))
                -- Still throttled: the try with its line comments fails, then the summary alone.
                drop 1 (writes run)
                    `shouldBe` [ Review ("Summary 1\n\n" <> stoppedNote 0 0) inline
                               , Review ("Summary 1\n\n" <> stoppedNote 1 0) []
                               ]
        it "lists before part 1's summary try when its last write may have landed" $ do
            let plan = planOf ([], []) []
                -- Each try is a list's two requests, then the write: writes 3, 6, ...
                run = posting (Map.fromList [(n, BadGateway) | n <- [3, 6 .. 18]]) plan
            run.end `shouldBe` Stopped (WaitedOut OutOfTries)
            writes run
                `shouldBe` replicate 6 (partReview plan 1 [])
                    <> [Review ("Summary 1\n\n" <> stoppedNote 0 0) []]
            map shape (lastN 3 run.events)
                `shouldBe` ["list", "sleep", "write"]
        it "is done when the list after its last try shows that write landed" $ do
            let plan = planOf ([], []) []
                faults = Map.fromList ([(n, BadGateway) | n <- [3, 6 .. 15]] <> [(18, TimeOut)])
                run = posting faults plan
            run.end `shouldBe` Finished
            writes run `shouldBe` replicate 6 (partReview plan 1 [])
            markerCounts plan run.pr `shouldBe` [1]
        it
            "gives the next write all its tries once a list shows an unknown write landed"
            $ do
                let plan = planOf ([], ["a.hs"]) []
                    -- The review lands unanswered; the file comment fails on every try.
                    faults = Map.fromList ((3, TimeOut) : [(n, BadGateway) | n <- [6, 9 .. 24]])
                    run = posting faults plan
                run.end `shouldBe` Stopped (WaitedOut OutOfTries)
                length (filter (== FileComment (fileAt 1 "a.hs")) (writes run)) `shouldBe` 6
        it
            "gives up past its part's review with a review naming the comments and parts left"
            $ do
                let plan = planOf ([], ["a.hs"]) [([], [])]
                    -- Part 1's review lands; its file comment fails on every try.
                    faults = Map.fromList [(n, BadGateway) | n <- [4, 7 .. 19]]
                    run = posting faults plan
                run.end `shouldBe` Stopped (WaitedOut OutOfTries)
                lastN 1 (writes run)
                    `shouldBe` [Review (stoppedNote 1 1) []]
                stoppedNotes run.pr `shouldBe` [(1, 1)]
        it
            "posts the current part's summary with its line comments when the deadline nears"
            $ do
                let plan =
                        planOf ([("a.hs", oneLine (line 2))], []) [([("b.hs", oneLine (line 3))], [])]
                    -- Part 2's review fails once; a backoff of a minute ends past the deadline's margin.
                    run =
                        postingBy
                            (Deadline (addUTCTime 90 midnight))
                            (Map.singleton 4 BadGateway)
                            start
                            plan
                case run.end of
                    Stopped (WaitedOut (PastDeadline _)) -> pure ()
                    other -> expectationFailure ("a stop at the deadline, not " <> show other)
                map (placed run.pr . findingBody) [1, 2] `shouldBe` [Just Inline, Just Inline]
                stoppedNotes run.pr `shouldBe` [(0, 0)]
        it "keeps the line comments of a plan past the parts cap and says what it cut" $ do
            let plan =
                    planOf
                        ([("a.hs", oneLine (line 2))], [])
                        (replicate partsCap ([("b.hs", oneLine (line 3))], []))
                run = posting Map.empty plan
            run.end `shouldBe` Finished
            map (placed run.pr . findingBody) [1 .. fromIntegral partsCap + 1]
                `shouldBe` replicate (partsCap + 1) (Just Inline)
            notPostedCounts run.pr `shouldBe` [(1, 0)]
        it
            "gives up after a last try of the current part's review, once part 1 is posted"
            $ do
                let plan = planOf ([], []) [([], [])]
                    part1 = partMarker plan 1
                    observed = Observed [bot ("Summary 1\n\n" <> renderMarker part1)] []
                case post deadline (capPlan plan) of
                    List continue -> case continue midnight (fraction 0) (Right observed) of
                        Write write refuse -> do
                            write `shouldBe` partReview plan 2 []
                            case refuse midnight (fraction 0) (Responded notFound) of
                                Sleep _ andThen -> case andThen midnight of
                                    Write lastTry stopped -> do
                                        lastTry `shouldBe` Review ("Summary 2\n\n" <> stoppedNote 0 0) []
                                        case stopped midnight (fraction 0) (Responded notFound) of
                                            GaveUp why -> why `shouldBe` Refused notFound
                                            _ -> expectationFailure "a give-up"
                                    _ -> expectationFailure "a last try of part 2's review"
                                _ -> expectationFailure "a paced last try"
                        _ -> expectationFailure "a write of part 2"
                    _ -> expectationFailure "a list first"
        it "gives up on a 422 about anything but an anchor, splitting nothing" $
            case post deadline (capPlan onePart) of
                List continue -> case continue midnight (fraction 0) (Right (Observed [] [])) of
                    Write _ refuse -> case refuse midnight (fraction 0) (Responded invalid) of
                        Sleep _ andThen -> case andThen midnight of
                            Write lastTry _ ->
                                lastTry
                                    `shouldBe` Review
                                        ("Summary 1\n\n" <> stoppedNote 0 0)
                                        [inlineAt 1 "a.hs" (oneLine (line 2))]
                            _ -> expectationFailure "a last try of part 1's review"
                        _ -> expectationFailure "a paced last try"
                    _ -> expectationFailure "a write of part 1"
                _ -> expectationFailure "a list first"
        it
            "places every comment where GitHub can, each once, splitting at most 2k times"
            $ hedgehog
            $ do
                plan <- forAll genPlan
                let run = posting Map.empty plan
                annotateShow run.events
                run.end === Finished
                placements plan run.pr
                assert (writesWithLines run <= 2 * inlineCount plan)
                -- GitHub's pacing for content writes, as octokit spaces them.
                assert (all (>= 3) (writeGaps run))
        it "never writes again after an unknown result without listing first" $ hedgehog $ do
            plan <- forAll genPlan
            timeouts <-
                forAll (Gen.list (Range.linear 0 6) (Gen.integral (Range.linear 1 40)))
            let run = posting (Map.fromList [(n, TimeOut) | n <- timeouts]) plan
            annotateShow run.events
            assert (listsAfterUnknown run.events)
            assert (all (<= 1) (markerCounts plan run.pr))
            case run.end of
                Finished -> placements plan run.pr
                _ -> pure ()
        -- More runs than the default: a note lands on a run in about twelve.
        modifyMaxSuccess (const 300)
            . it
                "writes a summary review first and posts each comment or counts it in a not-posted line"
            $ hedgehog
            $ do
                plan <- forAll genCrowdedPlan
                faults <- forAll genFaults
                -- Minutes away, so a first backoff gives up, or hours.
                by <- forAll (Gen.element [90, 300, 36000])
                let run = postingBy (Deadline (addUTCTime by midnight)) faults start plan
                    kept = cappedPlan (capPlan plan)
                    cut = (cappedNotPosted (capPlan plan)).droppedComments
                    unposted = length (filter (isNothing . placed run.pr) (commentBodies plan))
                    laterComments parts =
                        sum (map (length . partComments) (lastN parts (toList kept.parts)))
                annotateShow run.events
                cover 5 "stopped with a note" $ case run.end of
                    Stopped _ -> not (null (stoppedNotes run.pr))
                    _ -> False
                cover 5 "finished with something cut" $
                    run.end == Finished && (cut > 0 || length plan.parts > partsCap)
                case writes run of
                    Review body _ : _ -> assert ("Summary 1\n\n" `Text.isPrefixOf` body)
                    _ -> annotate "the first write is not a summary review" *> failure
                case run.end of
                    Finished -> do
                        unposted === cut
                        notPostedCounts run.pr
                            === [ (length plan.parts - length kept.parts, cut)
                                | cut > 0 || length plan.parts > partsCap
                                ]
                    Stopped _ -> do
                        -- A stop's last write is a try of a note of what is left.
                        assert (lastIsNote run)
                        case stoppedNotes run.pr of
                            [(comments, parts)] -> assert (unposted <= cut + comments + laterComments parts)
                            -- No note landed: GitHub refused its every try.
                            [] -> assert (lastRefused run)
                            _ -> annotate "more than one note" *> failure

-- * Running the step on the fake

data Event
    = Listed
    | -- | A list GitHub failed or never answered.
      NotListed
    | Wrote {sent :: UTCTime, came :: UTCTime, write :: Write, result :: RestResult}
    | Slept NominalDiffTime
    deriving stock (Eq, Show)

data End = Finished | Stopped Stopped
    deriving stock (Eq, Show)

data Run = Run {events :: [Event], end :: End, pr :: PullRequest}

posting :: Map Natural Fault -> PostPlan -> Run
posting faults = posting' faults start

posting' :: Map Natural Fault -> PullRequest -> PostPlan -> Run
posting' = postingBy deadline

-- | Post the plan on this pull request by this deadline, as the shell does, with these faults.
postingBy :: Deadline -> Map Natural Fault -> PullRequest -> PostPlan -> Run
postingBy deadline' faults before plan =
    let ((outcome, after), _) =
            runPureEff . runClockFake midnight . runGitHubFake faults before $
                drive (post deadline' (capPlan plan))
     in case outcome of
            Right (events, end) -> Run {events, end, pr = after}
            Left crashed -> error (show crashed)

drive :: (Gh :> es, Clock :> es) => Action -> Eff es ([Event], End)
drive = \case
    List continue -> do
        -- As the shell lists: the comments only once the reviews listed.
        reviews <- listedPosts ReviewList <$> restList (reviewsPath repo number)
        listing <- case reviews of
            Left why -> pure (Left why)
            Right posts ->
                fmap (Observed posts) . listedPosts CommentList
                    <$> restList (commentsPath repo number)
        at <- now
        logged
            (either (const NotListed) (const Listed) listing)
            (drive (continue at (fraction 0) listing))
    Write write continue -> do
        sent <- now
        let (endpoint, payload) = request repo number aSha write
        result <- restPost endpoint payload
        came <- now
        logged
            Wrote {sent, came, write, result}
            (drive (continue came (fraction 0) result))
    Sleep wait continue -> do
        sleep wait
        at <- now
        logged (Slept wait) (drive (continue at))
    Done -> pure ([], Finished)
    GaveUp why -> pure ([], Stopped why)
  where
    logged event = fmap (first (event :))

listedPosts :: Listing -> Rest.ListResult -> Either Text [Posted]
listedPosts listing = \case
    Rest.Listed pages -> Right (either error id (decodePosted listing pages))
    Rest.ListTimeout -> Left "no list in time"
    Rest.ListFailed why -> Left why

-- * What the runs show

writes :: Run -> [Write]
writes run = [write | Wrote {write} <- run.events]

-- | From each write's answer to the next write.
writeGaps :: Run -> [NominalDiffTime]
writeGaps run =
    zipWith
        diffUTCTime
        (drop 1 [sent | Wrote {sent} <- run.events])
        [came | Wrote {came} <- run.events]

writesWithLines :: Run -> Int
writesWithLines = length . filter carries . writes
  where
    carries = \case
        Review _ comments -> not (null comments)
        BareReview _ -> True
        FileComment _ -> False

-- | Whether GitHub refused the run's last write.
lastRefused :: Run -> Bool
lastRefused run = any (isLeft . classify) (lastN 1 [result | Wrote {result} <- run.events])

-- | Whether the run's last write is a review naming what is not posted.
lastIsNote :: Run -> Bool
lastIsNote = any isNote . lastN 1 . writes
  where
    isNote = \case
        Review text _ -> "**Posting stopped early:** " `Text.isInfixOf` text
        BareReview _ -> False
        FileComment _ -> False

-- | Each comment's body in the plan, first to last.
commentBodies :: PostPlan -> [Text]
commentBodies plan = foldMap partComments plan.parts

lastN :: Int -> [a] -> [a]
lastN n items = drop (length items - n) items

inlineCount :: PostPlan -> Int
inlineCount plan = sum (map (length . partInline) (toList plan.parts))

-- | After a write whose result is unknown, a list comes before the next write.
listsAfterUnknown :: [Event] -> Bool
listsAfterUnknown = \case
    Wrote {result} : rest
        | unknown result -> case dropWhile (not . isWriteOrList) rest of
            Wrote {} : _ -> False
            _ -> listsAfterUnknown rest
    _ : rest -> listsAfterUnknown rest
    [] -> True
  where
    unknown result = case classify result of
        Left (Unknown _) -> True
        _ -> False
    isWriteOrList = \case
        Slept _ -> False
        _ -> True

shape :: Event -> Text
shape = \case
    Listed -> "list"
    NotListed -> "unlisted"
    Wrote {} -> "write"
    Slept _ -> "sleep"

{- | Faults on the first 50 requests: a few scattered, and at times a burst
on every request of a stretch, long enough to make the poster give up.
Throttles short and long, which a list passes, and at times a write or a
list that never answers.
-}
genFaults :: Gen (Map Natural Fault)
genFaults = do
    scattered <-
        Gen.list
            (Range.linear 0 6)
            ((,) <$> Gen.integral (Range.constant 1 30) <*> genFault)
    bursts <- Gen.list (Range.linear 0 2) $ do
        from <- Gen.integral (Range.constant 1 40)
        size <- Gen.integral (Range.constant 1 10)
        fault <- genFault
        pure [(n, fault) | n <- [from .. from + size - 1]]
    pure (Map.fromList (scattered <> concat bursts))
  where
    genFault =
        Gen.frequency
            [ (1, pure TimeOut)
            , (3, pure BadGateway)
            , (6, pure (Throttle TooQuickly 1))
            , (3, pure (Throttle (RetryAfterSeconds TooManyRequests) 30))
            , (1, pure (Throttle (RetryAfterSeconds TooManyRequests) 1000))
            ]

-- * Plans

partReview :: PostPlan -> Int -> [PartInline] -> Write
partReview plan n = Review (partReviews plan !! (n - 1))

-- | The line a last try's summary ends with, as the poster words it.
stoppedNote :: Int -> Int -> Text
stoppedNote comments parts =
    "**Posting stopped early:** "
        <> tshow comments
        <> (if comments == 1 then " comment" else " comments")
        <> " of this part and "
        <> tshow parts
        <> (if parts == 1 then " later part are" else " later parts are")
        <> " not posted yet. A rerun of the post job posts them."

notFound :: RestResponse
notFound =
    RestResponse
        (known (parseHttpStatus 404))
        (headers [])
        "{\"message\": \"Not Found\"}"

invalid :: RestResponse
invalid =
    RestResponse
        (known (parseHttpStatus 422))
        (headers [])
        "{\"message\": \"Validation Failed\"}"
