module State.Cli.Poster.StepSpec (spec) where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import Doubles.Clock (runClockFake)
import Doubles.GitHubFake (
    Fault (..),
    Limited (..),
    PullRequest,
    Refusal (..),
    runGitHubFake,
 )
import Effectful (Eff, runPureEff, (:>))
import Effects.Backoff (fraction)
import Effects.Clock (Clock, now, sleep)
import Effects.Gh (Gh, restList, restPost)
import Hedgehog (annotateShow, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Cli.Poster.Fixtures (
    Place (..),
    aSha,
    bot,
    capped,
    deadline,
    fileAt,
    findingBody,
    genPlan,
    inlineAt,
    markerCounts,
    midnight,
    number,
    partMarker,
    partReviews,
    placed,
    placements,
    planOf,
    repo,
    start,
 )
import State.Cli.Poster.GitHub (
    Listing (..),
    Write (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
import State.Cli.Poster.Ledger (
    Observed (..),
    Posted,
 )
import State.Cli.Poster.Step (Action (..), Stopped (..), post)
import State.Cli.Poster.Wait (Class (..), Reason (..), classify)
import State.Cli.Rest (RestResponse (..), RestResult (..), headers)
import State.Cli.Rest qualified as Rest
import State.Review.Finding (oneLine, renderMarker)
import State.Review.Fixtures (known, line)
import State.Review.Post (PartInline, PostPlan (..), partInline)
import State.Run.Observation (parseHttpStatus)
import State.Show (tshow)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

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
        it "waits as long as a throttle asks, then posts" $ do
            let plan = planOf ([("a.hs", oneLine (line 2))], []) []
                run =
                    posting (Map.singleton 3 (Throttle (RetryAfterSeconds TooManyRequests) 30)) plan
            run.end `shouldBe` Finished
            [wait | Slept wait <- run.events] `shouldBe` [30]
            placed run.pr (findingBody 1) `shouldBe` Just Inline
        it "lists again after a server error before it writes again" $ do
            let plan = planOf ([("a.hs", oneLine (line 2))], []) []
                run = posting (Map.singleton 3 BadGateway) plan
            run.end `shouldBe` Finished
            map shape run.events `shouldBe` ["list", "write", "sleep", "list", "write"]
        it
            "gives up on a server wait over 15 minutes after a last try of part 1's review, inline first"
            $ do
                let plan = planOf ([("a.hs", oneLine (line 2))], []) []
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
            map shape (drop (length run.events - 3) run.events)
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
            "gives up after a last try of the current part's review, once part 1 is posted"
            $ do
                let plan = planOf ([], []) [([], [])]
                    part1 = partMarker plan 1
                    observed = Observed [bot ("Summary 1\n\n" <> renderMarker part1)] []
                case post deadline (capped plan) of
                    List continue -> case continue midnight observed of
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
                assert (and (zipWith gapKept (wrotes run) (drop 1 (wrotes run))))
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

-- * Running the step on the fake

data Event
    = Listed
    | Wrote {sent :: UTCTime, came :: UTCTime, write :: Write, result :: RestResult}
    | Slept NominalDiffTime
    deriving stock (Eq, Show)

data End = Finished | Stopped Stopped | ListFailed
    deriving stock (Eq, Show)

data Run = Run {events :: [Event], end :: End, pr :: PullRequest}

posting :: Map Natural Fault -> PostPlan -> Run
posting faults = posting' faults start

-- | Post the plan on this pull request, as the shell does, with these faults.
posting' :: Map Natural Fault -> PullRequest -> PostPlan -> Run
posting' faults before plan =
    let ((outcome, after), _) =
            runPureEff . runClockFake midnight . runGitHubFake faults before $
                drive (post deadline (capped plan))
     in case outcome of
            Right (events, end) -> Run {events, end, pr = after}
            Left crashed -> error (show crashed)

drive :: (Gh :> es, Clock :> es) => Action -> Eff es ([Event], End)
drive = \case
    List continue -> do
        reviews <- restList (reviewsPath repo number)
        comments <- restList (commentsPath repo number)
        at <- now
        case Observed <$> listedPosts ReviewList reviews <*> listedPosts CommentList comments of
            Just observed -> logged Listed (drive (continue at observed))
            Nothing -> pure ([Listed], ListFailed)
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

listedPosts :: Listing -> Rest.ListResult -> Maybe [Posted]
listedPosts listing = \case
    Rest.Listed pages -> Just (either error id (decodePosted listing pages))
    Rest.ListTimeout -> Nothing

-- * What the runs show

wrotes :: Run -> [Event]
wrotes run = [event | event@Wrote {} <- run.events]

writes :: Run -> [Write]
writes run = [event.write | event <- wrotes run]

writesWithLines :: Run -> Int
writesWithLines run = length [() | write <- writes run, carries write]
  where
    carries = \case
        Review _ comments -> not (null comments)
        BareReview _ -> True
        FileComment _ -> False

inlineCount :: PostPlan -> Int
inlineCount plan = sum (map (length . partInline) (toList plan.parts))

gapKept :: Event -> Event -> Bool
-- GitHub's pacing for content writes, as octokit spaces them.
gapKept before after = diffUTCTime after.sent before.came >= 3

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
        Unknown _ -> True
        _ -> False
    isWriteOrList = \case
        Slept _ -> False
        _ -> True

shape :: Event -> Text
shape = \case
    Listed -> "list"
    Wrote {} -> "write"
    Slept _ -> "sleep"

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
