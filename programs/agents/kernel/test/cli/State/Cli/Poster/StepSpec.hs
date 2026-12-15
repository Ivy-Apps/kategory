-- | Its plans and what its runs show are shared with "State.Cli.Poster.ShellSpec".
module State.Cli.Poster.StepSpec (
    spec,
    Place (..),
    placed,
    placements,
    markerCounts,
    planOf,
    genPlan,
    findingBody,
    start,
    aSha,
    midnight,
) where

import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (
    NominalDiffTime,
    UTCTime (..),
    addUTCTime,
    diffUTCTime,
    fromGregorian,
 )
import Data.Traversable (mapAccumL)
import Doubles.Clock (runClockFake)
import Doubles.GitHubFake (
    Anchor (..),
    Comment (anchor, body),
    Fault (..),
    Hunk (..),
    Limited (..),
    PullRequest (..),
    Refusal (..),
    Review (body),
    pullRequest,
    runGitHubFake,
 )
import Effectful (Eff, runPureEff, (:>))
import Effects.Backoff (fraction)
import Effects.Clock (Clock, now, sleep)
import Effects.Gh (Gh, restList, restPost)
import Hedgehog (Gen, PropertyT, annotateShow, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Cli.Poster.GitHub (
    Write (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
import State.Cli.Poster.Ledger (
    CappedPlan,
    Observed (..),
    Posted (..),
    PrNumber,
    botLogin,
    checkCaps,
    parsePrNumber,
 )
import State.Cli.Poster.Step (Action (..), Stopped (..), post)
import State.Cli.Poster.Wait (Class (..), Deadline (..), Reason (..), classify)
import State.Cli.Rest (RestResponse (..), RestResult (..), headers)
import State.Review.Finding (
    Lines,
    Marker (..),
    Progress (..),
    lineNumber,
    linesEnd,
    oneLine,
    parseMarker,
    renderMarker,
    spanning,
 )
import State.Review.Fixtures (findingId, known, line, path, round')
import State.Review.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPlan (..),
    bodyText,
    parseBody,
    partFileLevel,
    partInline,
    partMarkers,
    postPart,
 )
import State.Run.Observation (parseHttpStatus)
import State.Show (tshow)
import State.Step.Artifact (Repo (..), Sha, parseSha)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "post" $ do
        it "posts file-level comments, then the part's review with its marker last" $ do
            let plan = planOf ([("a.hs", oneLine (line 2))], ["a.hs"]) []
                run = posting Map.empty plan
            run.end `shouldBe` Finished
            writes run
                `shouldBe` [ FileComment (fileAt 2 "a.hs")
                           , partReview plan 1 [inlineAt 1 "a.hs" (oneLine (line 2))]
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
        it "gives up on a server wait over 15 minutes after one try of part 1's summary" $ do
            let plan = planOf ([("a.hs", oneLine (line 2))], []) []
                run =
                    posting
                        (Map.singleton 3 (Throttle (RetryAfterSeconds TooManyRequests) 1000))
                        plan
            run.end `shouldBe` Stopped (WaitedOut (ServerWaitTooLong 1000))
            lastWrite run `shouldBe` Just (Review "Summary 1" [])
        it "gives up with no summary try once part 1 is on the pull request" $ do
            let plan = planOf ([], []) [([], [])]
                part1 = partMarker plan 1
                observed = Observed [ours ("Summary 1\n\n" <> renderMarker part1)] []
            case post deadline (capped plan) of
                List continue -> case continue midnight observed of
                    Write write refuse -> do
                        write `shouldBe` partReview plan 2 []
                        case refuse midnight (fraction 0) notFound of
                            GaveUp why -> why `shouldBe` Refused notFound
                            _ -> expectationFailure "a give-up"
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
        case Observed <$> listedPosts reviews <*> listedPosts comments of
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

listedPosts :: RestResult -> Maybe [Posted]
listedPosts = \case
    Responded response -> Just (either error id (decodePosted response.body))
    RestTimeout -> Nothing

-- * What the runs show

data Place = Inline | File | OwnReview
    deriving stock (Eq, Show)

-- | Where the comment with this body landed.
placed :: PullRequest -> Text -> Maybe Place
placed pr text = case [c.anchor | c <- pr.comments, c.body == text] of
    OnFile : _ -> Just File
    _ : _ -> Just Inline
    [] | any (\r -> r.body == text) pr.reviews -> Just OwnReview
    [] -> Nothing

-- | Each comment sits as close to its lines as the fake's diff lets it.
placements :: PostPlan -> PullRequest -> PropertyT IO ()
placements plan pr = do
    map (\(text, _) -> placed pr text) expected === map (Just . snd) expected
    markerCounts plan pr === map (const 1) (planMarkers plan)
  where
    expected =
        [ (bodyText c.body, if resolves c then Inline else fileOr c.path)
        | part <- toList plan.parts
        , c <- partInline part
        ]
            <> [ (bodyText c.body, fileOr c.path)
               | part <- toList plan.parts
               , c <- partFileLevel part
               ]
    fileOr p = if p == path "gone.hs" then OwnReview else File
    resolves c = c.path /= path "gone.hs" && lineNumber (linesEnd c.lines) <= 10

-- | How often each of the plan's markers ends a body on the pull request.
markerCounts :: PostPlan -> PullRequest -> [Int]
markerCounts plan pr =
    [ length (filter (== Just marker) (map parseMarker bodies))
    | marker <- planMarkers plan
    ]
  where
    bodies = map (\r -> r.body) pr.reviews <> map (\c -> c.body) pr.comments

planMarkers :: PostPlan -> [Marker]
planMarkers plan =
    map fst (toList (partMarkers plan))
        <> [ m
           | part <- toList plan.parts
           , text <-
                map (bodyText . (.body)) (partInline part)
                    <> map (bodyText . (.body)) (partFileLevel part)
           , Just m <- [parseMarker text]
           ]

wrotes :: Run -> [Event]
wrotes run = [event | event@Wrote {} <- run.events]

writes :: Run -> [Write]
writes run = [event.write | event <- wrotes run]

lastWrite :: Run -> Maybe Write
lastWrite run = case reverse (writes run) of
    final : _ -> Just final
    [] -> Nothing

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

-- | Parts of (line comments as path and lines, file-level comments as paths), numbered from 1.
type Shape = ([(Text, Lines)], [Text])

planOf :: Shape -> [Shape] -> PostPlan
planOf firstPart later =
    PostPlan
        { headSha = aSha
        , round = round' 2
        , progress = Complete
        , parts = snd (mapAccumL part (1, 1) (firstPart :| later))
        }
  where
    part (n, k) (anchors, files) =
        let inline = zipWith (\i (p, ls) -> inlineAt i p ls) [k ..] anchors
            next = k + fromIntegral (length anchors)
            fileLevel = zipWith fileAt [next ..] files
         in ( (n + 1, next + fromIntegral (length files))
            , known (postPart (body ("Summary " <> tshow (n :: Natural))) inline fileLevel)
            )

inlineAt :: Natural -> Text -> Lines -> PartInline
inlineAt k p ls = PartInline (path p) ls (body (findingBody k))

fileAt :: Natural -> Text -> PartFile
fileAt k p = PartFile (path p) (body (findingBody k))

-- | Finding k's comment, ending with its marker.
findingBody :: Natural -> Text
findingBody k =
    "Finding "
        <> tshow k
        <> ".\n\n"
        <> renderMarker (FindingMarker (findingId ("2.blockers." <> tshow k)) (round' 2))

partReview :: PostPlan -> Int -> [PartInline] -> Write
partReview plan n = Review ("Summary " <> tshow n <> "\n\n" <> renderMarker (partMarker plan n))

-- | Part n's marker, from 1.
partMarker :: PostPlan -> Int -> Marker
partMarker plan n = case drop (n - 1) (toList (partMarkers plan)) of
    (marker, _) : _ -> marker
    [] -> error ("no part " <> show n)

genPlan :: Gen PostPlan
genPlan = planOf <$> genShape <*> Gen.list (Range.linear 0 2) genShape
  where
    genShape =
        (,)
            <$> Gen.list (Range.linear 0 8) genAnchor
            <*> Gen.list (Range.linear 0 3) genFilePath
    genAnchor = do
        p <- genFilePath
        from <- Gen.integral (Range.linear 1 12)
        extra <- Gen.frequency [(3, pure 0), (1, Gen.integral (Range.linear 1 3))]
        pure
            ( p
            , if extra == 0
                then oneLine (line from)
                else spanning (line from) (line (from + extra))
            )
    genFilePath = Gen.frequency [(4, pure "a.hs"), (4, pure "b.hs"), (1, pure "gone.hs")]

capped :: PostPlan -> CappedPlan
capped = either (error . show) id . checkCaps aSha

ours :: Text -> Posted
ours = Posted botLogin aSha

-- | PR 65, whose diff touches lines 1-10 of a.hs and b.hs.
start :: PullRequest
start =
    pullRequest number (Map.fromList [("a.hs", [Hunk 1 10]), ("b.hs", [Hunk 1 10])])

notFound :: RestResult
notFound =
    Responded
        ( RestResponse
            (known (parseHttpStatus 404))
            (headers [])
            "{\"message\": \"Not Found\"}"
        )

repo :: Repo
repo = Repo {owner = "o", name = "r"}

number :: PrNumber
number = known (parsePrNumber "65")

aSha :: Sha
aSha = known (parseSha (Text.replicate 40 "a"))

midnight :: UTCTime
midnight = UTCTime (fromGregorian 2026 12 15) 0

deadline :: Deadline
deadline = Deadline (addUTCTime (10 * 3600) midnight)

body :: Text -> Body
body = known . parseBody
