{- | @poster@ as the process runs it, on the GitHub fake, a fake clock and an
in-memory disk holding the plan.
-}
module State.Cli.Poster.ShellSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (for_, toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Doubles.Clock (runClockFake)
import Doubles.Console (Streams (..), runConsoleCaptured)
import Doubles.Environment (runEnvironmentGiven)
import Doubles.FileSystem (Disk (..), runFileSystemInMemory)
import Doubles.GitHubFake (
    Comment (..),
    Crashed (..),
    Fault (..),
    Limited (..),
    PullRequest (..),
    Refusal (..),
    Review (..),
    ReviewState (..),
    runGitHubFake,
 )
import Doubles.Random (runRandomFixed)
import Effectful (runPureEff)
import Effectful.State.Static.Local (runState)
import Hedgehog (Gen, annotateShow, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Cli.Poster.Fixtures (
    Place (..),
    aSha,
    findingBody,
    genPlan,
    midnight,
    placed,
    placements,
    planOf,
    start,
 )
import State.Cli.Poster.Wait (maxServerWait, maxTries)
import State.Cli.Shell (poster)
import State.Review.Finding (Progress (..), Stage (..), oneLine)
import State.Review.Fixtures (known, line)
import State.Review.Post (
    PostPlan (..),
    partFileLevel,
    partInline,
    postPlanJson,
 )
import State.Step.Artifact (Sha, parseSha, shaText)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "poster" $ do
    it "posts every part as COMMENT reviews, after which posted says true" $ do
        let plan = planOf ([("a.hs", oneLine (line 2))], ["b.hs"]) [([], [])]
            before = asked start
            ran = posting Map.empty start plan
            after = asked ran.pr
        (before.exit, before.stdout) `shouldBe` (Right ExitSuccess, "false\n")
        ran.exit `shouldBe` Right ExitSuccess
        map (.state) ran.pr.reviews `shouldSatisfy` all (== Commented)
        (after.exit, after.stdout) `shouldBe` (Right ExitSuccess, "true\n")
    it
        "posts every part on the commit the plan reviewed, though the PR's head moved since"
        $ do
            -- The poster takes no head: a push after the review never stops the post.
            let plan =
                    (planOf ([("a.hs", oneLine (line 2))], ["b.hs"]) [([], [])])
                        { headSha = reviewed
                        }
                ran = posting Map.empty start plan
                after =
                    runPoster
                        repoEnv
                        Map.empty
                        ran.pr
                        plan
                        ["posted", "--pr", "65", "--sha", shaText reviewed]
            ran.exit `shouldBe` Right ExitSuccess
            map (.commitId) ran.pr.reviews `shouldSatisfy` all (== shaText reviewed)
            map (.originalCommitId) ran.pr.comments
                `shouldSatisfy` all (== shaText reviewed)
            length ran.pr.reviews `shouldBe` 3
            after.stdout `shouldBe` "true\n"
    it "posts an unfinished review's findings inline on the commit it reviewed" $ do
        -- A run short of Complete still posts what it decided so far, its
        -- verified findings as line comments.
        let plan = onePart {headSha = reviewed, progress = InProgress Verified}
            ran = posting Map.empty start plan
        ran.exit `shouldBe` Right ExitSuccess
        placed ran.pr (findingBody 1) `shouldBe` Just Inline
        map (.originalCommitId) ran.pr.comments `shouldBe` [shaText reviewed]
    it "says false for a part posted short of its plan" $ do
        let plan = planOf ([("a.hs", oneLine (line 2))], []) [([], [])]
            crashed = posting (Map.singleton 4 Crash) start plan
        (asked crashed.pr).stdout `shouldBe` "false\n"
    it
        "posts the one comment off the diff file-level, and one on a path off it as its own review"
        $ do
            let plan =
                    planOf
                        ([("a.hs", oneLine (line 2)), ("a.hs", oneLine (line 12))], ["gone.hs"])
                        []
                ran = posting Map.empty start plan
            ran.exit `shouldBe` Right ExitSuccess
            map (placed ran.pr . findingBody) [1, 2, 3]
                `shouldBe` [Just Inline, Just File, Just OwnReview]
    describe "waits as GitHub's limit says, then posts everything"
        $ for_
            [ (RetryAfterSeconds Forbidden, 30)
            , (RetryAfterSeconds TooManyRequests, 30)
            , (RetryAfterDate TooManyRequests, 29)
            , (RateLimitReset Forbidden, 30)
            , (SecondaryLimit TooManyRequests, 60)
            , (TooQuickly, 60)
            ]
        $ \(refusal, wait) -> it (show refusal) $ do
            let ran = posting (Map.singleton 3 (Throttle refusal 30)) start onePart
            ran.exit `shouldBe` Right ExitSuccess
            placed ran.pr (findingBody 1) `shouldBe` Just Inline
            -- Two lists and the refused write, the wait, the write again.
            diffUTCTime ran.ended midnight `shouldBe` 3 + wait + 1
    it "gives up after the sixth try, exit 1" $ do
        -- Two lists, six tries, then part 1's review once with its line comments
        -- and once alone: an eleventh request never comes.
        let faults = Map.fromList [(3, Throttle (SecondaryLimit Forbidden) 36000), (11, Crash)]
            ran = posting faults start onePart
        ran.exit `shouldBe` Right (ExitFailure 1)
        ran.stderr `shouldSatisfy` Text.isInfixOf "failed 6 times"
    it "gives up at once when GitHub asks to wait over 15 minutes" $ do
        let ran =
                posting
                    (Map.singleton 3 (Throttle (RetryAfterSeconds Forbidden) 1000))
                    start
                    onePart
        ran.exit `shouldBe` Right (ExitFailure 1)
        diffUTCTime ran.ended midnight `shouldSatisfy` (< 60)
    it "never waits past the deadline" $ do
        let ran =
                runPoster
                    repoEnv
                    (Map.singleton 3 (Throttle (RetryAfterSeconds Forbidden) 600))
                    start
                    onePart
                    (postArgv "2026-12-15T00:10:00Z")
        ran.exit `shouldBe` Right (ExitFailure 1)
        ran.ended `shouldSatisfy` (< addUTCTime 600 midnight)
    describe "posts everything once a list that failed answers" $
        for_ [BadGateway, TimeOut, Unreachable] $
            \fault -> it (show fault) $ do
                let ran = posting (Map.singleton 1 fault) start onePart
                ran.exit `shouldBe` Right ExitSuccess
                placed ran.pr (findingBody 1) `shouldBe` Just Inline
    describe "posts everything once a write that failed answers" $
        -- Two lists, then the write that fails.
        for_ [BadGateway, TimeOut, Unreachable] $
            \fault -> it (show fault) $ do
                let ran = posting (Map.singleton 3 fault) start onePart
                ran.exit `shouldBe` Right ExitSuccess
                placed ran.pr (findingBody 1) `shouldBe` Just Inline
    it "posts part 1's summary with its line comments when no list answers, exit 1" $ do
        let ran = posting (Map.fromList [(n, Unreachable) | n <- [1 .. 6]]) start onePart
        ran.exit `shouldBe` Right (ExitFailure 1)
        ran.stderr `shouldSatisfy` Text.isInfixOf "a list failed 6 times"
        placed ran.pr (findingBody 1) `shouldBe` Just Inline
        map (Text.isInfixOf "Posting stopped early" . (.body)) ran.pr.reviews
            `shouldBe` [True]
    describe "exits 2 before any call" $ do
        -- The fake crashes on the first request, so any call ends in a crash, not exit 2.
        let refused env argv =
                (runPoster env (Map.singleton 1 Crash) start onePart argv).exit
                    `shouldBe` Right (ExitFailure 2)
        it "with no repository" $
            refused Map.empty (postArgv deadlineText)
        it "with a repository that is no OWNER/REPO" $
            refused (Map.singleton "GH_REPO" "o") (postArgv deadlineText)
        it "with a deadline not in the Z form" $
            refused repoEnv (postArgv "2026-12-15T10:00:00+00:00")
        it "with no plan" $
            refused
                repoEnv
                [ "post"
                , "--pr"
                , "65"
                , "--report"
                , "none.json"
                , "--deadline"
                , deadlineText
                ]
    it "posts each part and comment once, rerun after a crash at any request" $ hedgehog $ do
        plan <- forAll genPlan
        k <- forAll (Gen.integral (Range.linear 1 40))
        let crashed = posting (Map.singleton k Crash) start plan
            rerun = posting Map.empty crashed.pr plan
        annotateShow (crashed.exit, rerun.stderr)
        rerun.exit === Right ExitSuccess
        placements plan rerun.pr
    it "ends, within a bound of its writes, whatever GitHub does" $ hedgehog $ do
        plan <- forAll genPlan
        faults <- forAll (Map.fromList <$> Gen.list (Range.linear 0 8) genFault)
        let ran = posting faults start plan
        annotateShow (ran.exit, ran.stderr)
        assert (ran.exit `elem` [Right ExitSuccess, Right (ExitFailure 1)])
        assert (all (\r -> r.state == Commented) ran.pr.reviews)
        assert
            (diffUTCTime ran.ended midnight <= fromIntegral (writeBound plan) * perWrite)

-- | One part, one line comment on the diff.
onePart :: PostPlan
onePart = planOf ([("a.hs", oneLine (line 2))], []) []

{- | The most writes a plan takes: a review a part, and for each line comment
two halves split, a file-level comment and its own review; for each
file-level one, it and its own review; and part 1's summary on a give-up.
-}
writeBound :: PostPlan -> Int
writeBound plan =
    1
        + sum
            [ 1 + 4 * length (partInline p) + 2 * length (partFileLevel p)
            | p <- toList plan.parts
            ]

-- | The most one try of a write takes: the gap, two lists and the write timing out, the longest wait.
perWrite :: NominalDiffTime
perWrite = fromIntegral maxTries * (3 + 3 * 60 + maxServerWait)

genFault :: Gen (Natural, Fault)
genFault =
    (,)
        <$> Gen.integral (Range.linear 1 60)
        <*> Gen.choice
            [ pure TimeOut
            , pure BadGateway
            , Throttle
                <$> Gen.element
                    [ RetryAfterSeconds Forbidden
                    , RetryAfterDate TooManyRequests
                    , RateLimitReset Forbidden
                    , SecondaryLimit TooManyRequests
                    , TooQuickly
                    ]
                <*> (fromIntegral <$> Gen.integral @_ @Int (Range.linear 1 1200))
            ]

-- * Running the poster

data Ran = Ran
    { exit :: Either Crashed ExitCode
    , stdout :: ByteString
    , stderr :: Text
    , pr :: PullRequest
    , ended :: UTCTime
    }

-- | @poster post@ of the plan with a 10-hour deadline.
posting :: Map Natural Fault -> PullRequest -> PostPlan -> Ran
posting faults before plan = runPoster repoEnv faults before plan (postArgv deadlineText)

-- | @poster posted@ on the pull request.
asked :: PullRequest -> Ran
asked before =
    runPoster
        repoEnv
        Map.empty
        before
        onePart
        ["posted", "--pr", "65", "--sha", shaText aSha]

-- | The poster on this argv, environment and pull request, the plan at @/w/plan.json@.
runPoster ::
    Map String String ->
    Map Natural Fault ->
    PullRequest ->
    PostPlan ->
    [Text] ->
    Ran
runPoster env faults before plan argv =
    let (((((exit, pr), _), streams), ended), _) =
            runPureEff
                . runState disk
                . runFileSystemInMemory
                . runClockFake midnight
                . runConsoleCaptured ""
                . runEnvironmentGiven env
                . runRandomFixed (repeat 0)
                . runGitHubFake faults before
                $ poster argv
     in Ran {exit, stdout = streams.stdout, stderr = streams.stderr, pr, ended}
  where
    disk =
        Disk
            { files =
                Map.singleton "/w/plan.json" (LBS.toStrict (Aeson.encode (postPlanJson plan)))
            , dirs = Set.fromList ["/", "/w"]
            , cwd = "/w"
            }

postArgv :: Text -> [Text]
postArgv deadline =
    [ "post"
    , "--pr"
    , "65"
    , "--report"
    , "plan.json"
    , "--deadline"
    , deadline
    ]

deadlineText :: Text
deadlineText = "2026-12-15T10:00:00Z"

-- | A head the run reviewed, other than the fixtures' 'aSha'.
reviewed :: Sha
reviewed = known (parseSha (Text.replicate 40 "c"))

repoEnv :: Map String String
repoEnv = Map.singleton "GH_REPO" "o/r"
