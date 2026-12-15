module Doubles.GitHubFakeSpec (spec) where

import Control.Monad (void)
import Data.Aeson (Value, decodeStrict, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (bimap)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime)
import Doubles.Clock (runClockFake)
import Doubles.GitHubFake (
    Anchor (..),
    Comment (..),
    Crashed (..),
    Fault (..),
    Hunk (..),
    Limited (..),
    PullRequest (..),
    Refusal (..),
    Review (..),
    ReviewState (..),
    pullRequest,
    runGitHubFake,
 )
import Effectful (Eff, runPureEff)
import Effects.Clock (Clock, sleep)
import Effects.Gh (
    ApiPath (..),
    Gh,
    ListResult (..),
    RestResponse (..),
    RestResult (..),
    header,
    restList,
    restPost,
 )
import Numeric.Natural (Natural)
import State.Cli.Poster.Fixtures (midnight, number)
import State.Cli.Poster.Ledger (botLogin)
import State.Run.Observation (HttpStatus (statusCode))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "create a review" $ do
        it
            "refuses a review with anchors off the diff, one phrase per bad anchor, and creates nothing"
            $ do
                let ((result, after), _) =
                        run Map.empty pr $
                            restPost reviews (review [inline "a.hs" 5, inline "a.hs" 30, inline "b.hs" 1])
                fmap status result `shouldBe` Right (Just 422)
                fmap errors result
                    `shouldBe` Right (Just ["Line could not be resolved and Path could not be resolved"])
                after `shouldBe` pr
        it "resolves a range only when both ends sit in one hunk" $ do
            let range :: Int -> Value
                range from =
                    object
                        [ "path" .= ("a.hs" :: Text)
                        , "start_line" .= from
                        , "line" .= (12 :: Int)
                        , "body" .= ("x" :: Text)
                        ]
                ((result, after), _) =
                    run Map.empty pr $
                        (,)
                            <$> restPost reviews (review [range 3])
                            <*> restPost reviews (review [range 10])
            fmap (bimap status status) result
                `shouldBe` Right (Just 422, Just 200)
            map (\c -> c.anchor) after.comments `shouldBe` [OnLines 10 12]
    describe "create a file-level comment" $ do
        it "creates its own COMMENTED review with an empty body" $ do
            let ((result, after), _) = run Map.empty pr (restPost comments (fileLevel "a.hs"))
            fmap status result `shouldBe` Right (Just 201)
            map (\r -> (r.author, r.body, r.state)) after.reviews
                `shouldBe` [(botLogin, "", Commented)]
            map (\c -> (c.anchor, c.reviewId)) after.comments `shouldBe` [(OnFile, 1)]
        it "refuses a path off the diff and creates nothing" $ do
            let ((result, after), _) = run Map.empty pr (restPost comments (fileLevel "LICENSE"))
            fmap status result `shouldBe` Right (Just 422)
            after `shouldBe` pr
    describe "throttles" $ do
        it
            "refuses every POST until the wait has passed, counting the seconds left down"
            $ do
                let posts = do
                        first <- restPost comments (fileLevel "a.hs")
                        sleep 20
                        second <- restPost comments (fileLevel "a.hs")
                        sleep 9
                        third <- restPost comments (fileLevel "a.hs")
                        pure [first, second, third]
                    ((result, after), _) =
                        run (Map.singleton 1 (Throttle (RetryAfterSeconds TooManyRequests) 30)) pr posts
                fmap (map (\r -> (status r, field "retry-after" r))) result
                    `shouldBe` Right [(Just 429, Just "30"), (Just 429, Just "9"), (Just 201, Nothing)]
                length after.comments `shouldBe` 1
        it "gives a primary limit's reset as the epoch second it ends" $ do
            let ((result, _), _) =
                    run
                        (Map.singleton 1 (Throttle (RateLimitReset Forbidden) 90.5))
                        pr
                        (restPost reviews (review [inline "a.hs" 5]))
            fmap
                (\r -> (status r, field "x-ratelimit-remaining" r, field "x-ratelimit-reset" r))
                result
                `shouldBe` Right (Just 403, Just "0", Just "1797292891")
        it "gives a dated retry-after as an IMF-fixdate, rounded up to the second" $ do
            let ((result, _), _) =
                    run
                        (Map.singleton 1 (Throttle (RetryAfterDate Forbidden) 90.5))
                        pr
                        (restPost reviews (review [inline "a.hs" 5]))
            fmap (field "retry-after") result
                `shouldBe` Right (Just "Tue, 15 Dec 2026 00:01:31 GMT")
    describe "faults" $ do
        it "lands a POST that times out" $ do
            let ((result, after), end) = run (Map.singleton 1 TimeOut) pr (restPost comments (fileLevel "a.hs"))
            result `shouldBe` Right RestTimeout
            length after.comments `shouldBe` 1
            end `shouldBe` read "2026-12-15 00:01:00 UTC"
        it "fails a POST that reaches no GitHub with gh's error, landing nothing" $ do
            let ((result, after), _) = run (Map.singleton 1 Unreachable) pr (restPost comments (fileLevel "a.hs"))
            result
                `shouldBe` Right
                    ( RestFailed
                        "gh api repos/o/r/pulls/65/comments: error connecting to api.github.com"
                    )
            length after.comments `shouldBe` 0
        it "keeps what landed before a crash" $ do
            let ((result, after), _) =
                    run (Map.singleton 2 Crash) pr $
                        restPost comments (fileLevel "a.hs") *> restPost comments (fileLevel "a.hs")
            void result `shouldBe` Left Crashed
            length after.comments `shouldBe` 1
    describe "lists" $ do
        it "slurps pages of 100" $ do
            let seeded = pr {reviews = [Review n botLogin "abc" "" Commented | n <- [1 .. 150]]}
                ((result, _), _) = run Map.empty seeded (restList (ApiPath "repos/o/r/pulls/65/reviews"))
            fmap pageSizes result `shouldBe` Right (Just [100, 50])
        it "slurps an empty list as one empty page" $ do
            let ((result, _), _) = run Map.empty pr (restList (ApiPath "repos/o/r/pulls/65/comments"))
            fmap pageSizes result `shouldBe` Right (Just [0])
        it "lists a comment with the commit it was posted on" $ do
            let ((result, _), _) =
                    run Map.empty pr $
                        restPost comments (fileLevel "a.hs") *> restList comments
            fmap commits result `shouldBe` Right (Just [("abc", "abc")])
        it "times a list out with no pages" $ do
            let ((result, _), end) = run (Map.singleton 1 TimeOut) pr (restList comments)
            result `shouldBe` Right ListTimeout
            end `shouldBe` read "2026-12-15 00:01:00 UTC"
        it "fails a list with gh's error on a 502, as gh exits 1" $ do
            let ((result, _), _) = run (Map.singleton 1 BadGateway) pr (restList comments)
            result
                `shouldBe` Right (ListFailed "gh api repos/o/r/pulls/65/comments: HTTP 502: Bad Gateway")

run ::
    Map Natural Fault ->
    PullRequest ->
    Eff '[Gh, Clock] a ->
    ((Either Crashed a, PullRequest), UTCTime)
run faults start = runPureEff . runClockFake midnight . runGitHubFake faults start

-- | PR 65, whose diff touches lines 1-5 and 10-20 of a.hs.
pr :: PullRequest
pr = pullRequest number (Map.singleton "a.hs" [Hunk 1 5, Hunk 10 20])

reviews, comments :: ApiPath
reviews = ApiPath "repos/o/r/pulls/65/reviews"
comments = ApiPath "repos/o/r/pulls/65/comments"

review :: [Value] -> Value
review drafts =
    object
        [ "commit_id" .= ("abc" :: Text)
        , "event" .= ("COMMENT" :: Text)
        , "comments" .= drafts
        ]

inline :: Text -> Int -> Value
inline path line =
    object
        [ "path" .= path
        , "line" .= line
        , "side" .= ("RIGHT" :: Text)
        , "body" .= ("x" :: Text)
        ]

fileLevel :: Text -> Value
fileLevel path =
    object
        [ "commit_id" .= ("abc" :: Text)
        , "path" .= path
        , "body" .= ("x" :: Text)
        , "subject_type" .= ("file" :: Text)
        ]

status :: RestResult -> Maybe Natural
status = \case
    Responded response -> Just response.status.statusCode
    RestTimeout -> Nothing
    RestFailed _ -> Nothing

field :: Text -> RestResult -> Maybe Text
field name = \case
    Responded response -> header name response.headers
    RestTimeout -> Nothing
    RestFailed _ -> Nothing

errors :: RestResult -> Maybe [Text]
errors = \case
    Responded response -> decodeStrict response.body >>= parseMaybe (withObject "422" (.: "errors"))
    RestTimeout -> Nothing
    RestFailed _ -> Nothing

pageSizes :: ListResult -> Maybe [Int]
pageSizes = \case
    Listed pages -> map length <$> (decodeStrict pages :: Maybe [[Value]])
    ListTimeout -> Nothing
    ListFailed _ -> Nothing

-- | Each listed entry's @commit_id@ and @original_commit_id@.
commits :: ListResult -> Maybe [(Text, Text)]
commits = \case
    Listed pages ->
        (decodeStrict pages :: Maybe [[Value]])
            >>= parseMaybe
                ( traverse
                    ( withObject
                        "comment"
                        (\o -> (,) <$> o .: "commit_id" <*> o .: "original_commit_id")
                    )
                    . concat
                )
    ListTimeout -> Nothing
    ListFailed _ -> Nothing
