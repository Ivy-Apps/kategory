module Processes.Poster.Logic.WaitSpec (spec) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (
    NominalDiffTime,
    UTCTime (..),
    addUTCTime,
    fromGregorian,
 )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hedgehog (Gen, annotateShow, assert, cover, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Poster.Logic.Wait (
    Class (..),
    Deadline (..),
    Failures,
    Hint (..),
    Reason (..),
    Wait (..),
    classify,
    deadlineMargin,
    failedAgain,
    maxServerWait,
    maxTries,
    next,
    oneFailure,
 )
import Shared.Backoff (Fraction, fraction)
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.HttpStatus (parseHttpStatus)
import Shared.Stored.Words (tshow)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "classify" $ do
        it "takes a 2xx as done" $
            classify (respond 201 [] "{}") `shouldBe` Ok (response 201 [] "{}")
        it "takes a 429 as a rate limit" $
            classify (respond 429 [] "") `shouldBe` RateLimited NoHint
        it "takes a 403 with no request remaining as a rate limit until the reset" $
            classify (respond 403 [remaining "0", reset 1765800000] "")
                `shouldBe` RateLimited (ResetAt (posix 1765800000))
        it "takes a 403 with a Retry-After as a rate limit" $
            classify (respond 403 [("Retry-After", "30")] "")
                `shouldBe` RateLimited (RetryIn 30)
        it "takes a 403 that says rate limit as a rate limit" $
            classify (respond 403 [] "You have exceeded a secondary Rate Limit.")
                `shouldBe` RateLimited NoHint
        it "takes a 422 that says too quickly as a rate limit" $
            classify (respond 422 [] "{\"errors\":[\"was submitted too quickly\"]}")
                `shouldBe` RateLimited NoHint
        it "takes a 422 on an anchor outside the diff as unresolvable" $
            classify (respond 422 [] "{\"errors\":[\"Line could not be resolved\"]}")
                `shouldBe` Unresolvable (response 422 [] "{\"errors\":[\"Line could not be resolved\"]}")
        it "fails on a 403 with no rate limit signal" $
            classify (respond 403 [remaining "12", reset 1765800000] denied)
                `shouldBe` Failed (response 403 [remaining "12", reset 1765800000] denied)
        it "fails on another 422" $
            classify (respond 422 [] "Validation Failed")
                `shouldBe` Failed (response 422 [] "Validation Failed")
        it "fails on another 4xx" $
            classify (respond 404 [] "Not Found")
                `shouldBe` Failed (response 404 [] "Not Found")
        it "takes a 5xx as unknown" $
            classify (respond 502 [] "") `shouldBe` Unknown NoHint
        it "keeps a 5xx's Retry-After" $
            classify (respond 503 [("retry-after", "120")] "")
                `shouldBe` Unknown (RetryIn 120)
        it "takes a timeout as unknown" $
            classify RestTimeout `shouldBe` Unknown NoHint
        it "takes no response at all as unknown" $
            classify (RestFailed "gh api x: error connecting") `shouldBe` Unknown NoHint
        it "ignores the reset while requests remain" $
            classify (respond 429 [remaining "3", reset 1765800000] "")
                `shouldBe` RateLimited NoHint

    describe "Retry-After" $ do
        it "reads delay-seconds" $
            retryAfter "120" `shouldBe` RateLimited (RetryIn 120)
        it "reads an IMF-fixdate" $
            retryAfter "Sun, 06 Nov 1994 08:49:37 GMT"
                `shouldBe` RateLimited (RetryAt rfcExample)
        it "reads an obsolete RFC 850 date" $
            retryAfter "Sunday, 06-Nov-94 08:49:37 GMT"
                `shouldBe` RateLimited (RetryAt rfcExample)
        it "reads an obsolete asctime date" $
            retryAfter "Sun Nov  6 08:49:37 1994"
                `shouldBe` RateLimited (RetryAt rfcExample)
        it "skips an invalid value for the reset" $
            classify
                (respond 429 [("retry-after", "soon"), remaining "0", reset 1765800000] "")
                `shouldBe` RateLimited (ResetAt (posix 1765800000))
        it "skips a negative or fractional value" $
            (retryAfter "-5", retryAfter "1.5")
                `shouldBe` (RateLimited NoHint, RateLimited NoHint)

    describe "next" $ do
        it "waits as Retry-After's seconds say" $
            nextAt oneFailure (RetryIn 30) `shouldBe` Wait 30
        it "waits until Retry-After's date" $
            nextAt oneFailure (RetryAt (addUTCTime 90 now)) `shouldBe` Wait 90
        it "waits 0 s for a Retry-After date already past" $
            nextAt oneFailure (RetryAt (addUTCTime (-90) now)) `shouldBe` Wait 0
        it "waits a second past the reset" $
            nextAt oneFailure (ResetAt (addUTCTime 100 now)) `shouldBe` Wait 101
        it "waits a second for a reset already past" $
            nextAt oneFailure (ResetAt (addUTCTime (-100) now)) `shouldBe` Wait 1
        it "waits a minute with no hint and no jitter" $
            next farDeadline now (fraction 0) oneFailure NoHint `shouldBe` Wait 60
        it "waits under two minutes on the first backoff" $
            next farDeadline now (fraction maxBound) oneFailure NoHint
                `shouldSatisfy` waitsWithin 60 120
        it "caps the backoff at 15 minutes" $
            next farDeadline now (fraction maxBound) (failures 5) NoHint
                `shouldSatisfy` waitsWithin (maxServerWait - 1) maxServerWait
        it "waits 15 minutes when the server asks" $
            nextAt oneFailure (RetryIn maxServerWait) `shouldBe` Wait maxServerWait
        it "gives up when the server asks for more than 15 minutes" $
            nextAt oneFailure (RetryIn (maxServerWait + 1))
                `shouldBe` GiveUp (ServerWaitTooLong (maxServerWait + 1))
        it "gives up on the sixth failed try" $
            nextAt (failures maxTries) (RetryIn 0) `shouldBe` GiveUp OutOfTries
        it "waits after the fifth failed try" $
            nextAt (failures (maxTries - 1)) (RetryIn 0) `shouldBe` Wait 0
        it "waits until a minute before the deadline" $
            next (Deadline (addUTCTime 120 now)) now someShare oneFailure (RetryIn 60)
                `shouldBe` Wait 60
        it "gives up on a wait past a minute before the deadline" $
            next (Deadline (addUTCTime 120 now)) now someShare oneFailure (RetryIn 61)
                `shouldBe` GiveUp (PastDeadline 61)
        it "gives up on a backoff past the deadline" $
            next (Deadline (addUTCTime 100 now)) now (fraction 0) oneFailure NoHint
                `shouldBe` GiveUp (PastDeadline 60)

        it
            "never waits less than 0 s, more than 15 minutes or past the deadline's margin"
            $ hedgehog
            $ do
                deadline <- forAll (genTime (-3600) 7200)
                at <- forAll (genTime (-3600) 3600)
                share <- forAll genFraction
                tried <- forAll (Gen.integral (Range.linear 1 10))
                given <- forAll genHint
                let result = next (Deadline deadline) at share (failures tried) given
                -- The bounds hold only on a wait: make sure the inputs reach one.
                cover 20 "waits" (isWait result)
                case result of
                    Wait wait -> do
                        annotateShow wait
                        assert (wait >= 0)
                        assert (wait <= maxServerWait)
                        assert (addUTCTime wait at <= addUTCTime (negate deadlineMargin) deadline)
                    GiveUp _ -> pure ()

        it "gives up by the sixth failed try of one write" $ hedgehog $ do
            share <- forAll genFraction
            hints <- forAll (Gen.list (Range.singleton 10) genHint)
            let waits =
                    takeWhile isWait $
                        zipWith (next farDeadline now share) (iterate failedAgain oneFailure) hints
            annotateShow waits
            assert (fromIntegral (length waits) < maxTries)

respond :: Natural -> [(Text, Text)] -> ByteString -> RestResult
respond code fields payload = Responded (response code fields payload)

response :: Natural -> [(Text, Text)] -> ByteString -> RestResponse
response code fields payload = case parseHttpStatus code of
    Just status -> RestResponse status (headers fields) payload
    Nothing -> error ("not an HTTP status: " <> show code)

-- | A 429 with this Retry-After, classified.
retryAfter :: Text -> Class
retryAfter value = classify (respond 429 [("Retry-After", value)] "")

remaining :: Text -> (Text, Text)
remaining count = ("X-RateLimit-Remaining", count)

reset :: Integer -> (Text, Text)
reset seconds = ("X-RateLimit-Reset", tshow seconds)

posix :: Integer -> UTCTime
posix = posixSecondsToUTCTime . fromInteger

denied :: ByteString
denied = "{\"message\":\"Resource not accessible by integration\"}"

-- | RFC 9110 s5.6.7's example date.
rfcExample :: UTCTime
rfcExample = UTCTime (fromGregorian 1994 11 6) (8 * 3600 + 49 * 60 + 37)

now :: UTCTime
now = UTCTime (fromGregorian 2026 12 15) (12 * 3600)

farDeadline :: Deadline
farDeadline = Deadline (addUTCTime (24 * 3600) now)

someShare :: Fraction
someShare = fraction 0x8000000000000000

-- | The wait as of 'now', far from the deadline.
nextAt :: Failures -> Hint -> Wait
nextAt = next farDeadline now someShare

-- | That many failed tries, from 1.
failures :: Natural -> Failures
failures count = iterate failedAgain oneFailure !! fromIntegral (count - 1)

waitsWithin :: NominalDiffTime -> NominalDiffTime -> Wait -> Bool
waitsWithin low high = \case
    Wait wait -> wait >= low && wait <= high
    GiveUp _ -> False

isWait :: Wait -> Bool
isWait = \case
    Wait _ -> True
    GiveUp _ -> False

-- | A time this many seconds from 'now'.
genTime :: NominalDiffTime -> NominalDiffTime -> Gen UTCTime
genTime low high =
    (`addUTCTime` now) . fromInteger
        <$> Gen.integral (Range.linear (truncate low) (truncate high))

genFraction :: Gen Fraction
genFraction = fraction <$> Gen.word64 Range.constantBounded

genHint :: Gen Hint
genHint =
    Gen.choice
        [ RetryIn . fromInteger <$> Gen.integral (Range.linear 0 3600)
        , RetryAt <$> genTime (-3600) 3600
        , ResetAt <$> genTime (-3600) 3600
        , pure NoHint
        ]
