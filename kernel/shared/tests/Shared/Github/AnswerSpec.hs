module Shared.Github.AnswerSpec (spec) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Hedgehog (annotateShow, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Github.Answer (
    Hint (..),
    NoWord (..),
    NotDone (..),
    classify,
    hintOf,
    serverWait,
 )
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (httpStatus)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "classify" $ do
        it "takes a 2xx as done" $
            classify (respond 201 [] "{}") `shouldBe` Right (response 201 [] "{}")
        it "takes a 429 as a rate limit" $
            classify (respond 429 [] "") `shouldBe` Left (RateLimited NoHint)
        it "takes a 403 with no request remaining as a rate limit until the reset" $
            classify (respond 403 [remaining "0", reset 1765800000] "")
                `shouldBe` Left (RateLimited (ResetAt (posix 1765800000)))
        it "takes a 403 with a Retry-After as a rate limit" $
            classify (respond 403 [("Retry-After", "30")] "")
                `shouldBe` Left (RateLimited (RetryIn 30))
        it "takes a 403 that says rate limit as a rate limit" $
            classify (respond 403 [] "You have exceeded a secondary Rate Limit.")
                `shouldBe` Left (RateLimited NoHint)
        it "takes a 422 that says too quickly as a rate limit" $
            classify (respond 422 [] "{\"errors\":[\"was submitted too quickly\"]}")
                `shouldBe` Left (RateLimited NoHint)
        it "fails on a 403 with no rate limit signal" $
            classify (respond 403 [remaining "12", reset 1765800000] denied)
                `shouldBe` Left (Failed (response 403 [remaining "12", reset 1765800000] denied))
        it "fails on another 422" $
            classify (respond 422 [] "Validation Failed")
                `shouldBe` Left (Failed (response 422 [] "Validation Failed"))
        it "fails on another 4xx" $
            classify (respond 404 [] "Not Found")
                `shouldBe` Left (Failed (response 404 [] "Not Found"))
        it "takes a 5xx as unknown, and keeps the response" $
            classify (respond 502 [] "Bad Gateway")
                `shouldBe` Left (Unknown (ServerFailed (response 502 [] "Bad Gateway")))
        it "takes a timeout as unknown" $
            classify RestTimeout `shouldBe` Left (Unknown TimedOut)
        it "takes no response at all as unknown, and keeps gh's error" $
            classify (RestFailed "gh api x: error connecting")
                `shouldBe` Left (Unknown (GhFailed "gh api x: error connecting"))
        it "ignores the reset while requests remain" $
            classify (respond 429 [remaining "3", reset 1765800000] "")
                `shouldBe` Left (RateLimited NoHint)
        it "takes a 2xx alone as done, whatever its headers and body say" $ hedgehog $ do
            code <- forAll (Gen.integral (Range.linear 100 599))
            fields <-
                forAll
                    (Gen.subsequence [remaining "0", reset 1765800000, ("Retry-After", "30")])
            payload <- forAll (Gen.element ["", "rate limit", "too quickly", denied])
            let done = code >= 200 && code <= 299
            cover 5 "done" done
            cover 10 "not done" (not done)
            case classify (respond code fields payload) of
                Right got -> (done, got) === (True, response code fields payload)
                Left why
                    | done -> annotateShow why *> failure
                    | otherwise -> pure ()

    describe "Retry-After" $ do
        it "reads delay-seconds" $
            retryAfter "120" `shouldBe` Left (RateLimited (RetryIn 120))
        it "reads an IMF-fixdate" $
            retryAfter "Sun, 06 Nov 1994 08:49:37 GMT"
                `shouldBe` Left (RateLimited (RetryAt rfcExample))
        it "reads an obsolete RFC 850 date" $
            retryAfter "Sunday, 06-Nov-94 08:49:37 GMT"
                `shouldBe` Left (RateLimited (RetryAt rfcExample))
        it "reads an obsolete asctime date" $
            retryAfter "Sun Nov  6 08:49:37 1994"
                `shouldBe` Left (RateLimited (RetryAt rfcExample))
        it "skips an invalid value for the reset" $
            classify
                (respond 429 [("retry-after", "soon"), remaining "0", reset 1765800000] "")
                `shouldBe` Left (RateLimited (ResetAt (posix 1765800000)))
        it "skips a negative or fractional value" $
            (retryAfter "-5", retryAfter "1.5")
                `shouldBe` (Left (RateLimited NoHint), Left (RateLimited NoHint))

    describe "hintOf" $ do
        it "is a 5xx's Retry-After" $
            hintOf (ServerFailed (response 503 [("retry-after", "120")] ""))
                `shouldBe` RetryIn 120
        it "is none without a response" $
            map hintOf [TimedOut, GhFailed "gh api x: error connecting"]
                `shouldBe` [NoHint, NoHint]

    describe "serverWait" $ do
        it "waits as Retry-After's seconds say" $
            serverWait now (RetryIn 30) `shouldBe` Just 30
        it "waits until Retry-After's date" $
            serverWait now (RetryAt (addUTCTime 90 now)) `shouldBe` Just 90
        it "waits 0 s for a Retry-After date already past" $
            serverWait now (RetryAt (addUTCTime (-90) now)) `shouldBe` Just 0
        it "waits a second past the reset" $
            serverWait now (ResetAt (addUTCTime 100 now)) `shouldBe` Just 101
        it "waits a second for a reset already past" $
            serverWait now (ResetAt (addUTCTime (-100) now)) `shouldBe` Just 1
        it "names no wait with no hint" $
            serverWait now NoHint `shouldBe` Nothing

respond :: Natural -> [(Text, Text)] -> ByteString -> RestResult
respond code fields payload = Responded (response code fields payload)

response :: Natural -> [(Text, Text)] -> ByteString -> RestResponse
response code fields = RestResponse (httpStatus code) (headers fields)

-- | A 429 with this Retry-After, classified.
retryAfter :: Text -> Either NotDone RestResponse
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
