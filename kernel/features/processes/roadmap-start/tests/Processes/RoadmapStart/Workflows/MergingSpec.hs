module Processes.RoadmapStart.Workflows.MergingSpec (spec) where

import Data.ByteString (ByteString)
import Data.Function (on)
import Data.List (nubBy)
import Data.Maybe (fromMaybe)
import Hedgehog (Gen, annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.RoadmapStart.Workflows.Merging
import Shared.Github.Answer (Hint (..), NoWord (..), NotDone (..))
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.StepArtifact (Sha (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Spelled (httpStatus)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "merging a start's heads" $ do
    it "brings new commits when any head was not in the branch yet" $
        merging [(one, alreadyIn), (two, merged), (three, alreadyIn)]
            `shouldBe` ([one, two, three], AllIn NewCommits)

    it "brings nothing new when the branch holds every head" $
        merging [(one, alreadyIn), (two, alreadyIn)]
            `shouldBe` ([one, two], AllIn NothingNew)

    it "stops at a conflict and names that head and those left" $
        merging [(one, merged), (two, conflict), (three, merged)]
            `shouldBe` ([one, two], ConflictAt two [three])

    it "stops at a rate limit" $
        merging [(one, throttled), (two, merged)]
            `shouldBe` ([one], Stopped (RateLimited NoHint))

    it "stops where the merge may have landed unheard" $
        merging [(one, merged), (two, RestTimeout), (three, merged)]
            `shouldBe` ([one, two], Stopped (Unknown TimedOut NoHint))

    it "stops at a refusal that is no conflict" $
        merging [(one, answered 404 "Not Found"), (two, merged)]
            `shouldBe` ([one], Stopped (Failed (response 404 "Not Found")))

    it "posts in order, and leaves a head out only for a 409" $
        hedgehog $ do
            answers <- forAll genAnswers
            let heads = map fst answers
                (posted, outcome) = merging answers
                said = [result | (_, result) <- zip posted (map snd answers)]
                isIn result = result `elem` [merged, alreadyIn]
            annotateShow (posted, outcome)

            cover 10 "all in" (all (isIn . snd) answers)
            cover 10 "a conflict first" (firstNotIn answers == Just conflict)
            case outcome of
                AllIn _ -> do
                    posted === heads
                    filter (not . isIn) said === []
                ConflictAt at left -> do
                    posted <> left === heads
                    take 1 (reverse posted) === [at]
                    filter (not . isIn) said === [conflict]
                Stopped _ -> do
                    posted === take (length posted) heads
                    length (filter (not . isIn) said) === 1
                    filter (== conflict) said === []
  where
    firstNotIn answers =
        case dropWhile (`elem` [merged, alreadyIn]) (map snd answers) of
            [] -> Nothing
            result : _ -> Just result

{- | The heads posted, in order, and the outcome, where GitHub answers each head
so. The pair is the writer monad: it collects what was posted.
-}
merging :: [(Sha, RestResult)] -> ([Sha], Outcome)
merging answers = mergeAll (\head' -> ([head'], answerTo head')) (map fst answers)
  where
    answerTo head' = fromMaybe RestTimeout (lookup head' answers)

-- | Different heads, most of them merged.
genAnswers :: Gen [(Sha, RestResult)]
genAnswers =
    nubBy ((==) `on` fst)
        <$> Gen.list (Range.linear 0 5) ((,) <$> genSha <*> genAnswer)
  where
    genAnswer =
        Gen.frequency
            [ (4, pure merged)
            , (4, pure alreadyIn)
            , (2, pure conflict)
            , (1, Gen.element failures)
            ]
    failures = [throttled, answered 404 "Not Found", answered 502 "", RestTimeout]

merged, alreadyIn, conflict, throttled :: RestResult
merged = answered 201 "{}"
alreadyIn = answered 204 ""
conflict = answered 409 "{\"message\":\"Merge conflict\"}"
throttled = answered 429 ""

answered :: Natural -> ByteString -> RestResult
answered code = Responded . response code

response :: Natural -> ByteString -> RestResponse
response code = RestResponse (httpStatus code) (headers [])

one, two, three :: Sha
one = Sha "1111111111111111111111111111111111111111"
two = Sha "2222222222222222222222222222222222222222"
three = Sha "3333333333333333333333333333333333333333"
