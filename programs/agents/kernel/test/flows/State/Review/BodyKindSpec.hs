module State.Review.BodyKindSpec (spec) where

import State.Review.BodyKind (
    BodyKind (..),
    Reader (..),
    readBy,
    requiredAtGather,
 )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "State.Review.BodyKind" $ do
    it
        "has the lead at review_plan read the PR body, risk, rules, code context, linked issue, similar PRs, earlier threads and the ADR index, in that order"
        $ readBy PlanLead
            `shouldBe` [ PrBody
                       , Risk
                       , RepoRules
                       , CodeContext
                       , LinkedIssue
                       , SimilarPrs
                       , EarlierThreads
                       , AdrIndex
                       ]

    it "has a reviewer read every kind but similar PRs, in the same order" $
        readBy ReviewerSlot
            `shouldBe` [PrBody, Risk, RepoRules, CodeContext, LinkedIssue, EarlierThreads, AdrIndex]

    it
        "has a verifier read the rules, earlier threads and the ADR index, never the PR body"
        $ readBy Verifier `shouldBe` [RepoRules, EarlierThreads, AdrIndex]

    it
        "requires every kind at gather but the ADR index, which a repo without ADRs never logs"
        $ filter (not . requiredAtGather) [minBound .. maxBound] `shouldBe` [AdrIndex]
