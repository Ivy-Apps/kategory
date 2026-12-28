module Facts.Review.Data.Stored.BodyKindSpec (spec) where

import Facts.Review.Data.Stored.BodyKind (
    BodyKind (..),
    Budget (..),
    Reader (..),
    readBy,
    requiredAtGather,
    sourceBudget,
 )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Facts.Review.Data.Stored.BodyKind" $ do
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
        "has a verifier read the PR body, the rules, earlier threads and the ADR index"
        $ readBy Verifier `shouldBe` [PrBody, RepoRules, EarlierThreads, AdrIndex]

    it
        "keeps a verifier's sources within the 12600 characters they had before the PR body"
        $ sourceBudget Verifier `shouldBe` Capped 12599

    it
        "requires every kind at gather but the ADR index, which a repo without ADRs never logs"
        $ filter (not . requiredAtGather) [minBound .. maxBound] `shouldBe` [AdrIndex]
