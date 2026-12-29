-- | The door of the pr-review flow: a review of any pull request, run by CI.
module Flows.Review.Api (
    PrReviewS,
    prReview,
) where

import Flows.Review.Logic.Flow (PrReviewS, prReview)
