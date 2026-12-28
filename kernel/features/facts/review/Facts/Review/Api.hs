-- | What the rest of the kernel may use of the review.
module Facts.Review.Api (
    bodyBytes,
    bodyLimit,
    collapsed,
    decisionText,
) where

import Facts.Review.Logic.Post (bodyBytes, bodyLimit)
import Facts.Review.View.Render (collapsed)
import Facts.Review.View.SafeText (decisionText)
