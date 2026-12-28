{- | The door of the review: its events, a decision's text made safe to show,
and the parts of a PR body another block is built with.
-}
module Facts.Review.Api (
    ReviewEvent (..),
    reviewEventType,
    bodyBytes,
    bodyLimit,
    collapsed,
    decisionText,
) where

import Facts.Review.Data.Stored.Event (ReviewEvent (..), reviewEventType)
import Facts.Review.Logic.Post (bodyBytes, bodyLimit)
import Facts.Review.View.Render (collapsed)
import Facts.Review.View.SafeText (decisionText)
