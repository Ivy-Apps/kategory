-- | The door of the review: its events, and a decision's text made safe to show.
module Facts.Review.Api (
    ReviewEvent (..),
    reviewEventType,
    decisionText,
) where

import Facts.Review.Data.Stored.Event (ReviewEvent (..), reviewEventType)
import Facts.Review.View.SafeText (decisionText)
