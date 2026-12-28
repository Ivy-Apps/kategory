-- | The door of the review: its events.
module Facts.Review.Api (
    ReviewEvent (..),
    reviewEventType,
) where

import Facts.Review.Data.Stored.Event (ReviewEvent (..), reviewEventType)
