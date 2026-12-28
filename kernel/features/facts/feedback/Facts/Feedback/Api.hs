-- | The door of feedback: its events, and how the log holds them.
module Facts.Feedback.Api (
    FeedbackEvent (..),
    feedbackEventType,
    feedbackEventData,
    feedbackEventReaders,
) where

import Facts.Feedback.Data.Stored.Codec (
    feedbackEventData,
    feedbackEventReaders,
 )
import Facts.Feedback.Data.Stored.Event (FeedbackEvent (..), feedbackEventType)
