{- | The door of feedback: what the user said of a run. The log keeps it for the
reports; no run reads its own.
-}
module Facts.Feedback.Api (
    -- * Events
    FeedbackEvent (..),
    feedbackEventType,
    feedbackEventData,
    feedbackEventReaders,

    -- * Feedback
    Sentiment (..),
    sentimentText,

    -- * Commands
    feedbackInfo,
) where

import Facts.Feedback.Data.Stored.Codec (
    feedbackEventData,
    feedbackEventReaders,
 )
import Facts.Feedback.Data.Stored.Event (FeedbackEvent (..), feedbackEventType)
import Facts.Feedback.Data.Stored.Feedback (Sentiment (..), sentimentText)
import Facts.Feedback.View.Command (feedbackInfo)
