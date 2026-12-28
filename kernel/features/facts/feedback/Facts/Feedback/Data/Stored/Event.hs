-- | What a run logs of the user's feedback.
module Facts.Feedback.Data.Stored.Event (
    FeedbackEvent (..),
    feedbackEventType,
) where

import Data.Text (Text)
import Facts.Feedback.Data.Stored.Feedback (Sentiment)
import Shared.Stored.StepArtifact (NonBlank)

data FeedbackEvent
    = -- | The user's feedback, its sentiment and words (@state feedback@): logged only, the fold ignores it.
      FedBack Sentiment NonBlank
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
feedbackEventType :: FeedbackEvent -> Text
feedbackEventType = \case
    FedBack _ _ -> "feedback"
