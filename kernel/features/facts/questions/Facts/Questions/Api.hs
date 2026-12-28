-- | The door of the questions: their events, and how the log holds them.
module Facts.Questions.Api (
    QuestionEvent (..),
    questionEventType,
    questionEventData,
    questionEventReaders,
) where

import Facts.Questions.Data.Stored.Codec (
    questionEventData,
    questionEventReaders,
 )
import Facts.Questions.Data.Stored.Event (QuestionEvent (..), questionEventType)
