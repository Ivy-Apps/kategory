-- | The door of the questions: their events, who decided an answer, and a reply's words.
module Facts.Questions.Api (
    QuestionEvent (..),
    questionEventType,
    Decider (..),
    replyWords,
) where

import Facts.Questions.Data.Stored.Decider (Decider (..))
import Facts.Questions.Data.Stored.Event (QuestionEvent (..), questionEventType)
import Facts.Questions.Data.Stored.Question (replyWords)
