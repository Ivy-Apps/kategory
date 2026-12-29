-- | The command that logs the user's feedback, its arguments and help.
module Facts.Feedback.View.Command (
    feedbackInfo,
) where

import Facts.Feedback.Data.Stored.Event (FeedbackEvent (FedBack))
import Facts.Feedback.Data.Stored.Feedback (sentimentText)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.Arguments (parsedOr, sentence, textOption)
import Shared.Console (Failure)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.StepArtifact (parseNonBlank)

feedbackInfo :: ParserInfo (Either Failure FeedbackEvent)
feedbackInfo =
    Optparse.info
        ( ( \sentiment text ->
                FedBack
                    <$> parsedOr
                        ("--sentiment " <> sentiment)
                        ("a sentiment is " <> choices sentimentText)
                        (parseByName sentimentText sentiment)
                    <*> parsedOr
                        ("text " <> text)
                        "feedback is one line, not blank"
                        (parseNonBlank text)
          )
            <$> textOption
                "sentiment"
                (choices sentimentText)
                "how the user feels about the work"
            <*> sentence "<the user's words>"
        )
        ( Optparse.progDesc
            "Log the user's feedback, its sentiment and words: the run reads it nowhere"
            <> Optparse.forwardOptions
        )
