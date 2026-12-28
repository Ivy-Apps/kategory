-- | How the log writes feedback's events and reads them back.
module Facts.Feedback.Data.Stored.Codec (
    feedbackEventData,
    feedbackEventReaders,
) where

import Data.Aeson (Object, (.:), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Facts.Feedback.Data.Stored.Event (FeedbackEvent (..))
import Facts.Feedback.Data.Stored.Feedback (sentimentText)
import Shared.Stored.Codec (nonBlankAt)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.StepArtifact (named)
import Shared.Stored.StepArtifact qualified as Artifact

feedbackEventData :: FeedbackEvent -> Series
feedbackEventData = \case
    FedBack sentiment text ->
        "sentiment" .= sentimentText sentiment <> "text" .= Artifact.nonBlankText text

feedbackEventReaders :: [(Text, Object -> Parser FeedbackEvent)]
feedbackEventReaders =
    [ {- The @feedback@ shape changes v1 in place, as @refused@'s @code@ does:
      no store with the older shape shipped.
      -}

        ( "feedback"
        , \obj ->
            FedBack
                <$> (obj .: "sentiment" >>= named "sentiment" (parseByName sentimentText))
                <*> nonBlankAt "text" obj
        )
    ]
