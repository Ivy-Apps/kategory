{- | A pair of the review eval as its @case.json@ (RFC 8259). Its other keys
are for its readers and for the seed of a trial's world.
-}
module Processes.Evals.View.ReviewCase (readReviewCase, reviewCaseProblems) where

import Data.Aeson (Object, (.:))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Processes.Evals.Data.Derived.Review (ReviewCase (..))
import Processes.Evals.Logic.ReviewGrade (namesBug)
import Processes.Evals.View.JsonObject (readObject)
import Shared.Stored.Codec (named)
import Shared.Stored.FilePath (parsePath)
import Shared.Stored.StepArtifact (NonBlank, nonBlankText, parseNonBlank)

-- | The case, or why the file is none.
readReviewCase :: ByteString -> Either Text ReviewCase
readReviewCase = readObject "case" $ \obj ->
    ReviewCase
        <$> (obj .: "files" >>= traverse (named "path" parsePath))
        <*> (obj .: "words" >>= traverse (named "word" parseNonBlank))
        <*> sentence obj "hit"
        <*> sentence obj "offTopic"

-- | Why the file is no case, or which of its two sentences its words grade wrong.
reviewCaseProblems :: ByteString -> [Text]
reviewCaseProblems = either pure misread . readReviewCase
  where
    misread case' =
        ["hit has none of the words" | not (named' case' case'.hit)]
            <> ["offTopic has one of the words" | named' case' case'.offTopic]
    named' case' = namesBug case' . nonBlankText

sentence :: Object -> Key -> Parser NonBlank
sentence obj key = obj .: key >>= named "sentence" parseNonBlank
