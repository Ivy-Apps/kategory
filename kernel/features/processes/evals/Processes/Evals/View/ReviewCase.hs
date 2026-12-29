{- | A pair of the review eval as its @case.json@ (RFC 8259). Its other keys
are for its readers and for the seed of a trial's world.
-}
module Processes.Evals.View.ReviewCase (readReviewCase) where

import Data.Aeson (Object, (.:))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Processes.Evals.Data.Derived.Review (ReviewCase (..))
import Processes.Evals.View.JsonObject (readObject)
import Shared.Stored.Codec (named)
import Shared.Stored.FilePath (parsePath)
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)

-- | The case, or why the file is none.
readReviewCase :: ByteString -> Either Text ReviewCase
readReviewCase = readObject "case" $ \obj ->
    ReviewCase
        <$> (obj .: "files" >>= traverse (named "path" parsePath))
        <*> (obj .: "words" >>= traverse (named "word" parseNonBlank))
        <*> sentence obj "hit"
        <*> sentence obj "offTopic"

sentence :: Object -> Key -> Parser NonBlank
sentence obj key = obj .: key >>= named "sentence" parseNonBlank
