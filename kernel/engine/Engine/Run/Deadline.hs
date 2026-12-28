-- | A run's deadline, read from the environment's text.
module Engine.Run.Deadline (
    epochDeadline,
) where

import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Text.Read (readMaybe)

{- | A run's deadline from @REVIEW_DEADLINE@'s text: whole seconds since
the Unix epoch, digits only. Any other text is none, which @init@ refuses.
-}
epochDeadline :: Text -> Maybe UTCTime
epochDeadline raw
    -- readMaybe alone takes a sign and spaces.
    | Text.all isDigit raw =
        posixSecondsToUTCTime . fromInteger <$> readMaybe (Text.unpack raw)
    | otherwise = Nothing
