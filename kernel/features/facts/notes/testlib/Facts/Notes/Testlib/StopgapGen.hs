-- | Generators of a stopgap's place and key.
module Facts.Notes.Testlib.StopgapGen (
    genStopgapAt,
    genStopgapKey,
    genStopgapKeyText,
    stopgapKey,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Stopgap (
    StopgapAt (..),
    StopgapKey,
    parseStopgapKey,
 )
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Testlib.IdGen (genTaskRef)
import Shared.Testlib.Spelled (spelled)

-- | A stopgap's place: the run's or a task's, under any valid key.
genStopgapAt :: Gen StopgapAt
genStopgapAt = StopgapAt <$> Gen.maybe genTaskRef <*> genStopgapKey

genStopgapKey :: Gen StopgapKey
genStopgapKey = Gen.mapMaybe parseStopgapKey genStopgapKeyText

{- | A key OpenTelemetry's naming allows: a letter, then letters and digits,
then segments each a delimiter and one or more letters and digits.
-}
genStopgapKeyText :: Gen Text
genStopgapKeyText = do
    first <- Gen.lower
    rest <- alnums 0
    segments <-
        Gen.list (Range.linear 0 3) ((<>) <$> Gen.element [".", "_"] <*> alnums 1)
    pure (Text.cons first rest <> mconcat segments)
  where
    alnums least = Gen.text (Range.linear least 5) (Gen.element (['a' .. 'z'] <> ['0' .. '9']))

-- | A stopgap key the test spells, which must be valid.
stopgapKey :: Text -> StopgapKey
stopgapKey = spelled "not a stopgap key" parseStopgapKey
