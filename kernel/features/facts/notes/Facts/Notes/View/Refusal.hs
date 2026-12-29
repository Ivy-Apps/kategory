-- | Why a note is refused, in words.
module Facts.Notes.View.Refusal (
    ijsonRefusalText,
) where

import Data.Aeson.Key qualified as Key
import Data.Char (ord)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric (showHex)
import Shared.FixLine (Slot (..), slotName)
import Shared.Stored.IJson (IJsonRefusal (..), ijsonCap)
import Shared.Stored.Words (tshow)

-- | Why a stopgap's value is refused, and what to do instead.
ijsonRefusalText :: IJsonRefusal -> Text
ijsonRefusalText = \case
    NotJson why -> "the value is no JSON text, or holds a lone surrogate: " <> Text.strip why
    RepeatedKey key -> "an object repeats the key " <> Key.toText key <> ": keep one"
    BigInteger _ ->
        "an integer past 2^53-1, which not every JSON reader reads exactly: quote it as a string"
    OutOfRange _ -> "a number past a double's range: quote it as a string"
    Noncharacter c ->
        "a key or string holds the noncharacter U+"
            <> (Text.justifyRight 4 '0' . Text.toUpper . Text.pack $ showHex (ord c) "")
            <> ", which I-JSON forbids: drop it"
    TopLevelNull ->
        "the value is null: to clear the key, state record stopgap <key> --unset --reason "
            <> slotName WhySlot
    OverCap octets ->
        "the value takes "
            <> tshow octets
            <> " octets, past the cap of "
            <> tshow ijsonCap
            <> ": keep a stopgap small"
