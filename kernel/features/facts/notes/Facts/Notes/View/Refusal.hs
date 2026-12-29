-- | Why a note is refused, in words.
module Facts.Notes.View.Refusal (
    ijsonRefusalText,
    noActiveInstruction,
) where

import Data.Aeson.Key qualified as Key
import Data.Char (ord)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Instruction (
    InstructionKind (..),
    instructionKindText,
 )
import Numeric (showHex)
import Numeric.Natural (Natural)
import Shared.Console (Failure, choose)
import Shared.FixLine (Slot (..), commented, goOn, slot, slotName)
import Shared.Stored.Codec (IJsonRefusal (..), ijsonCap)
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

-- | An instruction of this kind that replaces a seq with none in force, these being in force.
noActiveInstruction :: Natural -> InstructionKind -> [Natural] -> Failure
noActiveInstruction n kind inForce =
    choose
        ("the replaced instruction " <> tshow n)
        "the run logged no instruction in force at this seq that this one may replace: none, one replaced already, or the autonomous mode's, which only a rule or a newer line of the mode replaces"
        $ case kind of
            AutonomousInstruction -> pure goOn
            GoalInstruction -> replacing
            ScopeInstruction -> replacing
            RuleInstruction -> replacing
            PermissionInstruction -> replacing
  where
    replacing =
        NonEmpty.reverse
            ( (instructed `commented` "if it replaces none")
                :| [instructed <> " --replaces " <> tshow seq' | seq' <- inForce]
            )
    instructed =
        "state record instructed "
            <> instructionKindText kind
            <> " "
            <> slot TextSlot
