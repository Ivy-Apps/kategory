-- | Why a note is refused, in words.
module Facts.Notes.View.Refusal (
    ijsonRefusalText,
    noActiveInstruction,
    tierRefused,
    mergeRefused,
) where

import Data.Aeson.Key qualified as Key
import Data.Char (ord)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Derived.State (
    Bound (..),
    Movable (Bound),
    NoMerge (..),
 )
import Facts.Notes.Data.Stored.Instruction (
    InstructionKind (..),
    instructionKindText,
 )
import Facts.Notes.Logic.Tiers (tiersFor)
import Numeric (showHex)
import Numeric.Natural (Natural)
import Shared.Console (Failure, choose, refused)
import Shared.FixLine (Slot (..), commented, goOn, slot, slotName)
import Shared.Stored.Codec (IJsonRefusal (..), ijsonCap)
import Shared.Stored.Tier (Tier (Core), tierFlag, tierMeaning, tierText)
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
            ( (instructedAs kind `commented` "if it replaces none")
                :| [instructedAs kind <> " --replaces " <> tshow seq' | seq' <- inForce]
            )

-- | An instruction of this seq moved to a tier it may not take while it holds this.
tierRefused :: Natural -> NonEmpty Bound -> Tier -> Failure
tierRefused n bounds tier = case refusing of
    CurrentGoal ->
        refused
            moved
            (currentWhole <> ": it stays core until a new goal replaces it")
            ( instructedAs GoalInstruction
                <> " --replaces "
                <> tshow n
                    `commented` "if the user gave a new goal"
            )
    CurrentFleetGoal ->
        retiers (currentWhole <> ": it leaves only for the archive, once done")
    Rule ->
        retiers "an instruction in force is never archived: the run still follows it"
    Decided ->
        retiers "an answer or a ruling is never archived: the run still follows it"
    NewestPlan ->
        retiers
            "it is, or holds, the run's newest plan: it stays core until a newer one"
    NewestBrief ->
        retiers
            "it is, or holds, the run's newest brief: it stays core until a newer one"
    FirstMessage ->
        retiers
            "it is the user's first message, which a fresh agent reads whole: it stays core"
    MessageInCore ->
        retiers
            "it is, or holds, a message of the user's in core: that leaves only when merged under newer words"
  where
    -- The bound that refuses this tier: another may allow it.
    refusing =
        fromMaybe
            (NonEmpty.head bounds)
            (find (notElem tier . tiersFor . Bound . pure) bounds)
    -- The lowest tier first: a move refused is nearly always one down.
    retiers why = choose moved why . NonEmpty.reverse $ do
        allowed <- tiersFor (Bound bounds)
        pure (retiered n allowed `commented` tierMeaning allowed)
    moved = "item " <> tshow n <> " to " <> tierText tier
    currentWhole = "it is the run's current goal, which a fresh agent reads whole"

{- | A line that may not stand under another. The fix ranks a line core, which
every line may be: the target where the merge is then taken, else the line.
-}
mergeRefused :: Natural -> Natural -> NoMerge -> Failure
mergeRefused n target = \case
    UnknownTarget -> keeping "the run logged no live line at the target's seq"
    UnderItself -> keeping "a line never stands under itself"
    StaysWhole ->
        keeping
            "a fresh agent reads it whole, so it stands under no other line: merge the other one under it"
    InCircle -> lifting "the target stands under this line already"
    TargetUnsorted -> lifting "the target has no tier yet, and this line has one"
    TargetTooLow -> lifting "the target's tier is none this line may take"
  where
    keeping why = refused merge why (retiered n Core `commented` "to keep it on its own")
    lifting why = refused merge why (retiered target Core `commented` "then merge again")
    merge = "item " <> tshow n <> " under " <> tshow target

retiered :: Natural -> Tier -> Text
retiered n tier = Text.unwords ["state retier", tshow n, tierFlag tier]

instructedAs :: InstructionKind -> Text
instructedAs kind =
    Text.unwords
        ["state record instructed", instructionKindText kind, slot TextSlot]
