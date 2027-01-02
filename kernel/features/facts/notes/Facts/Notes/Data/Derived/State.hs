-- | What a run keeps in mind beside its work, as the log left it.
module Facts.Notes.Data.Derived.State (
    Notes (..),
    Memory (..),
    Item (..),
    Captured (..),
    Place (..),
    Stopgap (..),
    Movable (..),
    Bound (..),
    Refusal (..),
    NoMerge (..),
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Facts.Notes.Data.Stored.Fact (Fact)
import Facts.Notes.Data.Stored.Instruction (Instruction, InstructionKind)
import Facts.Notes.Data.Stored.Message (Message)
import Facts.Notes.Data.Stored.Stopgap (StopgapAt)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (FileKind)
import Shared.Stored.Codec (IJson)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Text (Verbatim)
import Shared.Stored.Tier (Tier)

data Notes = Notes
    { memory :: Memory
    , instructions :: Map Natural Instruction
    {- ^ The user's instructions in force, by the seq that logged each: one replaced is gone.
    At most one is the autonomous mode's.
    -}
    , stopgaps :: Map StopgapAt Stopgap
    -- ^ Each stopgap in force, its newest value.
    }
    deriving stock (Eq, Show)

{- | What a fresh agent may be handed, and where each line of it stands. A
message or a fact with no place is unsorted: 'Facts.Notes.Logic.Places.unsorted'.
-}
data Memory = Memory
    { items :: Map Natural Item
    -- ^ Each live line but the instructions, by its seq, as it was logged.
    , places :: Map Natural Place
    -- ^ The place of each item and of each instruction in force, by its line's seq.
    , fixes :: Map Natural Verbatim
    -- ^ The newest fixed text of a line, by its seq. Its first words stay in the line.
    }
    deriving stock (Eq, Show)

-- | What a line that is no instruction holds.
data Item
    = -- | A note or a URL.
      Plain
    | File FileKind
    | -- | An answer from above or a ruling of the run's own.
      Decision
    | Captured Captured
    deriving stock (Eq, Show)

-- | What the kernel logs without a tier, so an agent has to sort it.
data Captured = Said Message | Found Fact
    deriving stock (Eq, Show)

-- | Where a line stands.
data Place
    = Own Tier
    | -- | Under the line of this seq, whose tier it has.
      Under Natural
    deriving stock (Eq, Show)

{- | A stopgap in force: the seq of the @stopgap_set@ line that set it, its
value and why it was set. The seq is the store's row id (#552 s9, D2).
-}
data Stopgap = Stopgap {seq :: Natural, value :: IJson, reason :: NonBlank}
    deriving stock (Eq, Show)

-- | What a live line of a run is to a retier.
data Movable
    = -- | It takes any tier.
      Free
    | -- | By what it is itself, then by what stands under it.
      Bound (NonEmpty Bound)
    deriving stock (Eq, Ord, Show)

-- | A line kept from a tier.
data Bound
    = -- | An instruction in force that is no goal, or a past goal of any run but a fleet's.
      Rule
    | -- | A fleet run's newest goal in force that is not archived.
      CurrentFleetGoal
    | -- | The current goal of any run but a fleet's.
      CurrentGoal
    | -- | An answer or a ruling.
      Decided
    | -- | The newest file of kind plan. A design has no kind of its own.
      NewestPlan
    | -- | The newest file of kind brief.
      NewestBrief
    | -- | What the user said to start the run, kept only where it is not the goal's own words.
      FirstMessage
    | -- | A user's message that is in core: it leaves only under newer words.
      MessageInCore
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Why a note's event is refused.
data Refusal
    = {- | A @replaces@ naming a seq with no instruction in force, or the
      autonomous mode's, which only a rule or a newer mode line replaces. The
      seq, the new instruction's kind, and the seqs of those in force but the
      mode's: a mistyped seq must not end it.
      -}
      NoActiveInstruction Natural InstructionKind [Natural]
    | {- | A @retiered@ naming a seq that logged no live note or artifact and no
      instruction in force. Then the seqs of the instructions in force.
      -}
      UnknownItem Natural [Natural]
    | -- | A @retiered@ of the line at this seq to a tier 'Facts.Notes.Logic.Tiers.tiersFor' does not let it take.
      TierRefused Natural (NonEmpty Bound) Tier
    | -- | The line at the first seq may not stand under the one at the second.
      MergeRefused Natural Natural NoMerge
    deriving stock (Eq, Show)

-- | Why one line may not stand under another.
data NoMerge
    = UnknownTarget
    | UnderItself
    | -- | The target stands under the line already.
      InCircle
    | -- | A fresh agent reads the line whole, never as a part of another.
      StaysWhole
    | -- | The line has a tier and the target none yet.
      TargetUnsorted
    | -- | The target's tier is none the line may take.
      TargetTooLow
    deriving stock (Eq, Show, Enum, Bounded)
