-- | What a run keeps in mind beside its work, as the log left it.
module Facts.Notes.Data.Derived.State (
    Notes (..),
    Stopgap (..),
    Movable (..),
    Bound (..),
    Refusal (..),
) where

import Data.Map.Strict (Map)
import Facts.Notes.Data.Stored.Instruction (Instruction, InstructionKind)
import Facts.Notes.Data.Stored.Stopgap (StopgapAt)
import Numeric.Natural (Natural)
import Shared.Stored.Codec (IJson)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Tier (Tier)

data Notes = Notes
    { tiers :: Map Natural Tier
    -- ^ The tier of each live note, artifact and instruction in force, by its line's seq.
    , instructions :: Map Natural Instruction
    {- ^ The user's instructions in force, by the seq that logged each: one replaced is gone.
    At most one is the autonomous mode's.
    -}
    , stopgaps :: Map StopgapAt Stopgap
    -- ^ Each stopgap in force, its newest value.
    }
    deriving stock (Eq, Show)

{- | A stopgap in force: the seq of the @stopgap_set@ line that set it, its
value and why it was set. The seq is the store's row id (#552 s9, D2).
-}
data Stopgap = Stopgap {seq :: Natural, value :: IJson, reason :: NonBlank}
    deriving stock (Eq, Show)

-- | What a live line of a run is to a retier.
data Movable
    = -- | A note, a file or a link, or a past goal of a fleet run: it takes any tier.
      Free
    | Bound Bound
    deriving stock (Eq, Ord, Show)

-- | A line kept from a tier.
data Bound
    = -- | An instruction in force that is no goal, or a past goal of any run but a fleet's.
      Rule
    | -- | A fleet run's newest goal in force that is not archived.
      CurrentFleetGoal
    | -- | The current goal of any run but a fleet's.
      CurrentGoal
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
      TierRefused Natural Bound Tier
    deriving stock (Eq, Show)
