-- | What the user told a run to keep to.
module Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    About (..),
    InstructionKind (..),
    instructionKindText,
) where

import Data.Text (Text)
import Shared.Stored.QId (QId)
import Shared.Stored.Reply (Reply)
import Shared.Stored.Text (Verbatim)

{- | What the user told the run to keep to, of this kind, in the user's own
words, and the question it is about, if chief relayed it as a reply to one.
Only a rule is about a question: the decoder refuses any other kind.
-}
data Instruction = Instruction
    { kind :: InstructionKind
    , text :: Verbatim
    , about :: Maybe About
    }
    deriving stock (Eq, Show)

-- | The question the user's words are about, and the reply they give it.
data About = About {question :: QId, reply :: Reply}
    deriving stock (Eq, Show)

-- | What an instruction sets: the run's goal, its scope, a rule to keep, a permission, or the autonomous mode.
data InstructionKind
    = GoalInstruction
    | ScopeInstruction
    | RuleInstruction
    | PermissionInstruction
    | -- | Chief answers for the user while it is in force. Only chief's own command logs it.
      AutonomousInstruction
    deriving stock (Bounded, Enum, Eq, Show)

-- | An instruction's kind, as the commands and the log spell it.
instructionKindText :: InstructionKind -> Text
instructionKindText = \case
    GoalInstruction -> "goal"
    ScopeInstruction -> "scope"
    RuleInstruction -> "rule"
    PermissionInstruction -> "permission"
    AutonomousInstruction -> "autonomous"
