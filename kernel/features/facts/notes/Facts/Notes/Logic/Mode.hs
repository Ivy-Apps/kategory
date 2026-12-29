-- | The autonomous mode among the instructions in force.
module Facts.Notes.Logic.Mode (
    autonomousNow,
    besidesMode,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (AutonomousInstruction),
 )
import Numeric.Natural (Natural)

-- | The seq of the mode's one line in force ("Facts.Notes.Logic.Evolve"): none while the mode is off.
autonomousNow :: Map Natural Instruction -> Maybe Natural
autonomousNow =
    fmap fst . Map.lookupMax . Map.filter ((== AutonomousInstruction) . (.kind))

{- | The instructions in force but the mode's line: its words name no
repository, and only a line of the mode or a rule replaces it.
-}
besidesMode :: Map Natural Instruction -> Map Natural Instruction
besidesMode = Map.filter ((/= AutonomousInstruction) . (.kind))
