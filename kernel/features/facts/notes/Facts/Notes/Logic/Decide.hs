{- | Whether a logged note, artifact, instruction or stopgap is taken. It judges
on replay too, not only before an append: an old run keeps the refusals it had.
-}
module Facts.Notes.Logic.Decide (decide) where

import Control.Monad (unless)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (Notes (..), Refusal (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Notes.Logic.Mode (besidesMode)
import Numeric.Natural (Natural)
import Shared.Stored.Tier (Tier (Archive))

-- | The seqs are the goals the run may archive though they have no tier yet.
decide :: [Natural] -> Notes -> NoteEvent -> Either Refusal ()
decide goals notes = \case
    ArtifactLogged {} -> Right ()
    Noted {} -> Right ()
    Retiered target tier ->
        unless
            (Map.member target notes.tiers || (tier == Archive && target `elem` goals))
            $ Left (UnknownItem target)
    Instructed instruction replaces ->
        for_ replaces $ \old ->
            unless (Map.member old (replaceable instruction.kind)) $
                Left (NoActiveInstruction old instruction.kind (Map.keys others))
    StopgapSet {} -> Right ()
    StopgapUnset _ _ -> Right ()
  where
    others = besidesMode notes.instructions
    replaceable = \case
        AutonomousInstruction -> notes.instructions
        -- What turns the mode off: the user's rule in its place.
        RuleInstruction -> notes.instructions
        GoalInstruction -> others
        ScopeInstruction -> others
        PermissionInstruction -> others
