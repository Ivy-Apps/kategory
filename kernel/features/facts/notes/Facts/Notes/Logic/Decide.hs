{- | Whether a logged note, artifact, instruction or stopgap is taken. It judges
on replay too, not only before an append: an old run keeps the refusals it had.
-}
module Facts.Notes.Logic.Decide (decide) where

import Control.Monad (unless)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (Movable (..), Refusal (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Notes.Data.Stored.Retier (Retier (..))
import Facts.Notes.Logic.Mode (besidesMode)
import Facts.Notes.Logic.Tiers (tiersFor)
import Numeric.Natural (Natural)

{- | Given what the line at a seq is to a retier, if it is live, and the
instructions in force.
-}
decide ::
    (Natural -> Maybe Movable) ->
    Map Natural Instruction ->
    NoteEvent ->
    Either Refusal ()
decide movableAt inForce = \case
    ArtifactLogged {} -> Right ()
    Noted {} -> Right ()
    Retiered target retier -> case retier of
        Ranked tier _ -> ranks target tier
        Fixed tier _ -> ranks target tier
        MergedUnder _ -> Right ()
    Instructed instruction replaces ->
        for_ replaces $ \old ->
            unless (Map.member old (replaceable instruction.kind)) $
                Left (NoActiveInstruction old instruction.kind (Map.keys others))
    StopgapSet {} -> Right ()
    StopgapUnset _ _ -> Right ()
    UserMessage _ -> Right ()
    FactLogged _ -> Right ()
  where
    ranks target tier = case movableAt target of
        Nothing -> Left (UnknownItem target (Map.keys inForce))
        Just Free -> Right ()
        Just movable@(Bound bound)
            | tier `elem` tiersFor movable -> Right ()
            | otherwise -> Left (TierRefused target bound tier)
    others = besidesMode inForce
    replaceable = \case
        AutonomousInstruction -> inForce
        -- What turns the mode off: the user's rule in its place.
        RuleInstruction -> inForce
        GoalInstruction -> others
        ScopeInstruction -> others
        PermissionInstruction -> others
