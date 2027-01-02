{- | Whether a logged note, artifact, instruction or stopgap is taken. It judges
on replay too, not only before an append: an old run keeps the refusals it had.
-}
module Facts.Notes.Logic.Decide (decide) where

import Control.Monad (unless)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (
    Memory (..),
    Movable (..),
    NoMerge (..),
    Notes (..),
    Refusal (..),
 )
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Notes.Data.Stored.Retier (Retier (..))
import Facts.Notes.Logic.Mode (besidesMode)
import Facts.Notes.Logic.Places (standingUnder, tierAt)
import Facts.Notes.Logic.Tiers (staysWhole, tiersFor)
import Numeric.Natural (Natural)

-- | Given what the line at a seq is to a retier, if it is live, and the run's notes.
decide ::
    (Natural -> Maybe Movable) ->
    Notes ->
    NoteEvent ->
    Either Refusal ()
decide movableAt notes = \case
    ArtifactLogged {} -> Right ()
    Noted {} -> Right ()
    Retiered target retier -> case retier of
        Ranked tier _ -> ranks target tier
        Fixed tier _ -> ranks target tier
        MergedUnder target' -> merges target target'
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
        Just movable@(Bound bounds)
            | tier `elem` tiersFor movable -> Right ()
            | otherwise -> Left (TierRefused target bounds tier)
    merges n target = case (movableAt n, movableAt target) of
        (Nothing, _) -> Left (UnknownItem n (Map.keys inForce))
        (Just _, Nothing) -> no UnknownTarget
        (Just movable, Just _)
            | n == target -> no UnderItself
            | staysWhole movable -> no StaysWhole
            | target `elem` standingUnder notes.memory n -> no InCircle
            | otherwise -> case (tierAt notes.memory n, tierAt notes.memory target) of
                (_, Just tier)
                    | tier `elem` tiersFor movable -> Right ()
                    | otherwise -> no TargetTooLow
                (Nothing, Nothing) -> Right ()
                (Just _, Nothing) -> no TargetUnsorted
      where
        no = Left . MergeRefused n target
    inForce = notes.instructions
    others = besidesMode inForce
    replaceable = \case
        AutonomousInstruction -> inForce
        -- What turns the mode off: the user's rule in its place.
        RuleInstruction -> inForce
        GoalInstruction -> others
        ScopeInstruction -> others
        PermissionInstruction -> others
