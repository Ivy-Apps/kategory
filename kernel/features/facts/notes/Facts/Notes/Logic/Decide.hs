{- | Whether a logged note, artifact, instruction or stopgap is taken. It judges
on replay too, not only before an append: an old run keeps the refusals it had.
-}
module Facts.Notes.Logic.Decide (decide) where

import Control.Monad (when)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (Movable (..), Refusal (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (Instruction (..))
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
    Retiered target tier -> case movableAt target of
        Nothing -> Left (UnknownItem target (Map.keys inForce))
        Just Free -> Right ()
        Just movable@(Bound bound)
            | tier `elem` tiersFor movable -> Right ()
            | otherwise -> Left (TierRefused target bound tier)
    Instructed instruction replaces ->
        for_ replaces $ \old ->
            when (Map.notMember old inForce) $
                Left (NoActiveInstruction old instruction.kind (Map.keys inForce))
    StopgapSet {} -> Right ()
    StopgapUnset _ _ -> Right ()
