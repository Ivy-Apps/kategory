{- | The run's requirements as the log left them: each id's live requirement
at its version, or the tombstone of a dropped one, so its id stays taken.
-}
module Facts.Requirements.Data.Derived.State (
    Versioned (..),
    Entry (..),
    Requirements (..),
    empty,
    nextId,
    live,
    liveTexts,
    Refusal (..),
    liveAt,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Requirements.Data.Stored.Requirement (Requirement (..))
import Shared.Stored.RequirementId (RequirementId, Version, firstId, nextAfter)
import Shared.Stored.StepArtifact (NonBlank)

-- | A live requirement at its version.
data Versioned = Versioned {version :: Version, requirement :: Requirement}
    deriving stock (Eq, Show)

-- | An id's requirement, live or dropped: a dropped one only keeps its id taken.
data Entry = Live Versioned | Tombstone
    deriving stock (Eq, Show)

-- | The run's requirements by id, the dropped ones' tombstones among them.
newtype Requirements = Requirements (Map RequirementId Entry)
    deriving stock (Eq, Show)

empty :: Requirements
empty = Requirements Map.empty

{- | The id the next add takes: one past the highest ever taken, so no id
comes back, a dropped one's included.
-}
nextId :: Requirements -> RequirementId
nextId (Requirements entries) = case Map.lookupMax entries of
    Just (rid, _) -> nextAfter rid
    Nothing -> firstId

-- | The live requirements, by id.
live :: Requirements -> [(RequirementId, Versioned)]
live (Requirements entries) = [(rid, versioned) | (rid, Live versioned) <- Map.toAscList entries]

-- | Each live requirement's text, by its id, oldest first.
liveTexts :: Requirements -> [(RequirementId, NonBlank)]
liveTexts requirements =
    [(rid, versioned.requirement.text) | (rid, versioned) <- live requirements]

-- | Why a requirement's event is refused.
data Refusal
    = -- | No requirement has the id.
      Unknown RequirementId
    | -- | The id's requirement was dropped: it changes no more.
      Dropped RequirementId
    | {- | An add under an id taken already: the kernel allocates 'nextId', so
      only a log written by hand meets it.
      -}
      Taken RequirementId
    deriving stock (Eq, Show)

-- | The id's live requirement, or why it has none.
liveAt :: RequirementId -> Requirements -> Either Refusal Versioned
liveAt rid (Requirements entries) = case Map.lookup rid entries of
    Just (Live versioned) -> Right versioned
    Just Tombstone -> Left (Dropped rid)
    Nothing -> Left (Unknown rid)
