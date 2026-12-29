-- | Who decided an answer, and on what proof.
module Facts.Questions.Data.Stored.Decider (
    Decider (..),
    isUsersWord,
    Proof (..),
    ProofSource (..),
) where

import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Line, Path)
import Shared.Stored.Id (RunId)
import Shared.Stored.PlanFile (PlanFile)
import Shared.Stored.Quote (Quote)
import Shared.Stored.StepArtifact (Repo (..), Sha (..))
import Shared.Stored.Text (Verbatim)

-- | Who decided an answer, whoever wrote it down.
data Decider
    = -- | Given in the run's own session, or handed down by its parent run: not relayed by chief.
      InAgentSession
    | -- | The user, through chief, in these words.
      UserSaid Verbatim
    | -- | Chief on its own, on this proof.
      ByProof Proof
    deriving stock (Eq, Show)

-- | Whether the decision counts as the user's word: every one does but chief's own.
isUsersWord :: Decider -> Bool
isUsersWord = \case
    InAgentSession -> True
    UserSaid _ -> True
    ByProof _ -> False

{- | Why chief may answer for the user: a quote of the user's from a source,
and the opinion chief asked for. The run is stored once, so the source and
the opinion are never of two runs.
-}
data Proof = Proof
    { chief :: RunId
    , foundIn :: ProofSource
    -- ^ Not @source@: that is the 'Envelope' field.
    , quote :: Quote
    , opinion :: Maybe Natural
    -- ^ The seq of the opinion's line in chief's run. None: a permission carried it.
    }
    deriving stock (Eq, Show)

-- | Where a proof's quote stands.
data ProofSource
    = -- | The 'Instructed' line at this seq of chief's run.
      InstructedLine Natural
    | {- | The permission line at this seq of chief's run, for a plan's confirm,
      with the plan file as it was when the answer was recorded.
      -}
      PermittedPlan Natural PlanFile
    | -- | A line of a file, as the repo holds it at this commit.
      RepoFile Repo Sha Path Line
    deriving stock (Eq, Show)
