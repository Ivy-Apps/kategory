-- | The edits of a run's requirements, as @state requirement@ takes them.
module Facts.Requirements.Testlib.Edits (
    Edit (..),
    add,
    change,
    drop',
    plan,
    edited,
    lenient,
    taken,
    genEdit,
) where

import Control.Monad (foldM)
import Data.Either (fromRight)
import Data.List (mapAccumL)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Facts.Requirements.Data.Derived.State (
    Refusal,
    Requirements,
    empty,
    nextId,
 )
import Facts.Requirements.Data.Stored.Requirement (
    Requirement (..),
    Source (Plan),
 )
import Facts.Requirements.Logic.Decide (added, changed, dropped)
import Facts.Requirements.Testlib.RequirementGen (genRequirement)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Testlib.Spelled (requirementId, titled)
import Shared.Testlib.TextGen (genNonBlank)

-- | An edit as @state requirement@ takes it: an add takes the next id.
data Edit = Add Requirement | Change RequirementId NonBlank | Drop RequirementId
    deriving stock (Show)

add :: Text -> Edit
add = Add . plan

change :: Natural -> Text -> Edit
change n = Change (requirementId n) . titled

drop' :: Natural -> Edit
drop' = Drop . requirementId

-- | A requirement from the plan, of this text.
plan :: Text -> Requirement
plan = Requirement Plan . titled

-- | The requirements these edits leave, each one taken.
edited :: [Edit] -> Requirements
edited = fromRight (error "a test's edits are taken") . foldM apply empty

-- | The requirements these edits leave, a refused one skipped.
lenient :: [Edit] -> Requirements
lenient =
    foldl
        (\requirements edit -> fromRight requirements (apply requirements edit))
        empty

apply :: Requirements -> Edit -> Either Refusal Requirements
apply requirements = \case
    Add requirement -> added (nextId requirements) requirement requirements
    Change rid text -> changed rid text requirements
    Drop rid -> dropped rid requirements

-- | The edits taken, in order, each with the id free before it: a refused one is skipped.
taken :: [Edit] -> [(Edit, RequirementId)]
taken = catMaybes . snd . mapAccumL step empty
  where
    step requirements edit = case apply requirements edit of
        Right after -> (after, Just (edit, nextId requirements))
        Left _ -> (requirements, Nothing)

-- | Adds, changes and drops over ids R1 to R6, some never taken, some dropped.
genEdit :: Gen Edit
genEdit =
    Gen.frequency
        [ (3, Add <$> genRequirement)
        , (2, Change <$> genId <*> genNonBlank)
        , (2, Drop <$> genId)
        ]
  where
    genId = requirementId <$> Gen.integral (Range.linear 1 6)
