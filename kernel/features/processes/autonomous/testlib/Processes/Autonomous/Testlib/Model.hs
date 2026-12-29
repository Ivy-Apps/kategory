-- | A small model of the instructions in force in chief's run, and generators of what changes them.
module Processes.Autonomous.Testlib.Model (
    Model (..),
    Step (..),
    start,
    ran,
    stepped,
    genCommand,
    genSteps,
) where

import Data.Map.Strict qualified as Map
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Autonomous.Api
import Shared.Stored.Text (Verbatim)
import Shared.Testlib.TextGen (genVerbatim)

-- | The lines in force, and the seq the next line gets.
data Model = Model {inForce :: InForce, next :: Natural}
    deriving stock (Eq, Show)

data Step
    = Typed Command
    | -- | @state record instructed rule@, with its @--replaces@.
      RecordedRule Verbatim (Maybe Natural)
    deriving stock (Eq, Show)

-- | A run whose only lines hold these words: the user's goal at 1, then a rule at 2.
start :: Verbatim -> Model
start words' =
    Model
        { inForce = Map.fromList [(1, Line AnotherKind words'), (2, Line Rule words')]
        , next = 3
        }

stepped :: Model -> Step -> Model
stepped model = \case
    Typed command -> either (const model) (ran model command) (switched model.inForce command)
    RecordedRule words' replaces
        | all (`Map.member` model.inForce) replaces ->
            logged model (Line Rule words') replaces
        -- The run refuses to replace a line that is not in force.
        | otherwise -> model

-- | The model after an accepted command.
ran :: Model -> Command -> Outcome -> Model
ran model command = \case
    LogsMode replaces ->
        logged
            model {inForce = Map.filter ((/= TheMode) . (.kind)) model.inForce}
            (Line TheMode command.words)
            replaces
    LogsRule line -> logged model (Line Rule command.words) (Just line)
    AlreadyOn -> model
    AlreadyOff -> model

-- | A line logged, which retires the one it replaces.
logged :: Model -> Line -> Maybe Natural -> Model
logged model line replaces =
    Model
        { inForce =
            Map.insert model.next line (maybe id Map.delete replaces model.inForce)
        , next = model.next + 1
        }

genSteps :: Gen [Step]
genSteps =
    Gen.list (Range.constant 0 12) $
        Gen.frequency
            [ (3, Typed <$> genCommand)
            , (1, RecordedRule <$> genVerbatim <*> genReplaces)
            ]

genCommand :: Gen Command
genCommand = Command <$> Gen.enumBounded <*> genVerbatim <*> genReplaces

-- | None half the time, else a low number, so that many name a line in force.
genReplaces :: Gen (Maybe Natural)
genReplaces = Gen.choice [pure Nothing, Just <$> Gen.integral (Range.constant 1 6)]
