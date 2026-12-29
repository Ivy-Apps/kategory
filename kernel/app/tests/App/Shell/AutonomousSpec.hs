{- | The switch of the autonomous mode on a real run: the lines in force are
the ones the library's model says.
-}
module App.Shell.AutonomousSpec (spec) where

import App.Shell.Autonomous (linesInForce, modeSwitch)
import Control.Monad (foldM, foldM_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Engine.Run.Stored.Event (EngineEvent (Started), Start (..))
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (GoalInstruction, RuleInstruction),
    NoteEvent (Instructed),
 )
import Hedgehog (
    PropertyT,
    annotateShow,
    assert,
    cover,
    evalEither,
    forAll,
    (===),
 )
import Numeric.Natural (Natural)
import Processes.Autonomous.Api (
    Command (..),
    Kind (TheMode),
    Line (..),
    Turn (Off),
 )
import Processes.Autonomous.Testlib.Model (
    Model (..),
    Step (..),
    genSteps,
    stepped,
 )
import Processes.Autonomous.Testlib.Model qualified as Model
import Run.Event (Event (OfEngine, OfNote))
import Run.Fold (Append (..), append)
import Run.State (RunState)
import Run.Testlib.LogLines (line, logOf, start)
import Run.Testlib.RunGen (fleetGraph, replayedOn)
import Shared.Stored.FlowName (LedFlow (Fleet))
import Shared.Stored.StepArtifact (RunFlow (Leads))
import Shared.Stored.Text (Verbatim)
import Shared.Testlib.TextGen (genVerbatim)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe
        "the switch of the autonomous mode, on chief's run, after any commands and rules"
        $ do
            it "leaves the lines in force that the model says" . hedgehog $ do
                words' <- forAll genVerbatim
                steps <- forAll genSteps
                foldM_ sameLines (started words') steps

            it "leaves at most one line of the mode in force, and none after off" . hedgehog $ do
                words' <- forAll genVerbatim
                steps <- forAll genSteps

                before' <- foldM bothStepped (started words') steps
                (_, off) <- bothStepped before' (Typed (Command Off words' Nothing))

                let modeLines = length . Map.filter ((== TheMode) . (.kind)) . linesInForce
                    lines' = modeLines (snd before')
                cover 20 "on" (lines' > 0)
                assert (lines' <= 1)
                modeLines off === 0
  where
    started words' = (Model.start words', chiefsRun words')
    sameLines before' step = do
        after@(model, run) <- bothStepped before' step
        linesInForce run === model.inForce
        pure after

-- | One step on the model and on the run.
bothStepped :: (Model, RunState) -> Step -> PropertyT IO (Model, RunState)
bothStepped (model, run) step = do
    annotateShow (step, model)
    run' <- maybe (pure run) logged (lineOf step)
    pure (model', run')
  where
    model' = stepped model step
    lineOf = \case
        Typed command -> either (const Nothing) snd (modeSwitch model.inForce command)
        RecordedRule words' replaces
            | model' == model -> Nothing
            | otherwise -> Just (said RuleInstruction words' replaces)
    logged event =
        evalEither (append fleetGraph run (line model.next event)) >>= \case
            Appended next' -> pure next'
            AlreadyLogged -> fail "the run holds the line already"

-- | Chief's run as 'Model.start' has it: the goal at 1, a rule at 2.
chiefsRun :: Verbatim -> RunState
chiefsRun words' =
    replayedOn fleetGraph . logOf $
        OfEngine (Started start {flow = Leads Fleet})
            :| [ said GoalInstruction words' Nothing
               , said RuleInstruction words' Nothing
               ]

said :: InstructionKind -> Verbatim -> Maybe Natural -> Event
said kind words' = OfNote . Instructed (Instruction kind words' Nothing)
