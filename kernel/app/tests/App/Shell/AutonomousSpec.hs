{- | The switch of the autonomous mode on a real run: the lines in force are
the ones the library's model says.
-}
module App.Shell.AutonomousSpec (spec) where

import App.Shell (linesInForce, modeSwitch)
import Control.Monad (foldM_)
import Data.List.NonEmpty (NonEmpty (..))
import Engine.Run.Stored.Event (EngineEvent (Started), Start (..))
import Facts.Notes.Api (NoteEvent (Instructed))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (GoalInstruction, RuleInstruction),
 )
import Hedgehog (PropertyT, annotateShow, evalEither, forAll, (===))
import Numeric.Natural (Natural)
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
    describe "the switch of the autonomous mode, on chief's run"
        $ it "leaves the lines in force that the model says, after any commands and rules"
            . hedgehog
        $ do
            words' <- forAll genVerbatim
            steps <- forAll genSteps
            foldM_ bothStepped (Model.start words', chiefsRun words') steps

-- | One step on the model and on the run, which then hold the same lines.
bothStepped :: (Model, RunState) -> Step -> PropertyT IO (Model, RunState)
bothStepped (model, run) step = do
    annotateShow (step, model)
    run' <- maybe (pure run) logged (lineOf step)
    linesInForce run' === model'.inForce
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
