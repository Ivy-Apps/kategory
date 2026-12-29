-- | @chief autonomous@: the switch of the autonomous mode.
module App.Shell.Autonomous (
    chiefSwitchesMode,
    modeSwitch,
    linesInForce,
) where

import App.Shell.ChiefLog (onChiefLog)
import App.Shell.Commit (Loaded (..), loggedAll)
import App.Shell.Program (Shell)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.Text (Text)
import Effectful (Eff)
import Facts.Notes.Api (Instruction (..), InstructionKind (..), NoteEvent (..))
import Processes.Autonomous.Api qualified as Autonomous
import Run.Event (Event (..), Source (..))
import Run.State (RunState (..))
import Shared.Console (Exit (..), Failure (..))

-- | @state chief autonomous@: the user's words logged as what they switch the mode to.
chiefSwitchesMode ::
    (Shell es) => Autonomous.Command -> Eff es (Either Failure Text)
chiefSwitchesMode command = onChiefLog $ \stamp run _ ->
    let before = linesInForce run.state
     in case modeSwitch before command of
            Left refusal -> ([], Left (switchRefused before command refusal))
            Right (done, event) ->
                fmap (switchedText done . snd)
                    <$> loggedAll stamp run (map (Cli,) (toList event))
  where
    switchedText done after =
        Autonomous.outcomeText (linesInForce after.state) command done

-- | What the command does to the mode, and the line it logs, if any.
modeSwitch ::
    Autonomous.InForce ->
    Autonomous.Command ->
    Either Autonomous.Refusal (Autonomous.Outcome, Maybe Event)
modeSwitch inForce command =
    Autonomous.switched inForce command <&> \done -> (done, lineFor done)
  where
    lineFor = \case
        Autonomous.LogsMode replaces -> Just (said AutonomousInstruction replaces)
        Autonomous.LogsRule mode -> Just (said RuleInstruction (Just mode))
        Autonomous.AlreadyOn -> Nothing
        Autonomous.AlreadyOff -> Nothing
    said kind = OfNote . Instructed (Instruction kind command.words Nothing)

-- | The user's instructions in force, as the switch of the mode reads them.
linesInForce :: RunState -> Autonomous.InForce
linesInForce state = switchLine <$> state.instructions
  where
    switchLine (Instruction kind text _) = Autonomous.Line (switchKind kind) text
    switchKind = \case
        AutonomousInstruction -> Autonomous.TheMode
        RuleInstruction -> Autonomous.Rule
        GoalInstruction -> Autonomous.AnotherKind
        ScopeInstruction -> Autonomous.AnotherKind
        PermissionInstruction -> Autonomous.AnotherKind

switchRefused ::
    Autonomous.InForce -> Autonomous.Command -> Autonomous.Refusal -> Failure
switchRefused inForce command refusal =
    Failure
        BadInput
        "autonomous mode"
        (Autonomous.refusalWhy refusal)
        (Autonomous.fixTexts inForce command refusal)
