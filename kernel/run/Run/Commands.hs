{- | The command lines a fix or an advice names: each form once, with a slot for
what only the agent knows. Also the events of a review a rule and its fix name.
-}
module Run.Commands (
    voidCommand,
    resumeInit,
    reopenInit,
    reviveForm,
    tellForm,
    tellLine,
    tellToStop,
    hungAfter,
    itemFlag,
    failedHandback,
    failedCommand,
    questionInRun,
    relayForm,
    relayOtherForm,
    reviewPlanDone,
    ownersDone,
    triageDone,
) where

import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Engine.Graph.Step (EventName, builtEvent)
import Facts.Review.Api (Outcome (..), Sing (..))
import Run.Strictness (Strictness (..))
import Shared.FixLine (Slot (..), commented, slot, slotName)
import Shared.Show (spanText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (shellWord)

-- | @state void@ of the line with this seq, its why a slot.
voidCommand :: Text -> Text
voidCommand line = "state void " <> line <> " " <> slot WhySlot

-- | A question and the root run it goes to, where a code alone does not tell it.
questionInRun :: QId -> RunId -> Text
questionInRun qid root = qidText qid <> " in run " <> runIdText root

-- | An answer through chief to the question named so, as a fix line shows it.
relayForm :: Text -> Text
relayForm question =
    "state answer \""
        <> question
        <> " "
        <> slotName AnswerSlot
        <> "\""
        <> saidWords

-- | 'relayForm' for a reply taken whole: what looks like another question's name is part of it.
relayOtherForm :: Text -> Text
relayOtherForm question =
    ("state answer " <> question <> " --other " <> slot AnswerSlot <> saidWords)
        `commented` "when the name is part of the answer"

saidWords :: Text
saidWords = " --said \"<the user's words>\""

{- | The init that takes the run over from any worktree and binds the session
that runs it: only init's output binds (the @bind@ hook). The run goes on in
its own worktree while that stands, and init prints the @cd@ there; one
whose worktree is gone moves to the caller's (#719), save a child's own
worktree under the state home: init refuses it and says how to add it back.
-}
resumeInit :: RunId -> Text
resumeInit run = "state init --resume " <> runIdText run

-- | 'resumeInit' of a stopped run, which it reopens saying why: the why a shell word.
reopenInit :: RunId -> Text -> Text
reopenInit run why = resumeInit run <> " --reopen " <> why

{- | Chief's command that starts a new session for a run whose own is dead, or
that chief closed: by its id, or a placeholder for one. About an item by its
handle if there is one.
-}
reviveForm :: Text -> Maybe Text -> Text
reviveForm run item = "chief start revive " <> run <> foldMap itemFlag item

{- | Chief's command that passes a message to a run's agent, about an item by its
handle if there is one. In double quotes the shell would run a backtick of the text.
-}
tellForm :: Text -> Maybe Text -> Text
tellForm run item = tellStart run item <> "'<text>'"

-- | 'tellForm' with its text filled in, one shell word.
tellLine :: Text -> Maybe Text -> Text -> Text
tellLine run item text = tellStart run item <> shellWord text

{- | How chief closes a run that goes on: its agent stops itself, and only on the
ground this names. The message fills in its why.
-}
tellToStop :: Text -> Maybe Text -> Text
tellToStop run item =
    "only when the user's words cancel or move the work, another agent has it, or "
        <> spanText hungAfter
        <> " passed after your first message since its last progress (chief acts shows when you sent it): "
        <> tellLine
            run
            item
            "This work ends here: <why>. Stop your run with state stop and say why. Then end your turn."
        <> ", then archive it once it stopped (while a PR it marked ready is open: only on the user's word), and tell the user"

-- | How long an agent makes no progress, at work too, before it counts as hung.
hungAfter :: NominalDiffTime
hungAfter = 6 * 60 * 60

tellStart :: Text -> Maybe Text -> Text
tellStart run item = "chief tell " <> run <> foldMap itemFlag item <> " "

-- | What names the item of the watch a command of chief's is about.
itemFlag :: Text -> Text
itemFlag = (" --item " <>)

{- | The fix for a worker whose hand-back no hook recorded, as a run of this
strictness gives it: a lenient run's is this line, a pipe into the worker's
hand-back command ('Processes.Handbacks.View.FixLines.failedPipe'). A strict
run pipes nothing in
("Run.Strictness"): the lead ends its turn, the stop hook closes the
agent as one that ended with no hand-back, and @state next@ then spawns its
retry. Every line that releases a lost hand-back goes through here, so a
strict run never meets a pipe.
-}
failedHandback :: Strictness -> Text -> Text
failedHandback = \case
    Lenient -> id
    Strict ->
        const
            "end your turn: the stop hook closes an agent that ended with no hand-back, then state next spawns its retry"

-- | A FAILED line, its why a slot, piped into this hand-back command.
failedCommand :: Text -> Text
failedCommand handback = "echo FAILED " <> slot WhySlot <> " | " <> handback

-- | The event that records a review's tier and requirement groups.
reviewPlanDone :: EventName
reviewPlanDone = builtEvent ReviewPlanS (uncurry ReviewPlanDone)

-- | The event that ends a pr-review's owners step.
ownersDone :: EventName
ownersDone = builtEvent Owners (\() -> OwnersDone)

-- | The event that records the lead's decision on each finding and the verdicts.
triageDone :: EventName
triageDone = builtEvent TriageS TriageDone
