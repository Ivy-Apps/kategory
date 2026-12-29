-- | The command lines a fix or an advice names: each form once, with a slot for what only the agent knows.
module Run.Commands (
    commented,
    Slot (..),
    slotName,
    goneCommand,
    voidCommand,
    answerCommand,
    forwardCommand,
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
    slot,
    questionInRun,
    relayForm,
    relayOtherForm,
) where

import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Run.Strictness (Strictness (..))
import Shared.Show (spanText)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.StepArtifact (shellWord)

-- | A fix line and when it fits, as a trailing shell comment.
commented :: Text -> Text -> Text
commented line condition = line <> "  # " <> condition

infixl 5 `commented`

{- | A value a fix line names that only the agent knows: the kernel fills
every other one (a run, a qid, a task, a seq). Placeholders follow git's
usage markup, lowercase words joined by dashes in angle brackets.
-}
data Slot
    = WhySlot
    | AnswerSlot
    | CostSlot
    | BriefSlot
    | TextSlot
    | QuestionSlot
    | TitleSlot
    | -- | A new task's, slice's or epic's id, or an existing one the agent picks.
      IdSlot
    | BranchSlot
    | ShaSlot
    | PrSlot
    | -- | The seq of a line of the run, as @state dump@ prints it.
      SeqSlot
    | NotesSlot
    | -- | The requirements file in the notes dir ('App.Next.requirementsPath').
      RequirementsSlot
    | -- | The run's own id, as @state report --run@ takes it.
      RunSlot
    | OwnerSlot
    | RepoSlot
    | SlugSlot
    | -- | A file the step wrote: a plan, a doc.
      PathSlot
    | -- | The branch a draft PR merges into.
      BaseSlot
    | FuelSlot
    | TierSlot
    | -- | A decision on a finding, as @--decide@ takes it after the @=@.
      DecisionSlot
    | -- | Why a concern is dropped, as @--decide@ takes it after @dropped:@.
      DropReasonSlot
    | -- | A failing CI check's name.
      CheckSlot
    | -- | A URL that is no PR's: a ticket's.
      UrlSlot
    | -- | A requirement's verdict, as @--verdict@ takes it after the @=@.
      VerdictSlot
    | -- | A state of the flow, as @state override@ names it.
      StateSlot
    | -- | A review lane's name, as @state show@ lists its reviewers.
      LaneSlot
    deriving stock (Eq, Show, Enum, Bounded)

-- | The slot's placeholder, @<why>@, as the reader sees it in a fix.
slotName :: Slot -> Text
slotName = \case
    WhySlot -> "<why>"
    AnswerSlot -> "<answer>"
    CostSlot -> "<cost>"
    BriefSlot -> "<brief>"
    TextSlot -> "<text>"
    QuestionSlot -> "<question>"
    TitleSlot -> "<title>"
    IdSlot -> "<id>"
    BranchSlot -> "<branch>"
    ShaSlot -> "<sha>"
    PrSlot -> "<pr-url>"
    SeqSlot -> "<seq>"
    NotesSlot -> "<notes>"
    RequirementsSlot -> "<requirements>"
    RunSlot -> "<run>"
    OwnerSlot -> "<owner>"
    RepoSlot -> "<repo>"
    SlugSlot -> "<slug>"
    PathSlot -> "<path>"
    BaseSlot -> "<base>"
    FuelSlot -> "<fuel>"
    TierSlot -> "<tier>"
    DecisionSlot -> "<decision>"
    DropReasonSlot -> "<drop-reason>"
    CheckSlot -> "<check>"
    UrlSlot -> "<url>"
    VerdictSlot -> "<verdict>"
    StateSlot -> "<state>"
    LaneSlot -> "<lane>"

-- | @state record gone@ for this child run, its why a slot.
goneCommand :: Text -> Text
goneCommand child = "state record gone " <> child <> " " <> slot WhySlot

-- | @state void@ of the line with this seq, its why a slot.
voidCommand :: Text -> Text
voidCommand line = "state void " <> line <> " " <> slot WhySlot

-- | @state answer@ to this question, the answer a slot.
answerCommand :: QId -> Text
answerCommand qid = "state answer " <> qidText qid <> " " <> slot AnswerSlot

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

-- | @state forward@ of this question, up to whoever started the run.
forwardCommand :: QId -> Text
forwardCommand qid = "state forward " <> qidText qid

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
    "only when the user's words cancel or move the work, another agent has it, or it made no progress for "
        <> spanText hungAfter
        <> " since your message (chief acts shows when you sent it): "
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
hand-back command ('App.Record.failedPipe'). A strict run pipes nothing in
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

{- | The slot as one argument of a fix line: double-quoted, so the value the
agent puts in stays one word, and a bare @<why>@ is no redirection.
-}
slot :: Slot -> Text
slot s = "\"" <> slotName s <> "\""
