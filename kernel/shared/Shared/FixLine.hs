{- | The words every fix line is built from: a slot for what only the agent
knows, a condition behind the command, and the run's own way on.
-}
module Shared.FixLine (
    Slot (..),
    slotName,
    slot,
    commented,
    quotedWord,
    goOn,
    override,
    endedAlreadyWhy,
    orNext,
) where

import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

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

{- | The slot as one argument of a fix line: double-quoted, so the value the
agent puts in stays one word, and a bare @<why>@ is no redirection.
-}
slot :: Slot -> Text
slot s = "\"" <> slotName s <> "\""

-- | A fix line and when it fits, as a trailing shell comment.
commented :: Text -> Text -> Text
commented line condition = line <> "  # " <> condition

infixl 5 `commented`

-- | Text as one word of a POSIX shell line: single-quoted, each quote in it escaped.
quotedWord :: Text -> Text
quotedWord text = "'" <> Text.replace "'" "'\\''" text <> "'"

-- | The fix lines, or with none @state next@, saying why.
orNext :: Text -> [Text] -> NonEmpty Text
orNext none = fromMaybe (pure (goOn `commented` none)) . nonEmpty

-- | The run's own way on: the fix where the remedy is to continue or wait for a worker.
goOn :: Text
goOn = "state next"

-- | The move to this state, outside the graph's edges.
override :: Text -> Text
override state = "state override " <> state <> " " <> slot WhySlot

-- | Why a hand-back after its worker's recorded end changes nothing.
endedAlreadyWhy :: Text
endedAlreadyWhy = "its hand-back is recorded: do what the kernel says next"
