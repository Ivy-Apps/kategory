-- | What a run logs of its context: notes, artifacts, stopgaps and the user's instructions.
module Facts.Notes.Data.Stored.Event (
    NoteEvent (..),
    noteEventType,
) where

import Data.Set (Set)
import Data.Text (Text)
import Facts.Notes.Data.Stored.Fact (Fact)
import Facts.Notes.Data.Stored.Instruction (Instruction)
import Facts.Notes.Data.Stored.Message (Message)
import Facts.Notes.Data.Stored.Retier (Retier)
import Facts.Notes.Data.Stored.Stopgap (StopgapAt)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (Artifact)
import Shared.Stored.Codec (IJson)
import Shared.Stored.Id (SpanId)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Tier (Tier)

data NoteEvent
    = {- | A file or URL the run registered, derived from the artifact of
      this seq in the same run, if any (@prov:wasDerivedFrom@), made by
      the agent of this span, if any (@prov:wasGeneratedBy@), its labels and its tier.
      -}
      ArtifactLogged Artifact (Maybe Natural) (Maybe SpanId) (Set RunLabel) Tier
    | {- | A note under its topic, then its text, labels and tier: context a
      fresh agent reads.
      -}
      Noted Text Text (Set RunLabel) Tier
    | {- | The line logged at this seq of the run is ranked, fixed or merged from
      here on (@Facts.Notes.Logic.Tiers.tiersFor@ says which tiers it may take).
      Taken whatever state the run is in, a finished one too.
      -}
      Retiered Natural Retier
    | {- | The user's instruction, word for word: it retires the active one
      logged at this seq, if one is named (@dcterms:replaces@).
      -}
      Instructed Instruction (Maybe Natural)
    | {- | A stopgap's value from here on, and why: the newest one of its key
      and scope is in force. The kernel never reads it ("Facts.Notes.Data.Stored.Stopgap").
      -}
      StopgapSet StopgapAt IJson NonBlank
    | -- | A stopgap is in force no more, and why: unsetting one not set changes nothing.
      StopgapUnset StopgapAt NonBlank
    | -- | The user's message, word for word, as a hook copies it from the harness.
      UserMessage Message
    | -- | A finding of a report or of the lead's own.
      FactLogged Fact
    deriving stock (Eq, Show)

-- | An event's type, as the log names it.
noteEventType :: NoteEvent -> Text
noteEventType = \case
    ArtifactLogged {} -> "artifact"
    Noted {} -> "note"
    Retiered _ _ -> "retiered"
    Instructed _ _ -> "instructed"
    StopgapSet {} -> "stopgap_set"
    StopgapUnset _ _ -> "stopgap_unset"
    UserMessage _ -> "user_message"
    FactLogged _ -> "fact"
