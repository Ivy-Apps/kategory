-- | Lines of a run's log a test spells, and the start most logs open with.
module Run.Testlib.LogLines (
    line,
    lineOf,
    inSession,
    hookLine,
    logOf,
    start,
    started,
    fuelSet,
    noted,
    registered,
    filed,
    unlabelled,
    untiered,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime (..), addUTCTime)
import Data.Time.Calendar (Day (..))
import Engine.Graph.Stored.Step.Fuel (Outcome (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (Op (..), Principal (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Questions.Api (QuestionEvent (..))
import Numeric.Natural (Natural)
import Run.Catalog (outcome)
import Run.Event
import Shared.Artifact (sha256Of, sizeOf)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.FlowName (LedFlow (..))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (Digest (..), RunId, SessionId (..))
import Shared.Stored.StepArtifact (RunFlow (..), Shape (..))
import Shared.Stored.Tier qualified as RunTier
import Shared.Testlib.Spelled (absolutePath, run)

-- | The event with no labels, as a log written before labels holds it.
unlabelled :: Event -> Event
unlabelled = \case
    OfQuestion (Asked asking' _) -> OfQuestion (Asked asking' mempty)
    OfNote (ArtifactLogged artifact from by _ tier) -> OfNote (ArtifactLogged artifact from by mempty tier)
    OfNote (Noted topic text _ tier) -> OfNote (Noted topic text mempty tier)
    other -> other

-- | The event at the tier a log written before tiers reads it at.
untiered :: Event -> Event
untiered = \case
    OfNote (ArtifactLogged artifact from by labels _) -> OfNote (ArtifactLogged artifact from by labels RunTier.Useful)
    OfNote (Noted topic text labels _) -> OfNote (Noted topic text labels RunTier.Useful)
    other -> other

-- | A user's engineer run, in a session that can ask the user.
start :: Start
start =
    Start
        (Leads Engineer)
        "notes"
        (ByUser OwnPr)
        (Set.fromList [AskUser, Hooks])
        (absolutePath "/work")
        Nothing
        Nothing

started :: Event
started = OfEngine (Started start)

-- | A Fuel step's event, as a root's or a request's records it: the run's level from here on.
fuelSet :: Fuel -> Event
fuelSet level = Took mempty (outcome (LevelSet level))

-- | A useful note of this text, with no labels.
noted :: Text -> Event
noted text = OfNote (Noted "topic" text mempty RunTier.Useful)

-- | A useful artifact, with no labels.
registered :: Artifact.Artifact -> Event
registered artifact = OfNote (ArtifactLogged artifact Nothing Nothing mempty RunTier.Useful)

-- | An empty report at this path, 'registered'.
filed :: FilePath -> Event
filed path =
    registered . Artifact.File . Artifact.FileArtifact Artifact.Report $
        Artifact.FileRef
            (absolutePath path)
            (sha256Of "")
            (sizeOf "")

-- | A CLI line of 'run', at its seq.
line :: Natural -> Event -> Envelope
line = lineOf run

-- | A CLI line of this run, at its seq.
lineOf :: RunId -> Natural -> Event -> Envelope
lineOf ofRun n = Envelope Cli n (addUTCTime (fromIntegral n) epoch) ofRun Nothing Nothing
  where
    epoch = UTCTime (ModifiedJulianDay 61000) 0

-- | The line, written in this harness session.
inSession :: SessionId -> Envelope -> Envelope
inSession session (Envelope source n ts ofRun head' _ event) =
    Envelope source n ts ofRun head' (Just session) event

-- | A hook's line: its id is the digest, whatever its seq.
hookLine :: Text -> Natural -> Event -> Envelope
hookLine digest n event = (line n event) {source = Hook (Digest digest)}

-- | A log of these events, numbered from 0.
logOf :: NonEmpty Event -> NonEmpty Envelope
logOf = NonEmpty.zipWith line (0 :| [1 ..])
