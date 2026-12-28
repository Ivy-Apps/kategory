{- | What @state show <run:seq>@ prints of a line, out of its event: the text
a reader wants whole, or the line's row where no text stands for it.
-}
module App.LineText (
    LineText (..),
    lineText,
    agentText,
    voidMark,
) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (closingText)
import Facts.Notes.Data.Stored.Instruction (Instruction (..))
import Numeric.Natural (Natural)
import Run.Event
import Shared.Stored.Artifact (Artifact)
import Shared.Stored.Id (EventRef (..), eventRefText)

data LineText
    = -- | Its bytes or URL, which the store holds.
      AnArtifact Artifact
    | -- | Its text, ended by a newline.
      InWords Text
    | -- | A span's start: 'agentText' over the run's log.
      AnAgent SpanId SpanStart
    | -- | Any other line: its row, as stored.
      AsRow
    deriving stock (Eq, Show)

lineText :: Envelope -> LineText
lineText line = case line.event of
    ArtifactLogged artifact _ _ _ _ -> AnArtifact artifact
    Noted _ text _ _ -> InWords (ended text)
    Instructed instruction _ -> InWords (ended (verbatimText instruction.text))
    SpanStarted start -> AnAgent (SpanId line.seq) start
    Started {} -> AsRow
    Extended {} -> AsRow
    Gapped {} -> AsRow
    Took {} -> AsRow
    Stopped {} -> AsRow
    Reopened {} -> AsRow
    Asked {} -> AsRow
    RetaggedSecurity {} -> AsRow
    RuledOn {} -> AsRow
    Forwarded {} -> AsRow
    Answered {} -> AsRow
    QuestionParked {} -> AsRow
    Overridden {} -> AsRow
    Refused {} -> AsRow
    Spawning {} -> AsRow
    Spawned {} -> AsRow
    Resumed {} -> AsRow
    HandedBack {} -> AsRow
    TaskMoved {} -> AsRow
    Held {} -> AsRow
    ActedOn {} -> AsRow
    TaskAdded {} -> AsRow
    TaskChanged {} -> AsRow
    TaskDropped {} -> AsRow
    Restarted {} -> AsRow
    WorkerHandedBack {} -> AsRow
    AgentEnded {} -> AsRow
    Gone {} -> AsRow
    Voided {} -> AsRow
    WorktreeMoved {} -> AsRow
    Retiered {} -> AsRow
    HandedOver {} -> AsRow
    SessionStarted {} -> AsRow
    GapMoved {} -> AsRow
    GapSourced {} -> AsRow
    GapSame {} -> AsRow
    SpanEnded {} -> AsRow
    SpanBound {} -> AsRow
    EpicMoved {} -> AsRow
    TaskHead {} -> AsRow
    TaskBaseChanged {} -> AsRow
    Launched {} -> AsRow
    UserNeeded {} -> AsRow
    UserNeededDone {} -> AsRow
    StopgapSet {} -> AsRow
    StopgapUnset {} -> AsRow
    SliceAdded {} -> AsRow
    SliceChanged {} -> AsRow
    SliceDropped {} -> AsRow
    SliceMoved {} -> AsRow
    RequirementAdded {} -> AsRow
    RequirementChanged {} -> AsRow
    RequirementDropped {} -> AsRow
    FedBack {} -> AsRow
    ReviewerPlanted {} -> AsRow
    ReviewerDropped {} -> AsRow
    ReviewerMoved {} -> AsRow
    ReviewGathered {} -> AsRow
    CausesListed {} -> AsRow
    CauseOwned {} -> AsRow
    ShardPlanned {} -> AsRow
    ShardDropped {} -> AsRow
    FileDeferred {} -> AsRow
    FileReviewed {} -> AsRow
    FindingRaised {} -> AsRow
    FindingTriaged {} -> AsRow
    FindingVerified {} -> AsRow
    VerifierPlanted {} -> AsRow
    VerifiersPastCap {} -> AsRow
    ConcernDropped {} -> AsRow
    RequirementJudged {} -> AsRow
    Observed {} -> AsRow
    SelfResumed {} -> AsRow
    Chief {} -> AsRow

{- | A subagent's brief, then its hand-back, from the lines a replay keeps and
those it drops: none when the run holds a row this state cannot read.
-}
agentText :: SpanId -> SpanStart -> Maybe ([Envelope], [Envelope]) -> Text
agentText spanId start whole =
    "brief:\n"
        <> ended start.brief
        <> "\n"
        <> handbackText (maybe NotKnown (uncurry (handbackOf spanId)) whole)

-- | What the log says of a subagent's hand-back.
data Handback
    = -- | The run holds a row this state cannot read, which may be its end.
      NotKnown
    | NotEnded
    | -- | Its last end is void, by the line named, and no other end stands.
      VoidedBy EventRef
    | EndedWithNone
    | HandedBackWith Text

handbackOf :: SpanId -> [Envelope] -> [Envelope] -> Handback
handbackOf spanId kept dropped = case lastEnd kept spanId of
    Just (_, ending) -> maybe EndedWithNone HandedBackWith (closingText ending)
    Nothing ->
        maybe NotEnded VoidedBy $
            voidOf dropped . fst =<< lastEnd dropped spanId

handbackText :: Handback -> Text
handbackText = \case
    NotKnown -> "hand-back: not known, as the run holds a row this state cannot read\n"
    NotEnded -> "hand-back: none yet, the agent has not ended\n"
    VoidedBy void -> "hand-back: void, " <> voidedBy void <> "\n"
    EndedWithNone -> "hand-back: none, the agent ended with no text\n"
    HandedBackWith text -> "hand-back:\n" <> ended text

-- | That the line is void and which line voided it, of the lines a replay drops, if it is.
voidMark :: EventRef -> [Envelope] -> Maybe Text
voidMark ref dropped =
    (\void -> "line " <> eventRefText ref <> " is void: " <> voidedBy void)
        <$> voidOf dropped ref.seq

voidedBy :: EventRef -> Text
voidedBy void = eventRefText void <> " voided it"

-- | The line that voided the one of this seq, of the lines a replay drops, if one did.
voidOf :: [Envelope] -> Natural -> Maybe EventRef
voidOf dropped n =
    listToMaybe
        [ EventRef void.run void.seq
        | void <- dropped
        , Voided voided _ <- [void.event]
        , voided == n
        ]

ended :: Text -> Text
ended text
    | "\n" `Text.isSuffixOf` text = text
    | otherwise = text <> "\n"
