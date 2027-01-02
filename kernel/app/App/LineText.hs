{- | What @state show <run:seq>@ prints of a line, out of its event: the text
a reader wants whole, or the line's row where no text stands for it.
-}
module App.LineText (
    LineText (..),
    lineText,
    unreadText,
    agentText,
    voidMark,
) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (SpanStart (..), closingText)
import Facts.Feedback.Api (FeedbackEvent (..))
import Facts.Gaps.Api (GapEvent (..))
import Facts.Notes.Api (Instruction (..), NoteEvent (..), aboutText)
import Facts.Notes.Api qualified as Notes
import Facts.Planning.Api (PlanningEvent (..))
import Facts.Questions.Api (QuestionEvent (..), replyWords)
import Facts.Requirements.Api (RequirementEvent (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Numeric.Natural (Natural)
import Processes.Hooks.Api (Denial, Observation (CallDenied), observationLine)
import Run.Event
import Shared.Stored.Artifact (Artifact)
import Shared.Stored.Id (
    EventRef (..),
    RunId,
    SpanId (..),
    eventRefText,
    runIdText,
    storedLoad,
 )
import Shared.Stored.StepArtifact (nonBlankText, shaText)
import Shared.Stored.Text (verbatimText)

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
    OfNote (ArtifactLogged artifact _ _ _ _) -> AnArtifact artifact
    OfNote (Noted _ text _ _) -> InWords (ended text)
    OfNote (Instructed instruction _) -> InWords (instructionText instruction)
    OfEngine (SpanStarted start) -> AnAgent (SpanId line.seq) start
    OfEngine Started {} -> AsRow
    OfEngine Extended {} -> AsRow
    OfGap Gapped {} -> AsRow
    Took {} -> AsRow
    OfEngine Stopped {} -> AsRow
    OfEngine Reopened {} -> AsRow
    OfQuestion Asked {} -> AsRow
    OfQuestion RetaggedSecurity {} -> AsRow
    OfQuestion RuledOn {} -> AsRow
    OfQuestion Forwarded {} -> AsRow
    OfQuestion Answered {} -> AsRow
    OfQuestion QuestionParked {} -> AsRow
    OfEngine Overridden {} -> AsRow
    OfEngine Refused {} -> AsRow
    OfWorkgraph Spawning {} -> AsRow
    OfWorkgraph Spawned {} -> AsRow
    OfWorkgraph Resumed {} -> AsRow
    OfWorkgraph HandedBack {} -> AsRow
    OfWorkgraph TaskMoved {} -> AsRow
    OfWorkgraph Held {} -> AsRow
    OfWorkgraph ActedOn {} -> AsRow
    OfWorkgraph TaskAdded {} -> AsRow
    OfWorkgraph TaskChanged {} -> AsRow
    OfWorkgraph TaskDropped {} -> AsRow
    OfEngine Restarted {} -> AsRow
    OfEngine WorkerHandedBack {} -> AsRow
    OfEngine AgentEnded {} -> AsRow
    OfWorkgraph Gone {} -> AsRow
    OfEngine Voided {} -> AsRow
    OfEngine WorktreeMoved {} -> AsRow
    OfNote Retiered {} -> AsRow
    HandedOver {} -> AsRow
    OfEngine SessionStarted {} -> AsRow
    OfGap GapMoved {} -> AsRow
    OfGap GapSourced {} -> AsRow
    OfGap GapSame {} -> AsRow
    OfEngine SpanEnded {} -> AsRow
    OfEngine SpanBound {} -> AsRow
    OfWorkgraph EpicMoved {} -> AsRow
    OfWorkgraph TaskHead {} -> AsRow
    OfWorkgraph TaskBaseChanged {} -> AsRow
    OfEngine Launched {} -> AsRow
    OfQuestion UserNeeded {} -> AsRow
    OfQuestion UserNeededDone {} -> AsRow
    OfNote StopgapSet {} -> AsRow
    OfNote StopgapUnset {} -> AsRow
    OfNote (UserMessage message) -> InWords (ended (verbatimText message.text))
    OfNote (FactLogged fact) -> InWords (factText line fact)
    OfPlanning PlanChanged {} -> AsRow
    OfWorkgraph SliceAdded {} -> AsRow
    OfWorkgraph SliceChanged {} -> AsRow
    OfWorkgraph SliceDropped {} -> AsRow
    OfWorkgraph SliceMoved {} -> AsRow
    OfRequirement RequirementAdded {} -> AsRow
    OfRequirement RequirementChanged {} -> AsRow
    OfRequirement RequirementDropped {} -> AsRow
    OfFeedback FedBack {} -> AsRow
    OfReview ReviewerPlanted {} -> AsRow
    OfReview ReviewerDropped {} -> AsRow
    OfReview ReviewerMoved {} -> AsRow
    OfReview ReviewGathered {} -> AsRow
    OfReview CausesListed {} -> AsRow
    OfReview CauseOwned {} -> AsRow
    OfReview ShardPlanned {} -> AsRow
    OfReview ShardDropped {} -> AsRow
    OfReview FileDeferred {} -> AsRow
    OfReview FileReviewed {} -> AsRow
    OfReview FindingRaised {} -> AsRow
    OfReview FindingTriaged {} -> AsRow
    OfReview FindingVerified {} -> AsRow
    OfReview VerifierPlanted {} -> AsRow
    OfReview VerifiersPastCap {} -> AsRow
    OfReview ConcernDropped {} -> AsRow
    OfReview RequirementJudged {} -> AsRow
    Observed (CallDenied denial) -> InWords (deniedText line.run denial)
    Observed {} -> AsRow
    SelfResumed {} -> AsRow
    HandedOut {} -> AsRow
    OfEngine Titled {} -> AsRow
    Chief {} -> AsRow
    Roadmap {} -> AsRow

{- | The user's words, then the question and reply they are about, if any: a
yes means nothing without what it answered.
-}
instructionText :: Instruction -> Text
instructionText instruction =
    ended (verbatimText instruction.text)
        <> foldMap (ended . aboutText replyWords) instruction.about

{- | A fact whole, then where it was found: its source, the agent whose report
held it, and the commit the run was at when it was saved.
-}
factText :: Envelope -> Notes.Fact -> Text
factText line fact =
    ended (verbatimText fact.text)
        <> foldMap (named "source: " . nonBlankText) fact.source
        <> foldMap
            (named "report: " . storedLoad . EventRef line.run . (.spanSeq))
            reporter
        <> foldMap (named "commit: " . shaText) line.head
  where
    named label value = label <> value <> "\n"
    reporter = case fact.origin of
        Notes.ByLead -> Nothing
        Notes.FromReport spanId _ -> Just spanId

{- | A blocked call without its command and reason: either may hold a secret,
so only @state dump@ and @state sql@ print them.
-}
deniedText :: RunId -> Denial -> Text
deniedText run denial =
    ended (observationLine (CallDenied denial)) <> withheldText run

{- | What stands for a line this state cannot read, by its stored type: only a
blocked call has a text, as its row may hold a secret. Any other prints its row.
-}
unreadText :: RunId -> Text -> Maybe Text
unreadText run = \case
    "tool_denied" ->
        Just ("call denied, in a line this state cannot read\n" <> withheldText run)
    _ -> Nothing

withheldText :: RunId -> Text
withheldText run =
    "its command and reason may hold a secret: state dump "
        <> runIdText run
        <> " prints both\n"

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
        , OfEngine (Voided voided _) <- [void.event]
        , voided == n
        ]

ended :: Text -> Text
ended text
    | "\n" `Text.isSuffixOf` text = text
    | otherwise = text <> "\n"
