{- | Any run at a glance, and its parts in full, out of its log lines alone: a
run whose log no longer replays has them too. A summary fits one page
('pageLimit'); a part is sections for the page cutter.
-}
module App.Summary (
    summary,
    partSections,
) where

import App.RunPart (Part (..), partCommand, partName, summaryCommand)
import App.RunTexts
import App.Search (statusIn, statusText)
import Data.Foldable (toList)
import Data.List (mapAccumR, sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Run.Codec (tokenWordText)
import Engine.Run.Stored.Event (AgentLaunch (..), EngineEvent (..))
import Engine.Run.Stored.Span (SpanEnding (..), SpanStart (..), toldWord)
import Facts.Questions.Api (
    Above (..),
    Asking (..),
    Decider,
    Question (..),
    QuestionEvent (..),
    isUsersWord,
 )
import Numeric.Natural (Natural, minusNaturalMaybe)
import Processes.Handover.Api (
    fileLoad,
 )
import Run.Event
import Run.Fold (unvoided)
import Shared.Layout (Section (..), blocked)
import Shared.Show (
    controlsEscaped,
    onOneLine,
    prefixWithin,
    utf8Bytes,
 )
import Shared.Stored.Artifact (
    FileArtifact (..),
    FileRef (..),
    fileKindText,
    fileName,
    newest,
    pathText,
 )
import Shared.Stored.FlowName (flowText)
import Shared.Stored.Id (
    EventRef (..),
    RunId,
    SpanId (..),
    runIdText,
    storedLoad,
 )
import Shared.Stored.QId (qidText)
import Shared.Stored.StepArtifact (nonBlankText, repoText, runFlowName)
import Shared.Stored.Text (oneLineText)
import Shared.Stored.Words (timeText, tshow)

{- | One page about the run, whatever its log holds: a text is cut, a list
keeps its newest rows and counts the rest. A command and a URL are never cut.
The rooms below add up to less than 'pageLimit', with some left for the lines
of one field. They count on a run id as the kernel makes them, a few characters.
-}
summary :: NonEmpty Envelope -> Text
summary logged@(first' :| _) =
    Text.unlines . concat $
        [
            [ Text.intercalate
                "  "
                [ "run " <> runIdText run
                , maybe "-" (flowText . runFlowName . (.flow)) texts.origin
                , statusText (statusIn logged)
                ]
            , "started "
                <> timeText first'.ts
                <> ", last line "
                <> timeText (NonEmpty.last logged).ts
            ]
        , field "repo: " (repoText <$> (texts.origin >>= (.repo)))
        , field "title: " texts.title
        , foldMap (pure . parentLine) (texts.origin >>= (.parent))
        , listed
            5_000
            "links:"
            (partCommand run Events Nothing)
            (map oneLined texts.links)
        , foldMap (pure . goalLine) texts.goal
        , part 6_000 Decisions (map decisionRow (decisionsIn kept))
        , part 4_000 Notes (map noteRow texts.notes)
        , part 2_000 Files (map (cutTo 200 . fileName . snd) (filesIn kept))
        , onlyCounted Agents (length (agentRows run kept))
        , onlyCounted Events (length logged)
        ]
  where
    run = first'.run
    texts = runTexts (toList logged)
    (kept, _) = unvoided (toList logged)
    field name = foldMap (\text -> [name <> cutTo 300 text])
    goalLine goal =
        "goal (" <> storedLoad (EventRef run goal.seq) <> "): " <> cutTo 3_000 goal.text
    decisionRow decision =
        cutTo 300 decision.question <> " -> " <> cutTo 500 decision.answer
    noteRow note = cutTo 300 (note.topic <> ": " <> note.text)
    part room name rows = listed room (partLine name (length rows)) (partCommand run name Nothing) rows
    onlyCounted name count = [partLine name count | count > 0]
    partLine name count =
        partName name <> " (" <> tshow count <> "): " <> partCommand run name Nothing

-- | Where a child run's other answers are: its log cannot tell the user's from its parent's own.
parentLine :: RunId -> Text
parentLine parent =
    "parent: "
        <> runIdText parent
        <> ", whose answers are not among the decisions here: "
        <> summaryCommand parent

{- | A part in full. A voided line is in none but 'Events', which marks it. No
control character is left raw but a tab and a line break.
-}
partSections :: Part -> NonEmpty Envelope -> NonEmpty Section
partSections part logged@(first' :| _) =
    fmap escaped
        . fromMaybe (Section Nothing ["no " <> partName part] :| [])
        . nonEmpty
        $ case part of
            Decisions ->
                [ blocked (decision.question <> " ->") decision.answer
                | decision <- decisionsIn kept
                ]
            Notes ->
                [ blocked (onOneLine note.topic <> ":") note.text
                | note <- (runTexts (toList logged)).notes
                ]
            Files -> rowsUnder "files:" (map (uncurry (fileRow run)) (filesIn kept))
            Agents -> rowsUnder "agents:" (agentRows run kept)
            Events ->
                rowsUnder
                    ("events, one in full: " <> summaryCommand run <> ":<number>")
                    (map (eventRow (Set.fromList (map (.seq) dropped))) (toList logged))
  where
    run = first'.run
    (kept, dropped) = unvoided (toList logged)
    escaped section =
        Section (controlsEscaped <$> section.title) (map controlsEscaped section.body)
    rowsUnder title rows = [Section (Just title) (map onOneLine rows) | not (null rows)]

data Decision = Decision {question :: Text, answer :: Text}

-- | What the user decided, by the question's id and words. An agent's own answer is none of theirs.
decisionsIn :: [Envelope] -> [Decision]
decisionsIn kept =
    [ Decision
        { question =
            qidText qid <> foldMap ((" " <>) . oneLineText) (Map.lookup qid questions)
        , answer = Text.intercalate "\n" (answerTexts [line.event])
        }
    | line <- kept
    , OfQuestion (Answered qid _ above decider) <- [line.event]
    , byUser above decider
    ]
  where
    questions =
        Map.fromList
            [ (asking.question.qid, asking.question.text)
            | line <- kept
            , OfQuestion (Asked asking _) <- [line.event]
            ]

byUser :: Above -> Decider -> Bool
byUser above decider = case above of
    TheUser -> isUsersWord decider
    ParentRun _ -> False
    TheCaller -> False

-- | Each file by its newest line, in log order.
filesIn :: [Envelope] -> [(Natural, FileArtifact)]
filesIn = sortOn fst . Map.elems . newest . artifactsOf

fileRow :: RunId -> Natural -> FileArtifact -> Text
fileRow run n file =
    pathText file.ref.path
        <> " ("
        <> fileKindText file.kind
        <> "): "
        <> fileLoad run n file

-- | The subagents the run spawned and the agents it launched in sessions of their own.
agentRows :: RunId -> [Envelope] -> [Text]
agentRows run kept =
    [ row <> ": " <> storedLoad (EventRef run line.seq)
    | line <- kept
    , Just row <- [agentOf line]
    ]
  where
    agentOf line = case line.event of
        OfEngine event -> case event of
            SpanStarted start ->
                Just (roleText start.role <> ", " <> endOf (SpanId line.seq))
            Launched launch ->
                Just
                    ("launched " <> nonBlankText launch.title <> " in " <> repoText launch.repo)
            Started _ -> Nothing
            Extended _ -> Nothing
            Stopped _ -> Nothing
            Reopened _ -> Nothing
            Overridden _ _ -> Nothing
            Refused _ -> Nothing
            Restarted -> Nothing
            WorkerHandedBack _ _ -> Nothing
            AgentEnded _ -> Nothing
            Voided _ _ -> Nothing
            WorktreeMoved _ _ -> Nothing
            SessionStarted _ -> Nothing
            SpanEnded {} -> Nothing
            SpanBound {} -> Nothing
            Titled _ -> Nothing
        OfFeedback _ -> Nothing
        OfGap _ -> Nothing
        OfNote _ -> Nothing
        OfPlanning _ -> Nothing
        OfQuestion _ -> Nothing
        OfRequirement _ -> Nothing
        OfReview _ -> Nothing
        OfWorkgraph _ -> Nothing
        Roadmap _ -> Nothing
        Took _ _ -> Nothing
        HandedOver _ -> Nothing
        Observed _ -> Nothing
        SelfResumed _ -> Nothing
        HandedOut _ -> Nothing
        Chief _ -> Nothing
    endOf spanId = case snd <$> lastEnd kept spanId of
        Nothing -> "not ended"
        Just (WithHandback told _) -> "handed back " <> tokenWordText (toldWord told)
        Just (NoHandback _) -> "ended with no hand-back"

-- | A line's number, time and type, that it is void, given the numbers of those lines, and its URLs.
eventRow :: Set Natural -> Envelope -> Text
eventRow void line =
    Text.unwords $
        [tshow line.seq, timeText line.ts, eventType line.event]
            <> ["(void)" | Set.member line.seq void]
            <> linksIn line.event

{- | Rows under a heading, the newest that fit this many bytes, then how many
more there are and the command that shows them. Nothing for no rows.
-}
listed :: Natural -> Text -> Text -> [Text] -> [Text]
listed room heading load = \case
    [] -> []
    rows ->
        let (shown, left) = newestWithin room (map ("  " <>) rows)
         in heading : shown <> ["  " <> tshow left <> " more: " <> load | left > 0]

-- | The rows that fit this many bytes, the newest first to get room, in log order, and how many do not.
newestWithin :: Natural -> [Text] -> ([Text], Int)
newestWithin room rows = (catMaybes fitted, length (filter isNothing fitted))
  where
    (_, fitted) = mapAccumR keep room rows
    keep left row = case minusNaturalMaybe left (utf8Bytes row + 1) of
        Just rest -> (rest, Just row)
        Nothing -> (left, Nothing)

-- | A text on one line, cut to this many bytes. A cut one ends in @...@, past them.
cutTo :: Int -> Text -> Text
cutTo width text
    | Text.length start == Text.length whole = whole
    | otherwise = start <> "..."
  where
    -- Escaped before the cut: an escape is longer than its character.
    whole = oneLined text
    start = prefixWithin width whole

oneLined :: Text -> Text
oneLined = controlsEscaped . onOneLine
