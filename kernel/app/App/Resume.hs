{- | @state resume@'s packet (#552's Appendix B section E, tiered by #651):
what a fresh agent needs to take a run up again, as titled sections
("Shared.Layout"). What it acts on first leads: the last
agent's summary and next steps, where the run stands and its open questions.
Core is printed in full: every kernel fact, then the core notes, the plan and
the other files. Every useful item is one line with its cost and the command
that loads it; the archive is a count. A pure function of the run's log, so the
same log prints the same bytes, and the log cut after line @k@ prints the packet
as it was then.

Each kernel fact is one function of the 'Input', in the order 'kernelFacts'
lists: a new one is one more entry there. The items and their costs are
"Processes.Handover.Logic.Packet"'s index, and
"Processes.Handover.View.Packet" prints them.
-}
module App.Resume (
    Input (..),
    coreFiles,
    ContextCall (..),
    contextCalls,
    contextObserved,
    coreSize,
    indexOf,
    keptOf,
    loadedItems,
    packetSections,
    takeoverSections,
    coreSections,
    Missing (..),
    missingOf,
    missingFix,
    planLogged,
    plannedScope,
) where

import App.Command (
    Command (HandOver, InitResume, Resume, ShowStored),
 )
import App.Render (fuelBlock)
import App.Route qualified as Route
import App.Show (answerLine, editUnder, labelled)
import App.ShowTarget (ShowTarget (LineOf))
import Control.Applicative ((<|>))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (find, partition)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Engine.Graph.Step (SomeOutcome (..))
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Run.Stored.Decision (Decision (weight), decisionLine)
import Engine.Run.Stored.Event (EngineEvent (..), Session (..), Start (..))
import Engine.Run.Stored.Principal (Principal (..))
import Engine.Run.Stored.Span (
    HandoverReason (..),
    Harness (..),
    SpanOrigin (..),
    SpanStart (..),
 )
import Engine.Run.Stored.Weight (byWeight)
import Facts.Gaps.Api (openGaps)
import Facts.Notes.Api (
    About (..),
    Captured (..),
    Instruction (..),
    InstructionKind (GoalInstruction),
    Memory (..),
    Message (..),
    NoteEvent (..),
    Place (..),
    Reading (..),
    editLine,
    instructionLine,
    instructions,
    reading,
    standing,
    standingUnder,
    stopgaps,
    unsorted,
 )
import Facts.Notes.Api qualified as Note
import Facts.Planning.Api (Outcome (..), PlanningEvent (..))
import Facts.Questions.Api (
    Asking (..),
    Pending (..),
    Question (..),
    QuestionEvent (..),
    kindName,
    needLine,
    openQuestions,
    owedAnswers,
    replyWords,
    rulingLine,
 )
import Facts.Workgraph.Api (
    TaskWork,
    childRuns,
    epics,
    heldWakes,
    owedMerges,
    tasks,
 )
import Numeric.Natural (Natural)
import Processes.Chief.Api (LaterWords (..), laterWords, replacedNote)
import Processes.Handover.Api (
    Cost (..),
    Handover (..),
    Item (..),
    ItemRef (..),
    Tokens (..),
    archiveTier,
    coreItems,
    coreTokens,
    handover,
    itemLoad,
    itemSeq,
    loadingRule,
    mergedRows,
    newestOnes,
    resumeCommand,
    unsortedItems,
    usefulTier,
 )
import Processes.Handover.Api qualified as Packet
import Processes.Hooks.Api (Called (..), Observation (..), observationType)
import Run.Catalog (AnyOutcome (..), Layer (..))
import Run.Claim (Claim (..), latestClaim)
import Run.Commands (reopenInit, resumeInit)
import Run.Event (
    Envelope (..),
    Event (..),
    artifactsOf,
    eventType,
    lastEnd,
    placeOf,
    spansOf,
 )
import Run.Fold (unvoided)
import Run.Lifecycle (Standing (..))
import Run.Said (answersRead, heard, rulingsRead, underQuestion)
import Run.State (
    Answer (..),
    RunState (..),
    askedAt,
    currentGoal,
    fuelOf,
    goalOf,
    isCurrentGoal,
    recordedPr,
    spanOpen,
    standingOf,
 )
import Run.Table (Steps)
import Shared.Artifact (Blob (..))
import Shared.Layout (
    Section (..),
    blocked,
    capped,
    sectionLines,
    sectionText,
    spaced,
    titled,
 )
import Shared.List (lastMaybe)
import Shared.Show (cut, quoted, sqlLoad, sqlText, utf8Bytes)
import Shared.Stored.Artifact (
    Artifact (..),
    FileArtifact (..),
    FileRef (..),
    absPathText,
    fileKindText,
    snapshotted,
 )
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.FlowName (LedFlow (Fleet), flowText)
import Shared.Stored.Fuel (fuelName)
import Shared.Stored.Id (
    AgentId (..),
    EventRef (..),
    RunId,
    SessionId (..),
    SpanId (..),
    numberedText,
    runIdText,
    storedLoad,
 )
import Shared.Stored.QId (QId (..), qidText)
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RunLabel (runLabelText)
import Shared.Stored.StepArtifact (
    RunFlow (Leads),
    pathWord,
    repoText,
    runFlowName,
    urlText,
 )
import Shared.Stored.Text (Verbatim, flattened, oneLineText, verbatimText)
import Shared.Stored.Tier (Tier (..), tierFlag)
import Shared.Stored.Words (timeText, tshow)

{- | A run's log as the packet reads it. The shell cuts the log at
a cursor's line before it replays it, so this one log feeds every section.
-}
data Input = Input
    { state :: RunState
    -- ^ The run, replayed over 'logged'.
    , logged :: NonEmpty Envelope
    -- ^ The run's log, voids and the lines they name still in.
    , notesDirs :: Map RunId FilePath
    -- ^ Each child run's notes dir, from its own first line.
    , bodies :: Map Natural Blob
    -- ^ The stored bytes of each core file, by its seq: what core prints in full.
    , logBytes :: Natural
    -- ^ The bytes @state dump@ prints of the log: what the archive costs to load.
    }

{- | The core files whose stored bytes the packet prints in full, by seq:
the shell loads their bytes into 'bodies'.
-}
coreFiles :: RunState -> NonEmpty Envelope -> [(Natural, FileArtifact)]
coreFiles state logged =
    [ (n, file)
    | item <- Packet.index state.tiers (keptOf logged)
    , item.tier == Core
    , FileItem n file <- [item.ref]
    , snapshotted file.kind file.ref.size
    ]

-- | What a lead's tool call may tell of its context, read off the call alone.
data ContextCall = HandoverCall | ResumeCall | LoadCall
    deriving stock (Eq, Show)

{- | What this call may tell ('contextObserved'): none for most calls, so
the hook reads no log for them.
-}
contextCalls :: Steps -> Called -> [ContextCall]
contextCalls steps = \case
    CalledRead _ -> [LoadCall]
    CalledShell command ->
        concat
            [ [HandoverCall | HandOver {} <- [c]]
                <> [ResumeCall | InitResume {} <- [c]]
                <> [ResumeCall | Resume {} <- [c]]
                <> [LoadCall | ShowStored (LineOf _ Nothing) <- [c]]
            | c <- stateCalls steps command
            ]
    CalledTool _ -> []

{- | What a lead's tool call at this context size tells of its run, from the
run's kept lines: the context it handed over at, its successor's when it
took the run up, and the indexed items it loaded.

Both are told only to the session whose claim of the run is the latest.
The handover's is logged once after a @handed_over@ since that claim, so a
refused handover logs nothing, nor a predecessor's handover read as the
caller's. A resume's is logged once after the claim: the size at session
start, before the packet lands, as the call that prints it was sent
without it.
-}
contextObserved ::
    Steps ->
    Maybe SessionId ->
    RunState ->
    [Envelope] ->
    Called ->
    Tokens ->
    [Observation]
contextObserved steps session state logged called tokens = handedOverAt <> resumedAt <> itemsLoaded
  where
    handedOverAt =
        [ HandoverContext tokens
        | HandoverCall `elem` calls
        , claim <- own
        , Just handedOver <-
            [lastMaybe [line.seq | line <- since claim.seq, HandedOver _ <- [line.event]]]
        , noneSince handedOver (HandoverContext tokens)
        ]
    resumedAt =
        [ ResumeContext tokens
        | ResumeCall `elem` calls
        , claim <- own
        , noneSince claim.seq (ResumeContext tokens)
        ]
    itemsLoaded =
        [ ItemLoaded (itemSeq item.ref) cost
        | LoadCall `elem` calls
        , item <- loadedItems steps state.run itemised called
        , Sized cost <- [item.cost]
        ]
    itemised = apartFromFacts state (allItems state logged)
    calls = contextCalls steps called
    own = [claim | Just claim <- [latestClaim logged], Just claim.session == session]
    since from = filter ((> from) . (.seq)) logged
    -- No observation of this one's type was logged after this seq.
    noneSince from seen =
        observationType seen
            `notElem` [observationType other | line <- since from, Observed other <- [line.event]]

{- | The indexed items a tool's call loaded, matched against the command the
packet prints for each ('itemLoad'), both parsed as a shell runs them: a
@state show@ of the very line. A read of a file item's path loads it too, its
bytes stored or not. A core item is in the packet already and a URL has no
cost: neither is a load. A path through @..@ or a symlink misses.
-}
loadedItems :: Steps -> RunId -> [Item] -> Called -> [Item]
loadedItems steps run items called =
    [ item
    | item <- items
    , item.tier /= Core
    , isLoaded item.ref
    , Sized _ <- [item.cost]
    ]
  where
    isLoaded ref = case called of
        CalledRead path -> path `elem` [file.ref.path | FileItem _ file <- [ref]]
        CalledShell command ->
            any (`elem` shown command) (shown (itemLoad run ref))
        CalledTool _ -> False
    -- The lines a command's @state@ calls show. A later page is the same load, going on.
    shown command = [ref | ShowStored (LineOf ref Nothing) <- stateCalls steps command]

-- | The @state@ calls of a shell command that parse, in order.
stateCalls :: Steps -> Text -> [Command]
stateCalls steps command = [c | (_, _, c, _) <- Route.stateCommands steps Nothing command]

{- | What a handover's packet lacks for a fresh agent to go on, each filled
by the command 'missingFix' names.
-}
data Missing
    = {- | The run's goal: it logged no instructed goal, and the user started
      it, so no spawner's brief stands for one.
      -}
      NoGoal
    | -- | The plan the run's @plan.done@ named at this path, which it registered as no file.
      NoPlan FilePath
    deriving stock (Eq, Show)

{- | What the run's packet lacks, goal first. A plan is due once the run took
its plan step's outcome ('PlanDone'), which names the plan's path: a run
before it has none yet.
-}
missingOf :: (Foldable t) => RunState -> t Envelope -> [Missing]
missingOf state logged =
    userStarted state.start.principal [NoGoal | Nothing <- [goalOf state]]
        <> [NoPlan path | not planFiled, Just path <- [latestPlan lines']]
  where
    lines' = keptOf logged
    planFiled = Artifact.Plan `elem` [file.kind | (_, File file) <- artifactsOf lines']

{- | What a run asked for, as a child review holds the diff to it: its
latest plan's path, its goal and its decisions. None for a run with no
plan: an engineer run's review always follows its plan step. An answer that
was replaced is left out: the diff is held to what stands.
-}
plannedScope :: RunState -> NonEmpty Envelope -> [Text]
plannedScope state logged = foldMap scope (latestPlan (keptOf logged))
  where
    scope path =
        ("plan: " <> Text.pack path)
            : foldMap
                sectionLines
                ( foldMap (pure . blocked "goal:" . verbatimText . snd) (goalOf state)
                    <> decisions (const []) (const quoted) id state logged
                )

-- | Whether these lines hold a plan or design the user may change: one the plan step named, or one registered.
planLogged :: [Envelope] -> Bool
planLogged lines' =
    isJust (latestPlan lines')
        || Artifact.Plan `elem` [file.kind | (_, File file) <- artifactsOf lines']

-- | The path of the latest plan these lines took: the plan step's outcome names it.
latestPlan :: [Envelope] -> Maybe FilePath
latestPlan lines' =
    lastMaybe
        [path | line <- lines', Took _ o <- [line.event], Just path <- [planPath o]]

-- | The plan's path a step outcome names: only the plan step's does.
planPath :: AnyOutcome -> Maybe FilePath
planPath (AnyOutcome l (SomeOutcome _ _ o)) = case l of
    PlanLayer -> case o of
        PlanDone path -> Just path
        SimplifyPlanDone -> Nothing
        GeneralizePlanDone -> Nothing
        StandardsPlanDone -> Nothing
        AlignPlanDone -> Nothing
        PresentDone -> Nothing
        ConfirmConfirmed -> Nothing
        ConfirmAdjusted -> Nothing
        ConfirmQuestions -> Nothing
        AdoptDone -> Nothing
        AdjustDone _ -> Nothing
    GatherLayer -> Nothing
    BuildLayer -> Nothing
    ReviewLayer -> Nothing
    ReviewRunLayer -> Nothing
    ShipLayer -> Nothing
    TicketLayer -> Nothing
    FanLayer -> Nothing
    PickLayer -> Nothing
    FuelLayer -> Nothing

-- | The command that fills what the packet lacks.
missingFix :: Missing -> Text
missingFix = \case
    NoGoal -> "state record instructed goal '<the user's request, word for word>'"
    NoPlan path ->
        "state artifact "
            <> pathWord path
            <> " --kind "
            <> fileKindText Artifact.Plan
            <> " "
            <> tierFlag Core

{- | The packet's sections, as @state resume@ prints them: who the run is and
how to take it over, the kernel's facts, the Fuel rows, then each tier's items
and the rule for loading them.
-}
packetSections :: Input -> NonEmpty Section
packetSections input = sectionsUnder (resumeOpening input) input

{- | The packet's sections for the session that just took the run over: it is
not told how to, as doing so again would start its pages over.
-}
takeoverSections :: Input -> NonEmpty Section
takeoverSections input = sectionsUnder [header input] input

sectionsUnder :: [Text] -> Input -> NonEmpty Section
sectionsUnder opening input =
    coreUnder opening input
        `NonEmpty.appendList` ( usefulTier run (mergedUnder input . itemSeq . (.ref)) items
                                    <> archiveTier
                                        run
                                        (length input.logged)
                                        input.logBytes
                                        (apartFromFacts input.state (indexOf input))
                                    <> loadingRule (coreSize input)
                              )
  where
    run = input.state.run
    items = itemsOf input

-- | The packet's sections up to the end of its core: all before the useful list.
coreSections :: Input -> NonEmpty Section
coreSections input = coreUnder (resumeOpening input) input

resumeOpening :: Input -> [Text]
resumeOpening input = header input : takeOver input

coreUnder :: [Text] -> Input -> NonEmpty Section
coreUnder opening input =
    Section Nothing (opening <> [""])
        :| unsortedItems run rushed pointer under waiting
        <> factsOf input
        <> fuelRows input
        <> coreItems run input.bodies pointer under sorted
  where
    run = input.state.run
    pointer = itemPointer input
    under = mergedUnder input . itemSeq . (.ref)
    (waiting, sorted) = partition (isWaiting . itemSeq . (.ref)) (itemsOf input)
    isWaiting n = Map.member n (unsorted (memoryOf input))
    -- These handovers wait for no one to sort.
    rushed = case (.reason) . snd <$> lastHandover input of
        Just Context -> False
        Just User -> True
        Just Crash -> True
        Nothing -> False

{- | The items the packet prints or lists beside its facts, each once: one
merged under another is a line there.
-}
itemsOf :: Input -> [Item]
itemsOf input = filter (not . merged) (apartFromFacts input.state (indexOf input))
  where
    merged item = isMerged (memoryOf input) (itemSeq item.ref)

isMerged :: Memory -> Natural -> Bool
isMerged memory n = case Map.lookup n memory.places of
    Just (Under _) -> True
    Just (Own _) -> False
    Nothing -> False

-- | The items merged under the line at this seq.
mergedUnder :: Input -> Natural -> [Item]
mergedUnder input n =
    filter
        ((`elem` standingUnder (memoryOf input) n) . itemSeq . (.ref))
        (indexOf input)

memoryOf :: Input -> Memory
memoryOf input = heard input.state (kept input)

{- | Every item of these lines as it reads now. An unsorted one weighs as core,
as the packet prints it whole.
-}
allItems :: RunState -> [Envelope] -> [Item]
allItems state lines' =
    map
        (Packet.fixedBy memory.fixes)
        (Packet.index (Note.tiers memory <> (Core <$ memory.items)) lines')
  where
    memory = heard state lines'

{- | Every item of the run, tiered ("Processes.Handover.Logic.Packet"), the
instructions the facts print among them. A core file that repeats the goal
costs nothing: the packet prints its text once.
-}
indexOf :: Input -> [Item]
indexOf input =
    [ case item.ref of
        FileItem _ _ | isJust (itemPointer input item) -> item {cost = Sized (Tokens 0)}
        _ -> item
    | item <- allItems input.state (kept input)
    ]

{- | These items without those the facts 'goal' and 'instructions' print: the
current goal, whatever its tier, and each core instruction.
-}
apartFromFacts :: RunState -> [Item] -> [Item]
apartFromFacts state = filter (not . isFact)
  where
    isFact item = case item.ref of
        InstructionItem n _ -> item.tier == Core || isCurrentGoal state n
        NoteItem _ _ -> False
        FileItem _ _ -> False
        UrlItem {} -> False
        SpanItem _ -> False
        MessageItem _ _ -> False
        FactItem _ _ -> False

-- | What names a text the user gave, or a file, where the packet prints it.
data Spoken
    = TheGoal
    | AnInstruction Natural
    | AMessage Natural
    | AnAnswer QId
    | AFile Natural
    deriving stock (Eq, Ord, Show)

{- | The line that stands for this text, as the packet prints its words in
another. One longer than the words themselves saves nothing, so they stay.
-}
pointerFor :: Input -> Spoken -> Text -> Maybe Text
pointerFor input spoken text = case Map.lookup spoken (Packet.standsIn (spokenIn input)) of
    Just TheGoal | AFile _ <- spoken -> Just "the goal above, word for word"
    Just over | Text.length (named over) < Text.length text -> Just (named over)
    _ -> Nothing
  where
    named = \case
        TheGoal -> "words in the goal"
        AnInstruction n -> "words in instruction " <> tshow n
        AMessage n -> "words in message " <> here input n
        AnAnswer qid -> "words in answer " <> qidText qid
        AFile n -> "words in file " <> here input n

-- | Each text of the user's the packet prints in core, and each core file.
spokenIn :: Input -> [Packet.Words Spoken]
spokenIn input =
    [ Packet.Words TheGoal n (readAs n text) Packet.OfGoal (not (isLong text))
    | Just (n, text) <- [currentGoal state]
    ]
        <> [ Packet.Words (AnInstruction n) n (readAs n instruction.text) Packet.OfUser True
           | (n, instruction) <- coreInstructions state
           ]
        <> [ Packet.Words (AMessage n) n (readAs n message.text) Packet.OfUser True
           | (n, Note.Captured (Said message)) <- Map.toList memory.items
           , n `elem` underAnswers
                || ( Map.lookup n tiers' /= Just Useful
                        && Map.lookup n tiers' /= Just Archive
                        && not (isMerged memory n)
                   )
           ]
        <> [ Packet.Words (AnAnswer qid) n (replyWords answer.given) Packet.OfAnswer True
           | (answer, _) <- answersRead state (kept input)
           , let qid@(QId _ n) = answer.about.qid
           ]
        <> [ Packet.Words (AFile n) n (decodeUtf8Lenient bytes) Packet.OfFile False
           | (n, Blob bytes) <- Map.toList input.bodies
           ]
  where
    state = input.state
    memory = memoryOf input
    tiers' = Note.tiers memory
    underAnswers =
        foldMap
            (underQuestion state (kept input))
            (map (.about.qid) state.answers <> map (.qid) state.rulings)
    readAs n text = verbatimText (standing (readingOf state n text))

readingOf :: RunState -> Natural -> Verbatim -> Reading
readingOf state n text = reading text (Map.lookup n state.memory.fixes)

-- | What a core item prints for its text where that stands in another.
itemPointer :: Input -> Item -> Maybe Text
itemPointer input item = case item.ref of
    FileItem n _
        | item.tier == Core ->
            pointerFor input (AFile n) . decodeBlob =<< Map.lookup n input.bodies
    MessageItem n said -> pointerFor input (AMessage n) (verbatimText (standing said))
    _ -> Nothing
  where
    decodeBlob (Blob bytes) = decodeUtf8Lenient bytes

-- | The words of a line of the user's in quotes, or where they stand.
quoteOf :: Input -> Natural -> Text -> Text
quoteOf input n text = fromMaybe (quoted text) (pointerFor input key text)
  where
    key = if Map.member n input.state.instructions then AnInstruction n else AMessage n

-- | Over this a goal prints its start alone.
isLong :: Verbatim -> Bool
isLong = (> 32 * 1024) . utf8Bytes . verbatimText

-- | The kernel's facts, the first of core.
factsOf :: Input -> [Section]
factsOf input = foldMap ($ input) kernelFacts

-- | What the packet's core costs to load: the kernel's facts and every core item.
coreSize :: Input -> Tokens
coreSize input = coreTokens (factsCost input) (itemsOf input)
  where
    factsCost = Packet.textCost . foldMap sectionText . factsOf

{- | The kernel's facts, core by kind, what a fresh agent acts on first:
what the last agent handed over and what happened since, where the run works
and its open questions. Then what binds it: the goal, the instructions and
the decisions. Then the rest of the run's state. An empty one prints nothing.
-}
kernelFacts :: [Input -> [Section]]
kernelFacts =
    [ \input -> foldMap (handover input.state.run) (lastHandover input)
    , sinceHandover
    , place
    , messagesSaved
    , \input -> openQuestions input.state.pending
    , goal
    , \input ->
        instructions (instructionWords input) replyWords (coreInstructions input.state)
    , \input ->
        decisions
            (\qid -> replacedNote input.state.run input.logged qid <> mergedNotes input qid)
            (quoteOf input)
            (pointedAnswer input)
            input.state
            input.logged
    , withoutUser
    , owed
    , \input -> epics input.state.epics
    , \input -> tasks input.state.run (fans input)
    , \input -> heldWakes input.state.run (fans input)
    , workers
    , \input -> openGaps input.state.run input.state.gaps
    , \input -> stopgaps input.state.run input.state.stopgaps
    , labels
    , \input ->
        childRuns
            (\run -> resumeCommand (Just run) Nothing)
            input.notesDirs
            (fans input)
    , sessions
    , liveState
    ]

-- | The run, its role (the flow it leads), where it stands and its Fuel.
header :: Input -> Text
header input =
    "resume run "
        <> runIdText input.state.run
        <> " ("
        <> flowText (runFlowName input.state.start.flow)
        <> "), "
        <> standingText (standingOf input.state)
        <> " at "
        <> stateNameText (askedAt input.state)
        <> ", fuel "
        <> fuelName (fuelOf input.state)

{- | The lead's Fuel rows at the level the run recorded, never at 'fuelOf''s
default: rows at a level nobody chose would mislead.
-}
fuelRows :: Input -> [Section]
fuelRows input = foldMap shown (fuelBlock flow =<< input.state.fuel)
  where
    flow = runFlowName input.state.start.flow
    shown block = case Text.lines block of
        [] -> []
        heading : rows -> spaced [Section (Just heading) rows]

-- | Where a run stands, as the header names it.
standingText :: Standing -> Text
standingText = \case
    RunActive -> "active"
    RunStopped _ -> "stopped"
    RunFinished -> "finished"

{- | The run's goal in the user's words, or its spawner's brief, in full: a
spawned lead's bind logs that brief as its goal. With none, the command that
logs it. It prints whole whatever its tier ('currentGoal'). A fleet
run archives each goal once done, so its line names the goal by its seq.
-}
goal :: Input -> [Section]
goal input = case (currentGoal input.state, goalOf input.state) of
    (Just (n, text), _)
        | input.state.start.flow == Leads Fleet ->
            line ("goal: " <> instructionLine n GoalInstruction text)
        | isLong text ->
            [ blocked
                ( "goal, its start alone. Load it whole with `"
                    <> storedLoad (EventRef input.state.run n)
                    <> "`:"
                )
                (Text.take goalStart (verbatimText text))
            ]
        | otherwise -> goalWords n text
    (Nothing, Just _) -> line "goal: none open, each is archived"
    (Nothing, Nothing) -> line ("goal: none - log it: " <> missingFix NoGoal)
  where
    line text = [Section Nothing [text]]
    goalWords n text =
        let said = readingOf input.state n text
            words' = verbatimText (standing said)
         in blocked "goal:" (fromMaybe words' (pointerFor input TheGoal words'))
                : case said of
                    Plainly _ -> []
                    Beside _ edit -> [blocked "goal as the agent wrote it:" (verbatimText edit)]

-- | The characters a goal too long to print starts with.
goalStart :: Int
goalStart = 4000

-- | An instruction's words, and the agent's larger edit of them.
instructionWords :: Input -> Natural -> Verbatim -> Text
instructionWords input n text = case readingOf input.state n text of
    Plainly words' -> quoteOf input n (verbatimText words') <> merged
    Beside words' edit ->
        quoteOf input n (verbatimText words')
            <> " ("
            <> editLine edit
            <> ")"
            <> merged
  where
    merged = foldMap ("\n  " <>) (mergedRows input.state.run (mergedUnder input n))

-- | The answer, its words in another text pointed at.
pointedAnswer :: Input -> Answer -> Answer
pointedAnswer input answer =
    answer
        { given = case answer.given of
            Chose text -> Chose (instead text)
            Other text -> Other (instead text)
        }
  where
    instead text = fromMaybe text (pointerFor input (AnAnswer answer.about.qid) text)

-- | A line for each item but a message under a question's answers: messages print there.
mergedNotes :: Input -> QId -> [Text]
mergedNotes input qid =
    mergedRows
        input.state.run
        [ item
        | item <- indexOf input
        , itemSeq item.ref `elem` underQuestion input.state (kept input) qid
        , case item.ref of MessageItem _ _ -> False; _ -> True
        ]

-- | How many of the user's messages the log holds, and when the last was sent.
messagesSaved :: Input -> [Section]
messagesSaved input = case nonEmpty [m.sent | line <- kept input, OfNote (UserMessage m) <- [line.event]] of
    Nothing -> []
    Just sent ->
        [ Section
            Nothing
            [ "messages saved: "
                <> tshow (length sent)
                <> ", last at "
                <> timeText (maximum sent)
            ]
        ]

{- | The user's core instructions in force, newest first. The goal the goal
line shows is left out; an older goal still in force keeps its line and seq.
One moved out of core is an item of its tier.
-}
coreInstructions :: RunState -> [(Natural, Instruction)]
coreInstructions state =
    [ (n, instruction)
    | (n, instruction) <- Map.toDescList state.instructions
    , Map.lookup n state.tiers == Just Core
    , not (isCurrentGoal state n)
    , not (isMerged state.memory n)
    ]

-- | Where the run works: its worktree and repo, its PR and its notes dir.
place :: Input -> [Section]
place input =
    titled
        "where:"
        [ "worktree: "
            <> Text.pack (absPathText worktree)
            <> "   repo: "
            <> maybe "none" repoText repo
        , "pr: " <> maybe "none yet" urlText (recordedPr input.state)
        , "notes dir: " <> Text.pack input.state.start.notes
        ]
  where
    (worktree, repo) = placeOf input.state.start (kept input)

{- | How a fresh session takes an active run over, from any worktree: only
init binds a session. A stopped run is reopened first, saying why; a
finished one takes no one over.
-}
takeOver :: Input -> [Text]
takeOver input = case standingOf input.state of
    RunActive ->
        [ "take over: "
            <> resumeInit run
            <> "   (takes run "
            <> runIdText run
            <> " over, binds this session)"
        ]
    RunStopped _ ->
        [ "reopen: "
            <> reopenInit run "\"<why>\""
            <> "   (takes stopped run "
            <> runIdText run
            <> " over where it stopped, binds this session)"
        ]
    RunFinished -> []
  where
    run = input.state.run

{- | What moved the run after its latest handover, oldest first: each step
taken, each override, each plan change and each question asked since and still open, the newest
'sinceCap' of them. Printed at all, it marks the handover's next steps stale.
-}
sinceHandover :: Input -> [Section]
sinceHandover input = foldMap (since . fst) (lastHandover input)
  where
    since n =
        let moved = foldMap movedBy (filter ((> n) . (.seq)) (kept input))
         in titled
                ( "since the handover ("
                    <> tshow (length moved)
                    <> ", its next steps may be stale):"
                )
                (newestOnes sinceCap ("state dump " <> runIdText input.state.run) moved)
    movedBy line =
        map
            (\what -> here input line.seq <> " " <> what)
            ( [eventType line.event | Took {} <- [line.event]]
                <> [ "overridden to " <> stateNameText to <> ": " <> why
                   | OfEngine (Overridden to why) <- [line.event]
                   ]
                <> [ "plan changed: " <> oneLineText (flattened (verbatimText words'))
                   | OfPlanning (PlanChanged words') <- [line.event]
                   ]
                <> [ "asked "
                        <> kindName asking.question.kind
                        <> ": "
                        <> oneLineText asking.question.text
                   | OfQuestion (Asked asking _) <- [line.event]
                   , asking.question.qid `elem` [p.asking.question.qid | p <- input.state.pending]
                   ]
            )

-- | The items only a run the user started owes or lacks: none in any other run.
userStarted :: Principal -> [a] -> [a]
userStarted = \case
    ByUser _ -> id
    ByRole {} -> const []
    ByCaller _ -> const []

{- | What the user owes the run: each epic's final PR to merge, then what
the user must do by hand, oldest first, then each forwarded question's
answer. Epics and answers wait on the user only in a run the user started;
a need waits on the user in any run.
-}
owed :: Input -> [Section]
owed input =
    titled
        "owed to the user:"
        ( userStarted principal (owedMerges input.state.epics)
            <> map (uncurry (needLine input.state.run)) (Map.toList input.state.needs)
            <> userStarted principal (owedAnswers input.state.pending)
        )
  where
    principal = input.state.start.principal

{- | Every ruling of the run and every answer that came down, in full,
oldest first, so the decisions the later ones build on lead: each at the
latest line that decided it, with this note on its answer and the user's
later words under it.
-}
decisions ::
    (QId -> [Text]) ->
    -- | The user's words of the line at this seq, as the packet quotes them.
    (Natural -> Text -> Text) ->
    (Answer -> Answer) ->
    RunState ->
    NonEmpty Envelope ->
    [Section]
decisions noteOn quote pointed state logged =
    titled
        ("decisions (" <> tshow (length decided) <> ", oldest first):")
        (concat decided)
  where
    decided =
        reverse
            ( mapMaybe
                (`Map.lookup` lines')
                -- The same answer logged again is no news: the newest line names it.
                (nubOrd (reverse (foldMap decidedBy (keptOf logged))))
            )
    later = laterWords quote state logged
    lines' =
        Map.fromList
            ( [(qid, [words']) | (qid, words') <- later.alone]
                <> [ (ruling.qid, rulingLine ruling : editUnder edit <> later.under ruling.qid)
                   | (ruling, edit) <- rulingsRead state (keptOf logged)
                   ]
                <> [ ( qid
                     , answerLine (pointed answer) : editUnder edit <> noteOn qid <> later.under qid
                     )
                   | (answer, edit) <- answersRead state (keptOf logged)
                   , let qid = answer.about.qid
                   ]
            )
    decidedBy line =
        [qid | OfQuestion (RuledOn qid _) <- [line.event]]
            <> [qid | OfQuestion (Answered qid _ _ _) <- [line.event]]
            <> [ about.question
               | OfNote (Instructed Instruction {about = Just about} _) <- [line.event]
               ]

{- | The decisions the run logged as made without the user, important first,
then newest first, each on one line cut to 'decisionWidth'.
-}
withoutUser :: Input -> [Section]
withoutUser input =
    titled
        ("decided without the user (" <> tshow (length made) <> "):")
        ( capped
            "state show"
            [ here input n <> " " <> cut decisionWidth (decisionLine decision)
            | (n, decision) <- byWeight ((.weight) . snd) (reverse made)
            ]
        )
  where
    made =
        [(line.seq, d) | line <- kept input, Observed (DecisionMade d) <- [line.event]]

-- | The characters of a decision's line the packet shows: @state show@ prints it whole.
decisionWidth :: Int
decisionWidth = 300

{- | Each subagent at work: its span, role and topic. Then each one a restart
lost, with its agent id where known, until a handover follows that restart:
the old process may still run it, so it is never called dead. One that started
again is at work under its new span.
-}
workers :: Input -> [Section]
workers input =
    counted
        "open workers"
        [workerLine worker | worker@(spanId, _) <- spans, isOpen spanId]
        <> counted
            "lost at a restart"
            [ workerLine worker <> foldMap agentText (Map.lookup spanId input.state.agents)
            | worker@(spanId, _) <- spans
            , isLost spanId
            ]
  where
    counted title rows = titled (title <> " (" <> tshow (length rows) <> "):") rows
    workerLine (spanId, started) =
        here input spanId.spanSeq
            <> " "
            <> roleText started.role
            <> " - "
            <> briefTopic started.brief
    agentText (AgentId agent) = ", agent " <> agent
    lines' = kept input
    spans = spansOf lines'
    isOpen = spanOpen input.state
    isLost spanId =
        not (isOpen spanId)
            && isNothing (lastEnd lines' spanId)
            && Continues spanId `notElem` map ((.origin) . snd) spans
            && not (handedOverSince spanId)
    -- A handover after the restart that lost this span: its reader was told.
    handedOverSince spanId =
        or
            [ spanId.spanSeq < line.seq && line.seq < handedOver
            | Just (handedOver, _) <- [lastHandover input]
            , line@Envelope {event = OfEngine Restarted} <- lines'
            ]

-- | A brief's first line that says something other than its Fuel, else its Fuel line.
briefTopic :: Text -> Text
briefTopic brief = fromMaybe "" (find (not . isFuel) said <|> listToMaybe said)
  where
    said = filter (not . Text.null . Text.strip) (Text.lines brief)
    isFuel = Text.isPrefixOf "Fuel:"

-- | Each label's count of lines and its newest, by label, with the command that loads its lines.
labels :: Input -> [Section]
labels input = case Map.toList (labelled (kept input)) of
    [] -> []
    byLabel ->
        titled
            ( "labels: "
                <> Text.intercalate
                    ", "
                    [ runLabelText label
                        <> " "
                        <> tshow (length seqs)
                        <> " (last "
                        <> here input (NonEmpty.last seqs)
                        <> ")"
                    | (label, seqs) <- byLabel
                    ]
            )
            [ "load: "
                <> sqlLoad
                    ( "select seq, type, data from events where run_id = "
                        <> run
                        <> " and seq in (select event_seq from labels where run_id = "
                        <> run
                        <> " and label = "
                        <> sqlText (runLabelText label)
                        <> ") order by seq"
                    )
            | (label, _) <- byLabel
            ]
  where
    run = sqlText (runIdText input.state.run)

-- | Each harness session, as @v_sessions@ has it: from its first line in the run to its last.
sessions :: Input -> [Section]
sessions input =
    titled
        "sessions:"
        [ Text.unwords
            [ sid
            , maybe "-" (\s -> let Harness name = s.harness in name) started
            , timeText (minimum (fmap (.ts) lines'))
            , "to"
            , timeText (maximum (fmap (.ts) lines'))
            , "transcript"
            , maybe "-" (Text.pack . absPathText) ((.transcript) =<< started)
            ]
        | (SessionId sid, lines') <- sessionsOf input
        , let started =
                lastMaybe
                    [s | line <- toList lines', OfEngine (SessionStarted s) <- [line.event]]
        ]

-- | CI and mergeable state are live GitHub reads: the run's own PR's commands.
liveState :: Input -> [Section]
liveState input = foldMap (reads' . urlText) (recordedPr input.state)
  where
    reads' url =
        [ Section
            Nothing
            [ "live state (not in the log): gh pr checks "
                <> url
                <> "; gh pr view "
                <> url
                <> " --json mergeable"
            ]
        ]

-- | The lines replay keeps: every fact of the packet reads these alone.
kept :: Input -> [Envelope]
kept input = keptOf input.logged

-- | The lines of a log replay keeps: voids and the lines they name out.
keptOf :: (Foldable t) => t Envelope -> [Envelope]
keptOf = fst . unvoided . toList

-- | A line of this run, as @<run>:<seq>@.
here :: Input -> Natural -> Text
here input = numberedText input.state.run

fans :: Input -> [TaskWork]
fans input = Map.elems input.state.fans

lastHandover :: Input -> Maybe (Natural, Handover)
lastHandover input = lastMaybe [(line.seq, h) | line <- kept input, HandedOver h <- [line.event]]

-- | The run's lines of each session, in the order each session first wrote one.
sessionsOf :: Input -> [(SessionId, NonEmpty Envelope)]
sessionsOf input = grouped [(sid, line) | line <- kept input, Just sid <- [line.session]]
  where
    grouped = \case
        [] -> []
        (sid, line) : rest ->
            (sid, line :| [other | (s, other) <- rest, s == sid])
                : grouped [p | p@(s, _) <- rest, s /= sid]

-- | The lines since a handover the packet prints.
sinceCap :: Int
sinceCap = 15
