{- | @state resume@'s packet (#552's Appendix B section E, tiered by #651):
what a fresh agent needs to take a run up again, as titled sections
("Processes.Handover.View.Section"). What it acts on first leads: the last
agent's summary and next steps, where the run stands and its open questions.
Core is printed in full: every kernel fact, then the core notes, the plan and
the other files. Every useful item is one line with its cost and the command
that loads it; the archive is a count. A pure function of the run's log, so the
same log prints the same bytes, and the log cut after line @k@ prints the packet
as it was then.

Each kernel fact is one function of the 'Input', in the order 'kernelFacts'
lists: a new one is one more entry there. The items and their costs are
"Processes.Handover.Logic.Packet"'s index.
-}
module App.Resume (
    Input (..),
    coreFiles,
    ContextCall (..),
    contextCalls,
    contextObserved,
    coreSize,
    costText,
    indexOf,
    itemName,
    keptOf,
    loadedItems,
    packetSections,
    takeoverSections,
    coreSections,
    shortName,
    Missing (..),
    missingOf,
    missingFix,
    plannedScope,
) where

import App.Command (
    Command (HandOver, InitResume, Resume, ShowStored),
 )
import App.Render (fuelBlock)
import App.Route qualified as Route
import App.RunTexts (fileName)
import App.Show (
    LaterWords (..),
    aboutText,
    answerLine,
    epicRow,
    gapHeadline,
    labelled,
    laterWords,
    pendingLines,
    replacedNote,
 )
import App.ShowTarget (ShowTarget (LineOf))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Foldable (toList)
import Data.List (find, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Engine.Graph.Flow (roleText)
import Engine.Graph.Step (SomeOutcome (..), stateNameText)
import Engine.Plan.Work (
    Breakdown (..),
    ChildRun (..),
    Work (..),
    asWork,
    latest,
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (handoverReasonText, stopToken, tokenWordName)
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
 )
import Engine.Run.Stored.Event (EngineEvent (..), Session (..), Start (..))
import Engine.Run.Stored.Principal (ChildTask (..), Principal (..))
import Engine.Run.Stored.Span (Harness (..), SpanStart (..), TokenWord (..))
import Facts.Gaps.Api (Gap (..), Severity (Blocker), Tracked (..), isOpen)
import Facts.Notes.Api (
    About (..),
    Instruction (..),
    InstructionKind (GoalInstruction, PermissionInstruction),
    NoteEvent (..),
    Stopgap (..),
    StopgapAt (..),
    instructionKindText,
    stopgapKeyText,
 )
import Facts.Planning.Api (Outcome (..))
import Facts.Questions.Api (
    Asking (..),
    Need (..),
    Pending (..),
    Question (..),
    QuestionEvent (..),
    Waits (..),
    kindName,
    rulingLine,
 )
import Facts.Workgraph.Api (
    ReadyEpic (..),
    TaskState (Parked),
    TaskWork,
    childTaskId,
    pullRequest,
    stageName,
    taskStateKind,
 )
import Facts.Workgraph.Api qualified as Task
import Facts.Workgraph.Logic.Epic (Epic (..))
import Numeric.Natural (Natural)
import Processes.Handover.Api (
    Cost (..),
    Digest (..),
    Freshness (..),
    Item (..),
    ItemRef (..),
    Note (..),
    Section (..),
    Span (..),
    big,
    bigCutoff,
    blocked,
    coreTokens,
    costTokens,
    digestLabel,
    fileLoad,
    itemLoad,
    itemSeq,
    newestOnes,
    resumeCommand,
    sectionLines,
    sectionText,
    table,
    titled,
    tokensText,
 )
import Processes.Handover.Api qualified as Packet
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (Tokens (..))
import Processes.Hooks.Api (Called (..))
import Processes.Hooks.Data.Stored.Observation (
    Observation (..),
    observationType,
 )
import Run.Catalog (AnyOutcome (..), Layer (..))
import Run.Claim (Claim (..), latestClaim)
import Run.Commands (reopenInit, resumeInit)
import Run.Event (
    Envelope (..),
    Event (..),
    artifactsOf,
    eventType,
    placeOf,
    spansOf,
 )
import Run.Fold (unvoided)
import Run.Lifecycle (Standing (..))
import Run.State (
    Answer (..),
    RunState (..),
    askedAt,
    currentGoal,
    fuelOf,
    goalOf,
    isCurrentGoal,
    recordedPr,
    standingOf,
 )
import Run.Table (Steps)
import Shared.List (lastMaybe)
import Shared.Show (clippedLine, jsonText, onOneLine, quoted, sqlLoad, sqlText)
import Shared.Stored.Artifact (
    Artifact (..),
    Blob (..),
    FileArtifact (..),
    FileRef (..),
    absPathText,
    fileKindText,
    snapshotted,
    uriText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.FlowName (LedFlow (Fleet), flowText)
import Shared.Stored.Fuel (fuelName)
import Shared.Stored.IJson (ijsonValue)
import Shared.Stored.Id (
    RunId,
    SessionId (..),
    SpanId (..),
    TaskRef (..),
    numberedText,
    runIdText,
 )
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.RunLabel (runLabelText)
import Shared.Stored.StepArtifact (
    RunFlow (Leads),
    Task (..),
    baseText,
    epicNameText,
    nonBlankText,
    pathWord,
    repoText,
    runFlowName,
    shortSha,
    taskIdText,
    urlText,
 )
import Shared.Stored.Text (Verbatim, oneLineText, verbatimText)
import Shared.Stored.Tier (Tier (..), tierFlag, tierPriority, tierText)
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
    itemised = apartFromFacts state (Packet.index state.tiers logged)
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
                    <> decisions (const []) state logged
                )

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
        `NonEmpty.appendList` ( usefulTier input items
                                    <> archiveTier input items
                                    <> loadingRule (coreSize input)
                              )
  where
    items = itemsOf input

-- | The packet's sections up to the end of its core: all before the useful list.
coreSections :: Input -> NonEmpty Section
coreSections input = coreUnder (resumeOpening input) input

resumeOpening :: Input -> [Text]
resumeOpening input = header input : takeOver input

coreUnder :: [Text] -> Input -> NonEmpty Section
coreUnder opening input =
    Section Nothing (opening <> [""])
        :| factsOf input
        <> fuelRows input
        <> spaced (map (coreItem input) (sortOn (coreRank . (.ref)) core))
  where
    core = [item | item <- itemsOf input, item.tier == Core]

-- | Where core prints an item: the notes, then the plan, then the rest.
coreRank :: ItemRef -> Int
coreRank = \case
    NoteItem _ _ -> 0
    FileItem _ file | file.kind == Artifact.Plan -> 1
    FileItem _ _ -> 2
    UrlItem {} -> 2
    InstructionItem _ _ -> 2
    SpanItem _ -> 2

-- | These sections under a blank line, nothing for none.
spaced :: [Section] -> [Section]
spaced = \case
    [] -> []
    sections -> Section Nothing [""] : sections

-- | The items the packet prints or lists beside its facts.
itemsOf :: Input -> [Item]
itemsOf input = apartFromFacts input.state (indexOf input)

{- | Every item of the run, tiered ("Processes.Handover.Logic.Packet"), the
instructions the facts print among them. A core file that repeats the goal
costs nothing: the packet prints its text once.
-}
indexOf :: Input -> [Item]
indexOf input =
    [ if repeatsGoal input item then item {cost = Sized (Tokens 0)} else item
    | item <- Packet.index input.state.tiers (kept input)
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

-- | Whether a core item is a file whose stored text is the current goal's, outer blanks aside.
repeatsGoal :: Input -> Item -> Bool
repeatsGoal input item = case item.ref of
    FileItem n _ -> case item.tier of
        Core ->
            any
                ((`elem` body n) . Text.strip . verbatimText . snd)
                (currentGoal input.state)
        Useful -> False
        Archive -> False
    NoteItem _ _ -> False
    UrlItem {} -> False
    InstructionItem _ _ -> False
    SpanItem _ -> False
  where
    body n = storedText <$> Map.lookup n input.bodies
    storedText (Blob bytes) = Text.strip (decodeUtf8Lenient bytes)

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
    [ handover
    , sinceHandover
    , place
    , openQuestions
    , goal
    , instructions
    , \input ->
        decisions (replacedNote input.state.run input.logged) input.state input.logged
    , owed
    , epics
    , tasks
    , heldWakes
    , openWorkers
    , openGaps
    , stopgaps
    , labels
    , childRuns
    , sessions
    , liveState
    ]

{- | A core item in full: a note's text, a file's stored bytes, a URL. A file
whose bytes the run never stored prints its line and the command that loads it.
One that repeats the goal prints its line alone. Its digests follow, a line
each, in its section, titled by the item's first line: a page that starts at a
digest names the item.
-}
coreItem :: Input -> Item -> Section
coreItem input item
    | null item.digests = printed
    | otherwise =
        Section
            (listToMaybe shown)
            (drop 1 shown <> table (map (digestRow input) item.digests))
  where
    printed = coreBody input item
    shown = sectionLines printed

-- | The item alone, without its digests.
coreBody :: Input -> Item -> Section
coreBody input item = case item.ref of
    NoteItem n note ->
        blocked
            ( "note "
                <> quoted note.topic
                <> bigMark item.cost
                <> " "
                <> here input n
                <> ":"
            )
            note.text
    FileItem n file
        | repeatsGoal input item ->
            Section
                Nothing
                [ Text.unwords
                    [ fileKindText file.kind
                    , here input n
                    , Text.pack (absPathText file.ref.path) <> ":"
                    , "the goal above, word for word"
                    ]
                ]
    FileItem n file -> case Map.lookup n input.bodies of
        Just (Blob bytes) ->
            blocked
                ( Text.unwords
                    [ fileKindText file.kind
                    , here input n
                    , Text.pack (absPathText file.ref.path) <> bigMark item.cost
                    , costText item.cost
                    , "tok:"
                    ]
                )
                (decodeUtf8Lenient bytes)
        Nothing -> row
    UrlItem n kind uri ->
        Section Nothing [Text.unwords [urlKindText kind, here input n, uriText uri]]
    InstructionItem _ _ -> row
    SpanItem _ -> row
  where
    row = Section Nothing (table [itemRow input item])

{- | Each useful item, one line each, with its cost and the command that
loads it, and its digests indented under it.
-}
usefulTier :: Input -> [Item] -> [Section]
usefulTier input items =
    spaced $ case foldMap rowsOf (filter ((== Useful) . (.tier)) items) of
        [] -> [Section Nothing [tierTitle Useful <> ": none"]]
        rows -> titled (tierTitle Useful <> ": load on demand") (table rows)
  where
    rowsOf item = itemRow input item : map (digestRow input) item.digests

{- | The archive: how many items and log lines, what they cost and the one
command that loads the log. Archived notes and spans are in the log; an
archived file's bytes are not, so its cost adds to the log's. An archived
item's digests count as items too.
-}
archiveTier :: Input -> [Item] -> [Section]
archiveTier input items =
    spaced $
        titled
            ( tierTitle Archive
                <> ": "
                <> tshow (length archived + length digests)
                <> " items and "
                <> tshow (length input.logged)
                <> " events, "
                <> tokensText
                    ( Tokens
                        ( logCost
                            + sum [costTokens i.cost | i <- archived, FileItem {} <- [i.ref]]
                            + sum [(Packet.fileCost d.file).tokenCount | d <- digests]
                        )
                    )
                <> " tok"
            )
            ["state dump " <> runIdText input.state.run]
  where
    archived = [item | item <- items, item.tier == Archive]
    digests = foldMap (.digests) archived
    logCost = (Packet.cost input.logBytes).tokenCount

-- | How to load the tiers, with this run's core cost and the BIG cutoff.
loadingRule :: Tokens -> [Section]
loadingRule core =
    spaced
        [ Section
            (Just "How to load:")
            [ "- Core is " <> tokensText core <> " tok."
            , "- Load a core item now when only its load command or URL is above."
            , "- Load a useful item when your task touches its topic."
            , "- BIG = over "
                <> tokensText bigCutoff
                <> " tok: read its digest, or have a researcher make one"
            , "  and register it with `state artifact <path> --kind "
                <> fileKindText Artifact.Research
                <> " --label "
                <> runLabelText digestLabel
                <> " --from <seq> "
                <> tierFlag Useful
                <> "`."
            ]
        ]

-- | A tier's section title, with its weight.
tierTitle :: Tier -> Text
tierTitle tier = tierText tier <> " [" <> tierPriority tier <> "]"

{- | An item's line: its name, BIG when it is, its cost and the command that
loads it. A permission's also says that it still holds.
-}
itemRow :: Input -> Item -> [Text]
itemRow input item =
    [ itemName item.ref <> stillHolds item.ref <> bigMark item.cost
    , costText item.cost
    , itemLoad input.state.run item.ref
    ]

-- | What a permission's line adds: the run keeps the user's yes at any tier.
stillHolds :: ItemRef -> Text
stillHolds = \case
    InstructionItem _ instruction
        | instruction.kind == PermissionInstruction -> " (still the user's yes)"
        | otherwise -> ""
    NoteItem _ _ -> ""
    FileItem _ _ -> ""
    UrlItem {} -> ""
    SpanItem _ -> ""

{- | A digest's line under its item: BIG when it is, stale when its source
has a newer snapshot.
-}
digestRow :: Input -> Digest -> [Text]
digestRow input d =
    [ "  "
        <> runLabelText digestLabel
        <> bigMark (Sized tokens)
        <> case d.freshness of
            Fresh -> ""
            Stale -> "  stale"
    , tokensText tokens
    , fileLoad input.state.run d.seq d.file
    ]
  where
    tokens = Packet.fileCost d.file

-- | The mark after a name that costs over 'bigCutoff', else nothing.
bigMark :: Cost -> Text
bigMark = \case
    Sized tokens | big tokens -> "  BIG"
    Sized _ -> ""
    Unsized -> ""

-- | What an item is, in a few words.
itemName :: ItemRef -> Text
itemName = \case
    NoteItem _ note -> "note " <> quoted note.topic
    FileItem _ file -> fileName file
    UrlItem _ kind _ -> urlKindText kind
    InstructionItem _ instruction ->
        instructionKindText instruction.kind
            <> " "
            <> shortName (verbatimText instruction.text)
    SpanItem s -> "span " <> roleText s.role <> " " <> tshow s.spanId.spanSeq

{- | A text cut to a short name and quoted, on one line whatever it holds: no
line break or terminal escape in it can fake a line.
-}
shortName :: Text -> Text
shortName = quoted . clippedLine nameWidth . onOneLine

-- | The characters of a text its short name holds.
nameWidth :: Int
nameWidth = 60

costText :: Cost -> Text
costText = \case
    Sized tokens -> tokensText tokens
    Unsized -> "-"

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
        | otherwise -> [blocked "goal:" (verbatimText text)]
    (Nothing, Just _) -> line "goal: none open, each is archived"
    (Nothing, Nothing) -> line ("goal: none - log it: " <> missingFix NoGoal)
  where
    line text = [Section Nothing [text]]

{- | The user's core instructions in force, newest first, each in the user's
own words, by the bare seq @--replaces@ takes. The goal the goal line shows is
left out; an older goal still in force keeps its line and seq. One moved out of
core is an item of its tier. Words chief relayed on a question name it and its reply, as other
parts of them may answer other runs.
-}
instructions :: Input -> [Section]
instructions input =
    titled
        ("instructions (" <> tshow (length active) <> ", newest first):")
        [ Text.unwords
            ( [instructionLine n instruction.kind instruction.text]
                <> foldMap (pure . aboutText) instruction.about
            )
        | (n, instruction) <- active
        ]
  where
    active =
        [ (n, instruction)
        | (n, instruction) <- Map.toDescList input.state.instructions
        , Map.lookup n input.state.tiers == Just Core
        , not (isCurrentGoal input.state n)
        ]

-- | An instruction in one line, by the seq that logged it.
instructionLine :: Natural -> InstructionKind -> Verbatim -> Text
instructionLine n kind text =
    Text.unwords [tshow n, instructionKindText kind, quoted (verbatimText text)]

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

-- | The latest handover: why, its summary and its next steps, in full.
handover :: Input -> [Section]
handover input = foldMap told (lastHandover input)
  where
    told (n, handedOver) =
        blocked
            ( "handover "
                <> here input n
                <> " ("
                <> handoverReasonText handedOver.reason
                <> "):"
            )
            (verbatimText handedOver.summary)
            : titled
                "next:"
                ( zipWith
                    (\i step -> tshow i <> ". " <> verbatimText step)
                    [1 :: Int ..]
                    (toList handedOver.next)
                )

{- | What moved the run after its latest handover, oldest first: each step
taken, each override and each question asked since and still open, the newest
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
        ( userStarted
            principal
            [ "- merge epic "
                <> epicNameText name
                <> " ("
                <> stageName epic
                <> ", "
                <> urlText ready.pr
                <> ")"
            | (name, epic@(Ready ready)) <- Map.toList input.state.epics
            ]
            <> map (uncurry needLine) (Map.toList input.state.needs)
            <> userStarted
                principal
                ( capped
                    "state pending"
                    [ "- answer " <> qidText p.asking.question.qid
                    | p <- reverse input.state.pending
                    , ForAnswer <- [p.waits]
                    ]
                )
        )
  where
    principal = input.state.start.principal
    needLine n need =
        Text.unwords
            ( ["- do", here input n, quoted (nonBlankText need.text)]
                <> [ "blocks "
                        <> Text.intercalate "," (map (taskIdText . (.task)) (toList need.blocks))
                   | not (null need.blocks)
                   ]
                <> ["at " <> uriText url | Just url <- [need.url]]
            )

-- | The run's epics by name, each at its stage.
epics :: Input -> [Section]
epics input =
    titled
        "epics:"
        [epicRow name epic | (name, epic) <- Map.toList input.state.epics]

{- | The tasks of each fan-out's breakdown, in its order, with the columns
the fold knows: first those of each breakdown a later one replaced, as
they stood then.
-}
tasks :: Input -> [Section]
tasks input =
    concat
        [ titled
            (title listed.seq)
            ( table
                ( ["id", "status", "at_work", "base", "pr", "head", "child run"]
                    : map (taskRow fan) (Work.nodesOf Task.kind fan)
                )
            )
        | current <- fans input
        , (title, fan) <-
            map ((replacedTitle,) . asWork) current.replaced <> [(currentTitle, current)]
        , Just listed <- [fan.breakdown]
        ]
  where
    currentTitle n = "tasks (breakdown " <> here input n <> ", in breakdown order):"
    replacedTitle n = "tasks (breakdown " <> here input n <> ", replaced by a later one):"

{- | A task's row. Its status is Appendix B section F's: a task an agent
took is running until a @task@ event moves it, and planned again once a
restart leaves it no child run.
-}
taskRow :: TaskWork -> Task -> [Text]
taskRow fan task =
    [ taskIdText task.id
    , status
    , if atWork then "yes" else "no"
    , baseText task.base
    , maybe "-" urlText (pullRequest fan task.id)
    , -- A short sha, as git abbreviates one.
      maybe "-" shortSha (Map.lookup task.id fan.notes.heads)
    , maybe "-" (runIdText . (.child.run)) (lastMaybe children)
    ]
        <> extra
  where
    atWork = task.id `elem` fan.atWork
    children = Work.childrenOf Task.kind fan task.id
    (status, extra) = case (Work.statusOf fan task.id, null children && not atWork) of
        (Just moved@(Parked why _), _) -> (taskStateKind moved, ["reason: " <> why])
        (Just moved, _) -> (taskStateKind moved, [])
        (Nothing, True) ->
            ( "planned"
            , ["after " <> Text.unwords (map taskIdText task.deps) | not (null task.deps)]
            )
        (Nothing, False) -> ("running", [])

heldWakes :: Input -> [Section]
heldWakes input =
    titled
        ("held wakes (" <> tshow (length held) <> "):")
        (capped ("state dump " <> runIdText input.state.run) (reverse held))
  where
    held =
        [ taskIdText task <> " " <> urlText url
        | fan <- fans input
        , (task, url) <- fan.notes.held
        ]

openQuestions :: Input -> [Section]
openQuestions input =
    titled
        ("open questions (" <> tshow (length open) <> "):")
        (capped "state pending" (reverse open))
  where
    open = pendingLines input.state

{- | Every ruling of the run and every answer that came down, in full,
oldest first, so the decisions the later ones build on lead: each at the
latest line that decided it, with this note on its answer and the user's
later words under it.
-}
decisions :: (QId -> [Text]) -> RunState -> NonEmpty Envelope -> [Section]
decisions noteOn state logged =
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
    later = laterWords state logged
    lines' =
        Map.fromList
            ( [(qid, [words']) | (qid, words') <- later.alone]
                <> [ (ruling.qid, rulingLine ruling : later.under ruling.qid)
                   | ruling <- state.rulings
                   ]
                <> [ (qid, answerLine answer : noteOn qid <> later.under qid)
                   | answer <- state.answers
                   , let qid = answer.about.qid
                   ]
            )
    decidedBy line =
        [qid | OfQuestion (RuledOn qid _) <- [line.event]]
            <> [qid | OfQuestion (Answered qid _ _ _) <- [line.event]]
            <> [ about.question
               | OfNote (Instructed Instruction {about = Just about} _) <- [line.event]
               ]

{- | Each subagent the run spawned that has not ended: its span, role and
the first line of its brief.
-}
openWorkers :: Input -> [Section]
openWorkers input =
    titled
        ("open workers (" <> tshow (length open) <> "):")
        [ here input spanId.spanSeq
            <> " "
            <> roleText started.role
            <> " - "
            <> firstLine started.brief
        | (spanId, started) <- open
        ]
  where
    open =
        [ (spanId, started)
        | (spanId, started) <- spansOf (kept input)
        , spanId `notElem` ended
        ]
    ended =
        [spanId | line <- kept input, OfEngine (SpanEnded spanId _ _ _) <- [line.event]]
    firstLine =
        fromMaybe "" . find (not . Text.null . Text.strip) . Text.lines

{- | The gaps still open, a fix proposed counting as open: each blocker in
full, oldest first and once per text, then a count of the rest. The header
counts them all, and the blockers among them.
-}
openGaps :: Input -> [Section]
openGaps input =
    titled
        ( "open gaps ("
            <> tshow (length open)
            <> ", "
            <> tshow (length blockers)
            <> " blocker):"
        )
        ( [ here input n <> " " <> gapHeadline gap
          | (n, gap) <- nubOrdOn (gapHeadline . snd) blockers
          ]
            <> [ "... " <> tshow rest <> " more, none a blocker: state show"
               | let rest = length open - length blockers
               , rest > 0
               ]
        )
  where
    open = [(n, tracked.gap) | (n, tracked) <- input.state.gaps, isOpen tracked.status]
    blockers = sortOn fst [(n, gap) | (n, gap) <- open, gap.severity == Blocker]

{- | Each stopgap in force, its line, scope, key, value and reason inline:
what an agent recorded when no typed command fit, and when and why, so a
stale one shows. Nothing the kernel decides reads them.
-}
stopgaps :: Input -> [Section]
stopgaps input =
    titled
        ( "stopgaps ("
            <> tshow (Map.size input.state.stopgaps)
            <> ", never read by the kernel):"
        )
        [ Text.unwords
            [ here input stopgap.seq
            , maybe "run" (taskIdText . (.task)) at.scope
            , stopgapKeyText at.key
            , jsonText (ijsonValue stopgap.value)
            , "-"
            , nonBlankText stopgap.reason
            ]
        | (at, stopgap) <- Map.toList input.state.stopgaps
        ]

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

-- | Every child run of the run's fan-outs, with its notes dir and the command that resumes it.
childRuns :: Input -> [Section]
childRuns input =
    titled
        "child runs:"
        ( concat
            [ [ Text.unwords
                    [ runIdText childRun.child.run
                    , case childTaskId childRun.child of
                        Tasked task -> taskIdText task
                        Untasked -> "-"
                    , standing
                    , token
                    , "notes dir"
                    , maybe "-" Text.pack (Map.lookup childRun.child.run input.notesDirs)
                    ]
              , "  load: " <> resumeCommand (Just childRun.child.run) Nothing
              ]
            | fan <- fans input
            , childRun <- fan.children
            , let (standing, token) = said (latest childRun)
            ]
        )
  where
    said = \case
        Nothing -> ("active", "-")
        Just (Finished _ _) -> ("finished", word ReadyWord)
        Just (AsksUp _) -> ("active", word NeedsDecisionWord)
        Just (Awaits _ _) -> ("active", word AwaitWord)
        Just (Ended stop) -> ("stopped", word (fst (stopToken (Gave stop.reason))))
    word = tokenWordName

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

{- | At most 'cap' items, newest first as given, then how many more and the
command that lists them all (Appendix E's inline caps).
-}
capped :: Text -> [Text] -> [Text]
capped load items = case drop cap items of
    [] -> items
    rest -> take cap items <> ["... " <> tshow (length rest) <> " more: " <> load]

-- | Ten items of a capped section (ruling a4057991:1).
cap :: Int
cap = 10
