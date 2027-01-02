{- | The grammar of @state record@: every event a lead records by hand, its
arguments' usage and their parser. The CLI parses it and the advice prints
it, from this one table.
-}
module App.Record (
    Recording (..),
    Recordable (..),
    Misuse (..),
    Flag (..),
    Arity (..),
    recordables,
    usageOf,
    recordCommand,
    recordFix,
    Option (..),
    Starts (..),
    commandOption,
    recordOption,
    goes,
    extend,
    extendOption,
    spawnChildOption,
    capRecords,
    capFixes,
    stopOption,
    fillWith,
    Args (..),
    option,
    options,
    switched,
) where

import Control.Monad qualified as Monad
import Data.Bifunctor qualified as Bifunctor
import Data.Either (partitionEithers, rights)
import Data.Foldable (find, traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (ScopePath, nameText, unqualify)
import Engine.Graph.Graph (
    Arrow (..),
    Edge (..),
    Node (..),
    OpenGraph (..),
    Place,
    leaving,
    outOf,
    placeName,
 )
import Engine.Graph.Meter (AtCap (..))
import Engine.Graph.Path (landing)
import Engine.Graph.Step (EventName (..), builtEvent, eventText)
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Graph.Stored.StateName (stateNameText)
import Engine.Graph.Stored.Step.Fuel (Outcome (LevelSet), Sing (Fuel))
import Engine.Run.Stored.Decision (DecidedBy (Lead), Decision (Decision))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Span (AgentGone (..))
import Engine.Run.Stored.Weight (Weight (..))
import Facts.Delivery.Api (Outcome (..), Sing (..))
import Facts.Gaps.Api (
    Evidence (..),
    GapArea (..),
    GapDraft (..),
    gapKindText,
    gapSourceText,
    gapSourceUsage,
    parseGapText,
    severityText,
 )
import Facts.Gaps.Api qualified as Gap
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
    StopgapAt (..),
    ijsonRefusalText,
    instructionKindText,
    parseStopgapKey,
    stopgapKeyRule,
 )
import Facts.Notes.Api qualified as Notes
import Facts.Planning.Api (Outcome (..), Sing (..), parseCorrection)
import Facts.Questions.Api (Need (..), QuestionEvent (..))
import Facts.Requirements.Api (requirementGroup, requirementVerdict)
import Facts.Requirements.Api qualified as Requirement
import Facts.Review.Api (
    ConcernId,
    Discard,
    FindingId,
    Outcome (..),
    Sing (..),
    TierRefusal (..),
    attachNote,
    decisionOn,
    factSwitches,
    noteOn,
    settledDecision,
    tierChoices,
    tieredBy,
 )
import Facts.Review.Api qualified as Finding
import Facts.Workgraph.Api (
    Outcome (..),
    Sing (..),
    Slice,
    SliceMove,
    TaskState (..),
    WorkgraphEvent (..),
    fanOuts,
    prStates,
    taskNamed,
 )
import Numeric.Natural (Natural)
import Run.Catalog qualified as Catalog
import Run.Commands (reviewPlanDone, triageDone)
import Run.Event (Event (..), decisionEvent, tookIn)
import Run.Fold (replanEdge)
import Run.Role (drawnOutcomes)
import Run.Role qualified as Role
import Run.Strictness (Strictness (..), byHand)
import Shared.ArgumentText (
    because,
    commitSha,
    known,
    oneLine,
    seqOf,
 )
import Shared.FixLine (Slot (..), commented, slot, slotName)
import Shared.List (lastMaybe)
import Shared.Repaired (Repair)
import Shared.Stored.Artifact (FileKind, parseUri, uriRule)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Codec (parseIJson)
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Fuel (Area, choices, parseByName, parseFuel)
import Shared.Stored.Id (
    EventRef (..),
    RunId,
    SliceId,
    TaskRef,
    parseEventRef,
    parseRunId,
 )
import Shared.Stored.Problem (Problem)
import Shared.Stored.RequirementId (RequirementId)
import Shared.Stored.StepArtifact (
    Branch (..),
    BreakdownTasks (..),
    Check (..),
    Commit (..),
    DraftPr (..),
    Judgement,
    Label (..),
    NonBlank,
    Picks (..),
    Sha,
    Task,
    TaskId (..),
    Url (..),
    VerdictKey,
    judgementText,
    nonBlankText,
    parseNamesOrNone,
    parseNonBlank,
    parsePrUrl,
    prUrlRule,
 )
import Shared.Stored.Text (OneLine, flattened, parseVerbatim)

{- | An event to record. Most carry the commit the worktree is at, which only
the shell can read. A plan's event names its file: the shell registers it
as an artifact of this kind if it can read it, and a file it cannot read
refuses nothing. An event naming a task or a child names
the task's breakdown too, which the shell reads off the run.
-}
data Recording
    = Plain Event
    | AtHead (Sha -> Event)
    | NamesFile FileKind FilePath Event
    | {- | A gap, its area left to the step the run is at when not given, its
      reporter the run's role; its evidence lines are looked up first.
      -}
      Filing GapDraft
    | OnTask TaskId (TaskRef -> Event)
    | -- | The child's task as its @spawned@ names it, none for an untasked child.
      OnChild RunId (Maybe TaskRef -> Event)
    | -- | The task joins the breakdown the shell reads off the run ('Run.Fold.addedTo').
      AddsTask Task
    | {- | The task of this id, as the run holds it, edited: the shell logs
      it whole, beside its breakdown.
      -}
      ChangesTask TaskId (Task -> Task)
    | -- | The task's branch is at this commit: the shell prints it as @task <id> head <sha>@.
      HeadOf TaskId Sha
    | -- | An event naming these tasks, none to many, each by its breakdown.
      OnTasks [TaskId] ([TaskRef] -> Event)
    | {- | The need logged at this line is done, maybe with a note: closed in
      the run that logged it, under that run's lock.
      -}
      NeedDone EventRef (Maybe NonBlank)
    | {- | The task's PR moves to this state. The same merge again logs
      nothing ('Run.Fold.holdsAlready').
      -}
      MovesTask TaskId TaskState
    | {- | A slice joins the plan. Its fix problems as typed, each @--row@
      label and @--unmet@ id: the shell keys each id as 'Judging''s, and
      gives none when neither flag was typed. Its brief's repair is logged
      before it.
      -}
      AddsSlice
        [Label]
        [RequirementId]
        (Maybe Repair)
        (Maybe (NonEmpty Problem) -> Slice)
    | {- | The slice of this id, as the run holds it, edited, its fix problems
      typed, and its brief's repair logged, as 'AddsSlice''s: the shell logs
      it whole.
      -}
      ChangesSlice
        SliceId
        [Label]
        [RequirementId]
        (Maybe Repair)
        (Maybe (NonEmpty Problem) -> Slice -> Slice)
    | {- | The slice's move, given the slice's live version. One that holds
      already logs nothing ('Facts.Workgraph.Logic.Slice.sliceHolds').
      -}
      MovesSlice SliceId (Natural -> SliceMove)
    | -- | The requirement joins the run under the id the shell allocates off the run ('Requirement.nextId').
      AddsRequirement Requirement.Requirement
    | {- | Verdicts by requirement id: the shell keys each at its live
      requirement's version now, refusing an id unknown or dropped.
      -}
      Judging [(RequirementId, Judgement)] (Map VerdictKey Judgement -> Event)
    | {- | The fix's join, given the areas this round's fixers touched: the
      shell takes their union off the log ('Run.Fold.touchedSince').
      -}
      JoinsFix (Set Area -> Event)
    | {- | A pick's rows and verdicts, the verdicts keyed as 'Judging''s;
      with none typed in the review's first round, the child review run's
      judgement instead.
      -}
      Picking (Set Label) [(RequirementId, Judgement)] (Picks -> Event)
    | {- | A triage: the lead's decision on each finding and the reason it
      drops each concern for, each logged as its own event before the
      outcome, then the outcome, its verdicts keyed as 'Judging''s.
      -}
      Triaging
        [(FindingId, Finding.Decision)]
        [(ConcernId, Discard)]
        [(RequirementId, Judgement)]
        (Map VerdictKey Judgement -> Event)

{- | The @state record@ line for an event, its arguments' usage after it. An
event inside a scope is named so, @security/review.rows@, and takes its step's arguments.
-}
recordCommand :: EventName -> Text
recordCommand event =
    Text.strip
        ( "state record "
            <> name
            <> " "
            <> foldMap usageOf (recordablesOf event)
        )
  where
    name = eventText event

{- | The @state record@ line for an event as a fix runs it: each positional a
quoted 'Slot'. A flow's events take optional flags alone: the line leaves
them out, and its comment names them.
-}
recordFix :: EventName -> Text
recordFix event = case recordablesOf event of
    r : _ -> flagged r.flags (Text.unwords ("state record" : name : map slot r.fills))
    [] -> "state record " <> name
  where
    name = eventText event
    flagged flags line = case flags of
        [] -> line
        _ ->
            line
                `commented` ( "with "
                                <> Text.intercalate ", " (map (("--" <>) . (.name)) flags)
                                <> " as it needs"
                            )

-- | The recordables an event takes, by its step's name: an event in a scope takes its step's.
recordablesOf :: EventName -> [Recordable]
recordablesOf event = [r | r <- recordables, r.name == snd (unqualify (eventText event))]

{- | One way on from where the run is: the exact command, what taking it
means, where the run goes next among it, and the work it starts.
-}
data Option = Option {command :: Text, means :: Text, starts :: Starts}
    deriving stock (Eq, Show)

{- | The work taking an option starts: handover mode holds back a spawn
and a child's brief. A spawn names the agent, not how it runs: whether in the
background is the run's interface's to say, told when the option is printed.
-}
data Starts
    = StartsNothing
    | {- | Nothing, but it pipes in a hand-back the lead's session alone
      holds: a drain records it before it hands over, as a successor never saw it.
      -}
      PipesHandback
    | -- | An agent, spawned as the run records the option.
      SpawnsAgent
    | -- | A child run's lead, spawned from the brief the command prints.
      BriefsChild
    deriving stock (Eq, Show)

-- | An option taken by running its command.
commandOption :: Text -> Text -> Option
commandOption command means = Option command means StartsNothing

-- | The record of an event along its edge, saying where the run goes.
recordOption :: OpenGraph -> EventName -> Edge Node -> Option
recordOption = recordOptionWith recordCommand slotName

{- | 'recordOption', the event's line and a slot rendered so. An adjusted
plan is a plan change, so @state replan@ stands for its record, which old
logs alone hold.
-}
recordOptionWith ::
    (EventName -> Text) ->
    (Slot -> Text) ->
    OpenGraph ->
    EventName ->
    Edge Node ->
    Option
recordOptionWith render word g event edge = case replanEdge g of
    Just back
        | event == Catalog.outcomeEvent (Catalog.outcome ConfirmAdjusted) ->
            commandOption
                ("state replan " <> word TextSlot)
                ("the user's words for a change: " <> goes g back)
    _ -> commandOption (render event) (goes g edge)

-- | Where an edge takes the run, in words: the state it rests at ('landing').
goes :: OpenGraph -> Edge Node -> Text
goes g edge = case (edge.arrow, landing g edge.to, edge.back) of
    (Stay, _, _) -> "the run stays here"
    (Along _, At place, Just loop) ->
        "back to "
            <> stateNameText (placeName place)
            <> ", the "
            <> nameText loop
            <> " loop's next round"
    (Along _, to, _) -> onTo to
  where
    onTo = \case
        At place -> "on to " <> stateNameText (placeName place)
        Out -> "the flow ends"
        Exit -> "the flow ends at its exit"

-- | The @state record@ line that extends a used-up budget, on the user's yes.
extendOption :: Option
extendOption = extendWith slotName

-- | 'extendOption', its why put so.
extendWith :: (Slot -> Text) -> Option
extendWith word =
    commandOption
        (Text.unwords ("state record" : extend.name : map word extend.fills))
        "when the user goes on: the used-up budgets here start afresh"

{- | At a fork of child runs of the flow (the architect's delegates, the
engineer's review): the brief to fill in and spawn the child with, by the
role that leads the flow, as the lead's run of its flow forks. Nothing is
recorded here: the child's init moves the run on. The spawn ends the text, as
the advice adds its mode after it.
-}
spawnChildOption :: FlowName -> FlowName -> Option
spawnChildOption lead child =
    Option
        { command = "state brief " <> roleText (Role.role child).name
        , means =
            "record nothing: the child's state init moves this run on; fill in the brief and spawn "
                <> spawned
                <> " with it"
        , starts = BriefsChild
        }
  where
    spawned = case child of
        EngineerFlow -> "an engineer" <> orTenX
        TenXFlow -> "a 10x"
        ReviewFlow -> "a review-lead"
        PrReviewFlow -> "a review-lead"
        ArchitectFlow -> "an architect"
        UpgraderFlow -> "an upgrader"
        FleetFlow -> "a fleet lead"
    -- Only the 10x hands a task to a 10x child: the architect's delegates are engineers.
    orTenX = case lead of
        TenXFlow -> " (a 10x for state brief 10x)"
        EngineerFlow -> ""
        ArchitectFlow -> ""
        UpgraderFlow -> ""
        FleetFlow -> ""
        ReviewFlow -> ""
        PrReviewFlow -> ""

-- | The line with each slot filled by its value, where it has one.
fillWith :: (Slot -> Maybe Text) -> Text -> Text
fillWith value line =
    foldr
        ($)
        line
        [Text.replace (slotName s) v | s <- [minBound .. maxBound], Just v <- [value s]]

{- | What the run may record at a used-up budget of the step at this state:
the ways out of its loop, then as its 'AtCap' says - nothing more, a stop,
or an @extend@ (with the step's own outcomes when no way leaves).
-}
capRecords :: OpenGraph -> Place -> AtCap -> [Option]
capRecords = capOptions (const True) recordCommand slotName

-- | 'capRecords' as fix lines run them ('recordFix'), each slot quoted, a strict run's hatches left out.
capFixes :: Strictness -> OpenGraph -> Place -> AtCap -> [Text]
capFixes strict g place =
    map (.command) . capOptions (byHand strict . (.outcome)) recordFix slot g place

-- | 'capRecords', each event's line and each slot rendered so.
capOptions ::
    (EventName -> Bool) ->
    (EventName -> Text) ->
    (Slot -> Text) ->
    OpenGraph ->
    Place ->
    AtCap ->
    [Option]
capOptions named render word g place atCap = case atCap of
    Refuse -> exits
    Stop -> exits <> [stopOption word]
    Extend -> extendWith word : if null exits then outs else exits
  where
    exits = [way event edge | (event, edge) <- leaving g place, named event]
    outs = [way event edge | (event, edge) <- outOf place g.edges, named event]
    way = recordOptionWith render word g

-- | The stop of a run whose budget is used up, its slot rendered so.
stopOption :: (Slot -> Text) -> Option
stopOption word =
    commandOption
        ("state stop rounds " <> word WhySlot)
        "stops the run: the budget is used up"

{- | An instruction of the user, word for word. The autonomous mode is one too,
but only chief's own command switches it.
-}
instructed :: Recordable
instructed =
    atRoot
        $ Recordable
            "instructed"
            ("<" <> recordedKindChoices <> "> <verbatim>")
            []
            [Flag "replaces" (slotName SeqSlot) Optional]
        $ \a -> case a.positional of
            raw : words' -> do
                kind <-
                    maybe (Left (noKind raw)) recordedKind (parseByName instructionKindText raw)
                Bifunctor.first Misshaped $ do
                    text <-
                        maybe
                            (Left "the user's words")
                            Right
                            (parseVerbatim (Text.unwords words'))
                    replaces <- traverse seqOf (option "replaces" a)
                    Right (Plain (OfNote (Instructed (Instruction kind text Nothing) replaces)))
            [] -> Left (Misshaped "the instruction's kind, then the user's words")
  where
    noKind raw =
        Misshaped ("no instruction kind " <> raw <> ": one of " <> recordedKindChoices)

-- | This kind, where @state record instructed@ takes it, else the command that logs it.
recordedKind :: InstructionKind -> Either Misuse InstructionKind
recordedKind kind = case kind of
    GoalInstruction -> Right kind
    ScopeInstruction -> Right kind
    RuleInstruction -> Right kind
    PermissionInstruction -> Right kind
    AutonomousInstruction ->
        Left
            ( LoggedBy
                "only chief's own command switches the autonomous mode"
                "chief autonomous on '<the user's words>'"
            )

-- | The user's yes to one more interview round, and why.
extend :: Recordable
extend =
    atRoot
        ( recordable
            "extend"
            "<why>"
            [WhySlot]
            []
            (fmap (Plain . OfEngine . Extended) . because . (.positional))
        )

{- | An event of the run, not of a step, as @fuel@ or @task@: no scope
names it, so a scoped one is refused.
-}
atRoot :: Recordable -> Recordable
atRoot r =
    r
        { parse = \a ->
            if a.scope == mempty
                then r.parse a
                else Left (Misshaped "only a step's outcome is named inside a scope")
        }

{- | An event @state record@ takes: its name, its positionals' usage, the
slot a fix line puts for each positional ('recordFix'), the @--name value@
flags it takes, and the parser of both. A root event's fills are none: no
flow's edge records one, so no fix line names it so.
-}
data Recordable = Recordable
    { name :: Text
    , positional :: Text
    , fills :: [Slot]
    , flags :: [Flag]
    , parse :: Args -> Either Misuse Recording
    }

-- | Why an event refuses its arguments, and so what to type instead.
data Misuse
    = -- | They do not fit the event's usage, which is the fix.
      Misshaped Text
    | -- | Another command logs this: why, and that command.
      LoggedBy Text Text

-- | An event whose every refusal is fixed by its own usage.
recordable ::
    Text ->
    Text ->
    [Slot] ->
    [Flag] ->
    (Args -> Either Text Recording) ->
    Recordable
recordable name positional fills flags parse =
    Recordable
        { name
        , positional
        , fills
        , flags
        , parse = Bifunctor.first Misshaped . parse
        }

-- | A flag an event takes, its value's usage, and how often it is given.
data Flag = Flag {name :: Text, value :: Text, arity :: Arity}

{- | A 'Switch' takes no value: its 'Flag' value is empty. A 'Required' flag
is required by the event's own parse, which refuses it missing, so the
refusal carries its fix line.
-}
data Arity = Required | Optional | Repeated | Switch

-- | An event's arguments as its usage line shows them, positionals first.
usageOf :: Recordable -> Text
usageOf r =
    Text.unwords (filter (not . Text.null) (r.positional : map flagUsage r.flags))
  where
    flagUsage flag = case flag.arity of
        Required -> given flag
        Optional -> "[" <> given flag <> "]"
        Repeated -> "[" <> given flag <> "]..."
        Switch -> "[--" <> flag.name <> "]"
    given flag = "--" <> flag.name <> " " <> flag.value

{- | Every event a lead records by hand, in the order a run meets them: each
step's outcome but 'Run.Catalog.unrecordedEvents'.
-}
recordables :: [Recordable]
recordables =
    [ atRoot
        $ recordable
            "gap"
            "<text>"
            []
            [ Flag "source" gapSourceUsage Required
            , Flag "kind" ("<" <> choices gapKindText <> ">") Optional
            , Flag "severity" ("<" <> choices severityText <> ">") Optional
            , Flag "area" "<area>" Optional
            , Flag "evidence" "<run:seq|url>" Repeated
            ]
        $ \a -> case a.positional of
            [] -> Left "the gap"
            gap -> Filing <$> draftOf (Text.unwords gap) a
    , instructed
    , atRoot
        $ recordable
            "decision"
            "'<words>'"
            []
            [Flag "important" "" Switch]
        $ \a ->
            maybe
                (Left "the decision's words")
                ( Right
                    . Plain
                    . decisionEvent
                    . Decision Lead (if switched "important" a then Important else Routine)
                )
                (parseVerbatim (Text.unwords a.positional))
    , atRoot $
        recordable "fact" "'<words>'" [] [Flag "source" "<where>" Optional] $
            \a -> do
                text <-
                    maybe
                        (Left "the fact's words")
                        Right
                        (parseVerbatim (Text.unwords a.positional))
                source <-
                    traverse
                        (maybe (Left "where the fact was found") Right . parseNonBlank)
                        (option "source" a)
                Right (Plain (OfNote (FactLogged (Notes.Fact text source Notes.ByLead []))))
    , atRoot
        $ recordable
            "user_needed"
            "<text> | <run:seq>"
            []
            [ Flag "blocks" "<task>,..." Optional
            , Flag "url" (slotName UrlSlot) Optional
            , Flag "done" "" Switch
            , Flag "note" (slotName TextSlot) Optional
            ]
        $ \a -> if switched "done" a then needDone a else needed a
    , atRoot
        . recordable "title" "<words>" [] []
        $ \a ->
            Plain . OfEngine . Titled
                <$> asOneLine "the run's title" (Text.unwords a.positional)
    , nothing ResearchSpawned
    , nothing ResearchHandedBack
    , nothing InterviewAsked
    , nothing DeriskResearchSpawned
    , nothing DeriskResearchHandedBack
    , nothing DeriskInterviewAsked
    , nothing DiscussAsked
    , nothing NotesDone
    , nothing OwnersDone
    , nothing DetectDone
    ]
        <> [ outcome
                (builtEvent Fuel LevelSet)
                (slotName FuelSlot)
                [FuelSlot]
                []
                $ \a -> case a.positional of
                    [raw] -> Plain . tookIn a.scope . LevelSet <$> known "fuel" parseFuel raw
                    _ -> Left "one level"
           , extend
           , outcome (builtEvent PlanS PlanDone) (slotName PathSlot) [PathSlot] [] $ \a -> case a.positional of
                [path] ->
                    Right
                        ( NamesFile
                            Artifact.Plan
                            (Text.unpack path)
                            (tookIn a.scope (PlanDone (Text.unpack path)))
                        )
                _ -> Left "the plan's path"
           , nothing SimplifyPlanDone
           , nothing GeneralizePlanDone
           , nothing StandardsPlanDone
           , nothing AlignPlanDone
           , nothing PresentDone
           , nothing ConfirmConfirmed
           , nothing ConfirmAdjusted
           , nothing ConfirmQuestions
           , nothing AdoptDone
           , outcome (builtEvent Adjust AdjustDone) "<correction>" [TextSlot] [] $ \a ->
                maybe
                    (Left "the user's correction, one line")
                    (Right . Plain . tookIn a.scope . AdjustDone)
                    (parseCorrection (Text.unwords a.positional))
           , outcome
                (builtEvent Draft DraftDone)
                (Text.unwords (map slotName draftSlots))
                draftSlots
                []
                $ \a -> case a.positional of
                    [link, base, branch] ->
                        Right
                            ( Plain
                                (tookIn a.scope (DraftDone (DraftPr (Url link) (Branch base) (Branch branch))))
                            )
                    _ -> Left "the PR's url, base and branch"
           , nothing SliceDone
           , atHead Refactor RefactorDone
           , picks PickRows PickFinal Picking
           , picks PickRows PickLoop Picking
           , {- The join: the PR branch's head once every fix slice is merged.
             The union of its fixers' Touches is stored on the join too, though
             the log holds each: SQL and older readers see it on this event. -}
             outcome (builtEvent Fix FixDone) (slotName ShaSlot) [ShaSlot] [] $ \a -> case a.positional of
                [raw] ->
                    (\sha -> JoinsFix (tookIn a.scope . FixDone . Commit sha)) <$> commitSha raw
                _ -> Left "the PR branch's head once every fix slice is merged"
           , atHead ReReview ReReviewClean
           , atHead ReReview ReReviewRows
           , reviewPlan
           , triage
           , nothing TriageRegroup
           , outcome
                (builtEvent HandBack HandBackDone)
                ""
                []
                [Flag "assessment" "<text>" Optional]
                $ \a -> case a.positional of
                    [] ->
                        Plain . tookIn a.scope . HandBackDone
                            <$> traverse (oneLine "the assessment") (option "assessment" a)
                    _ -> Left "no arguments: the assessment is --assessment"
           , atHead Describe DescribeDone
           , atHead Visual VisualDone
           , atHead SimplifyPR SimplifyPrDone
           , atHead AwaitCi AwaitCiGreen
           , outcome (builtEvent AwaitCi (uncurry AwaitCiRed)) "<check>..." [CheckSlot] [] $ \a -> case a.positional of
                check : more ->
                    Right
                        (AtHead (\sha -> tookIn a.scope (AwaitCiRed sha (fmap Check (check :| more)))))
                [] -> Left "the failing checks"
           , atHead FixPR FixPrDone
           , url "the PR's url" PrSlot Ready ReadyDone
           , url "the PR's url" PrSlot Ready ReadySkipped
           , nothing GapsDone
           , url "the issue's url" UrlSlot WriteTicket TicketWritten
           , nothing ExplainDone
           , outcome (builtEvent Doc DocWritten) (slotName PathSlot) [PathSlot] [] $ \a -> case a.positional of
                [path] -> Right (Plain (tookIn a.scope (DocWritten (Text.unpack path))))
                _ -> Left "the doc's path"
           , outcome (builtEvent Brief BriefWritten) (slotName PathSlot) [PathSlot] [] $ \a -> case a.positional of
                [path] -> Right (Plain (tookIn a.scope (BriefWritten (Text.unpack path))))
                _ -> Left "the prompt's path"
           , nothing ReviewCodeSpawned
           , nothing ReviewCodeHandedBack
           ]
        <> [breakdown fan | fan <- fanOuts]
        <> [ atRoot
                $ recordable
                    "task"
                    ( "<id> <"
                        <> prStateNames
                        <> "> <pr> | head <id> <sha> | <id> parked <why>"
                    )
                    []
                    [Flag "pr" (slotName PrSlot) Optional]
                $ \a -> case a.positional of
                    -- Before a move: no task state is named head.
                    ["head", task, raw] ->
                        HeadOf (TaskId task) <$> commitSha raw
                    [task, "round", pr] ->
                        maybe
                            (Left (pr <> " is not " <> prUrlRule))
                            (Right . moving task . Round)
                            (parsePrUrl pr)
                    [task, state, pr]
                        | Just moved <- lookup state prStates ->
                            Right (moving task (moved (Url pr)))
                    task : "parked" : why@(_ : _) ->
                        Right (moving task (Parked (Text.unwords why) (Url <$> option "pr" a)))
                    _ ->
                        Left
                            ( "the task, then "
                                <> prStateNames
                                <> " and its PR, or parked and why; or head, the task and its sha"
                            )
           , named "held" "<task> <url>" $ \case
                [task, link] -> Right (OnTask (TaskId task) (OfWorkgraph . (`Held` Url link)))
                _ -> Left "the task and the url"
           , named "acted" "<task> <url>" $ \case
                [task, link] -> Right (OnTask (TaskId task) (OfWorkgraph . (`ActedOn` Url link)))
                _ -> Left "the task and the held url acted on"
           , named "spawning" "<task>" $ \case
                [task] -> Right (OnTask (TaskId task) (OfWorkgraph . Spawning))
                _ -> Left "the task the engineer you spawn takes"
           , named "resumed" "<child run>" $ \case
                [child] -> (\run -> OnChild run (OfWorkgraph . Resumed run)) <$> childRun child
                _ -> Left "the child run you resume"
           , named "gone" "<child run> <why>" $ \case
                child : why@(_ : _) -> do
                    run <- childRun child
                    Plain . OfWorkgraph . Gone run . Released
                        <$> asOneLine "why its agent is gone" (Text.unwords why)
                _ -> Left "the child run whose agent is gone, and why"
           ]
        <> concat
            [ [ url "the PR's url" PrSlot (Merge fan) (MergeDone fan)
              , nothing (MergeNextRound fan)
              ]
            | fan <- fanOuts
            ]
        -- Each pick's label and each skip's choice, as the flows draw them.
        <> [flowOutcome o | o <- drawnOutcomes]
        -- Last: a stopgap is only for a fact no typed event above fits.
        <> [stopgap]
  where
    draftSlots = [PrSlot, BaseSlot, BranchSlot]
    flowOutcome o = outcome (Catalog.outcomeEvent o) "" [] [] $ \a -> case a.positional of
        [] -> Right (Plain (Took a.scope o))
        _ -> Left "no arguments"
    -- The plan is the tasks added at the step: @state task add@ records each.
    breakdown fan = outcome (builtEvent (Breakdown fan) (BreakdownDone fan)) "" [] [] $ \a -> case a.positional of
        [] -> Right (Plain (tookIn a.scope (BreakdownDone fan TasksAdded)))
        _ -> Left "no arguments: state task add records each task first"
    named name usageText build = atRoot (recordable name usageText [] [] (build . (.positional)))
    moving task = MovesTask (TaskId task)
    prStateNames = Text.intercalate "|" (map fst prStates)
    outcome event = recordable (eventText event)
    nothing done = outcome (Catalog.outcomeEvent (Catalog.outcome done)) "" [] [] $ \a -> case a.positional of
        [] -> Right (Plain (tookIn a.scope done))
        _ -> Left "no arguments"
    atHead s done = outcome (builtEvent s done) "" [] [] $ \a -> case a.positional of
        [] -> Right (AtHead (tookIn a.scope . done))
        _ -> Left "no arguments: the head is HEAD"
    picks s done judging = outcome
        (builtEvent s done)
        ""
        []
        [ Flag "row" "<label>" Repeated
        , Flag "verdict" ("R<number>=<" <> choices judgementText <> ">") Repeated
        ]
        $ \a -> case a.positional of
            [] ->
                ( \verdicts ->
                    judging
                        (Set.fromList (map Label (options "row" a)))
                        verdicts
                        (tookIn a.scope . done)
                )
                    <$> traverse requirementVerdict (options "verdict" a)
            _ -> Left "rows and verdicts are options"
    -- The tier, then each argument one group, its ids by commas; no group argument, no group.
    reviewPlan =
        outcome
            reviewPlanDone
            ("<" <> tierChoices <> "> [R<number>,... ...]")
            [TierSlot]
            [Flag switch "" Switch | switch <- factSwitches]
            $ \a -> case a.positional of
                raw : groups -> do
                    tiered <- Bifunctor.first (tierRefused raw) (tieredBy (`switched` a) raw)
                    Plain . tookIn a.scope . ReviewPlanDone tiered
                        <$> traverse requirementGroup groups
                [] -> Left ("the tier first, one of " <> tierChoices <> ", then the groups")
    tierRefused raw = \case
        NoTier _ -> "no tier " <> raw
        SweepOffDocs -> "only a docs-only diff is swept: drop --sweep-hit"
    -- The kept findings are the judgement's rows ('Run.Fold.picksFrom').
    triage =
        outcome
            triageDone
            ""
            []
            [ -- The decision's forms are too long for the usage line: the triage advice lists them ('Facts.Review.View.Decision.decisionUsage').
              Flag "decide" "<finding-id>=<decision>" Repeated
            , Flag "note" "<finding-id>=<why>" Repeated
            , Flag "verdict" ("R<number>=<" <> choices judgementText <> ">") Repeated
            ]
            $ \a -> case a.positional of
                [] -> do
                    decided <- traverse decisionOn (options "decide" a)
                    annotated <-
                        Monad.foldM attachNote decided =<< traverse noteOn (options "note" a)
                    (findings, concerns) <- partitionEithers <$> traverse settledDecision annotated
                    verdicts <- traverse requirementVerdict (options "verdict" a)
                    Right (Triaging findings concerns verdicts (tookIn a.scope . TriageDone))
                _ -> Left "decisions, notes and verdicts are options"
    url noun filled s done = outcome (builtEvent s done) (slotName filled) [filled] [] $ \a -> case a.positional of
        [raw] -> Right (Plain (tookIn a.scope (done (Url raw))))
        _ -> Left noun

childRun :: Text -> Either Text RunId
childRun raw = maybe (Left (raw <> " is no run id")) Right (parseRunId raw)

{- | A gap's draft from its text and flags: the defaults where a flag is not
given, but its source, which the reporter must name. An unknown source, kind
or severity is refused with the allowed words; evidence is read as
@<run>:<seq>@ first, as @abc:5@ is an absolute URI too.
-}
draftOf :: Text -> Args -> Either Text GapDraft
draftOf words' a = do
    text <- maybe (Left "the gap, one line") Right (parseGapText words')
    source <-
        maybe
            (Left ("who owns the fix, as --source " <> gapSourceUsage))
            (allowed "gap source" gapSourceText)
            (option "source" a)
    let bare = Gap.draft source text
    kind <- traverse (allowed "gap kind" gapKindText) (option "kind" a)
    severity <- traverse (allowed "severity" severityText) (option "severity" a)
    area <- traverse areaOf (option "area" a)
    evidence <- traverse evidenceOf (options "evidence" a)
    Right
        ( GapDraft
            source
            (fromMaybe bare.kind kind)
            (fromMaybe bare.severity severity)
            area
            text
            evidence
        )
  where
    allowed :: (Bounded v, Enum v) => Text -> (v -> Text) -> Text -> Either Text v
    allowed what name raw =
        maybe
            (Left ("no " <> what <> " " <> raw <> ": one of " <> choices name))
            Right
            (parseByName name raw)
    areaOf = fmap GapArea . asOneLine "the area"
    evidenceOf raw = case (parseEventRef raw, parseUri raw) of
        (Just ref, _) -> Right (OfEvent ref)
        (Nothing, Just uri) -> Right (OfUrl uri)
        (Nothing, Nothing) -> Left (raw <> " is no <run>:<seq>, nor " <> uriRule)

-- | The kinds @state record instructed@ takes ('recordedKind'), as its usage offers them.
recordedKindChoices :: Text
recordedKindChoices =
    Text.intercalate "|" . map instructionKindText . rights . map recordedKind $
        [minBound ..]

{- | @user_needed "<text>"@: what the user must do by hand, the tasks it
holds up, a repeat counted once, and where to do it.
-}
needed :: Args -> Either Text Recording
needed a = do
    without ["note"] "a new need" a
    text <- oneLine "what the user must do" (Text.unwords a.positional)
    url <- traverse uriOf (option "url" a)
    tasks <-
        Set.unions
            <$> traverse
                (parseNamesOrNone (taskNamed "a blocked task's id, as --blocks t3,t4"))
                (options "blocks" a)
    Right
        ( OnTasks
            (Set.toList tasks)
            (\refs -> OfQuestion (UserNeeded (Need text (Set.fromList refs) url)))
        )
  where
    uriOf raw = maybe (Left (raw <> " is not " <> uriRule)) Right (parseUri raw)

-- | @user_needed <run:seq> --done@: the need is done, closed in the run that logged it.
needDone :: Args -> Either Text Recording
needDone a = do
    without ["blocks", "url"] "a need done" a
    note <- traverse (oneLine "the note") (option "note" a)
    case a.positional of
        [raw] ->
            maybe
                (Left (raw <> " is no need: <run:seq>, as state resume prints it"))
                (\ref -> Right (NeedDone ref note))
                (parseEventRef raw)
        _ -> Left "the need, as <run:seq>"

{- | A stopgap set or unset, and why: the run's, or a task's with @--task@.
The key and the value are parsed before anything is written.
-}
stopgap :: Recordable
stopgap =
    atRoot
        $ recordable
            "stopgap"
            "<key> <json> | <key>"
            []
            [ Flag "unset" "" Switch
            , Flag "task" (slotName IdSlot) Optional
            , Flag "reason" (slotName WhySlot) Required
            ]
        $ \a -> do
            reason <-
                oneLine
                    ("why, as --reason " <> slotName WhySlot)
                    (fromMaybe "" (option "reason" a))
            event <- case (switched "unset" a, a.positional) of
                (False, [raw, json]) -> do
                    key <- keyOf raw
                    value <- Bifunctor.first ijsonRefusalText (parseIJson json)
                    Right (\scope -> OfNote (StopgapSet (StopgapAt scope key) value reason))
                (True, [raw]) ->
                    (\key scope -> OfNote (StopgapUnset (StopgapAt scope key) reason)) <$> keyOf raw
                (False, _) -> Left "the key, then its JSON value as one argument"
                (True, _) -> Left "the key alone: --unset takes no value"
            Right $ case option "task" a of
                Nothing -> Plain (event Nothing)
                Just task -> OnTask (TaskId task) (event . Just)
  where
    keyOf raw =
        maybe (Left (raw <> " is not " <> stopgapKeyRule)) Right (parseStopgapKey raw)

-- | 'oneLine', for a field that holds a 'OneLine'.
asOneLine :: Text -> Text -> Either Text OneLine
asOneLine what =
    -- A NonBlank has no line break, so flattening it keeps its text.
    fmap (flattened . nonBlankText) . oneLine what

-- | Refuses any of these flags: they belong to another form of the event, named.
without :: [Text] -> Text -> Args -> Either Text ()
without names form a = traverse_ misplaced (find (`switched` a) names)
  where
    misplaced name = Left ("--" <> name <> " has no place in " <> form)

{- | The scope the event's step sits in, from its qualified name, then
positionals and @--name value@ options, the only kind of flag there is.
-}
data Args = Args {scope :: ScopePath, positional :: [Text], options :: [(Text, Text)]}

-- | The last value given, as a shell user retyping an option expects.
option :: Text -> Args -> Maybe Text
option name = lastMaybe . options name

options :: Text -> Args -> [Text]
options name a = [value | (key, value) <- a.options, key == name]

-- | Whether a flag is given.
switched :: Text -> Args -> Bool
switched name a = not (null (options name a))
