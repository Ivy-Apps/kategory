{- | The blocks the skills paste rather than restate (#360, "Rendered and
checked in"): each is whole lines ending in a newline, so a test can hold a
file region equal to it. Each reads the knowledge it shows from the one place
that owns it - the graph, the step table, 'fullReview', 'authority' - so the skill
text cannot drift from what the kernel does.
-}
module App.Render (
    states,
    FuelRole (..),
    fuelRoles,
    fuelRoleName,
    FuelRow (..),
    FuelTable (..),
    FuelSource (..),
    fuelSource,
    fuelRendered,
    fuelBlock,
    fuel,
    fuelAt,
    fuelTables,
    workCaps,
    table,
    kinds,
    severityCaps,
    stopRule,
    touchesRule,
    planWrong,
    hooksRule,
    handbackRule,
    gaps,
) where

import App.Next (missedStepHook)
import Data.Char (toUpper)
import Data.Foldable (toList)
import Data.List (nub, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (Name, nameText, roleText)
import Engine.Graph.Graph (
    Cap (..),
    Edge (..),
    GroupAt (..),
    Metered (..),
    Node (..),
    OpenGraph (..),
    Place (..),
    eventLabel,
    placeName,
    places,
    reachable,
    shownOrder,
 )
import Engine.Graph.Meter (Limit (..), SomeMeter (..), someMeterName)
import Engine.Graph.Step (
    SomeStep (..),
    stateNameText,
 )
import Engine.Plan.Work qualified as Work
import Engine.Run.Codec (tokenWordText)
import Engine.Run.Rung (Rung (Orchestrator, ReviewLead, User, Worker))
import Engine.Run.Stored.Span (TokenWord (NeedsDecisionWord))
import Facts.Gaps.Data.Stored.Gap (
    GapSource,
    Severity,
    gapLineRule,
    gapSourceMeaning,
    gapSourceText,
    severityMeaning,
    severityText,
 )
import Facts.Planning.Data.Stored.Step.Gather (Sing (DeriskResearch, Research))
import Facts.Questions.Data.Stored.Question (
    Cond (..),
    Kind,
    Rule (..),
    authority,
    kindName,
 )
import Facts.Requirements.Data.Stored.Requirement qualified as Requirement
import Facts.Review.Data.Stored.Finding (
    CategoryCase (OtherCase),
    Stated (..),
    categoryLabel,
    exposureText,
 )
import Facts.Review.Data.Stored.Finding qualified as Finding
import Facts.Review.Data.Stored.Step.Review (Sing (PickRows), skillDryRun)
import Facts.Review.Logic.Clamp (
    CapSource (..),
    capSourceName,
    categoryCap,
    codeCap,
    exposureCap,
 )
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Log qualified as ReviewLog
import Facts.Review.Logic.Seed (reviewAgents)
import Facts.Review.Logic.TestCode (Code (Test))
import Facts.Review.Logic.Verifiers qualified as Verifier
import Facts.Workgraph.Logic.Slice qualified as Slice
import Facts.Workgraph.Logic.Task qualified as Task
import Numeric.Natural (Natural)
import Processes.Handbacks.Logic.Handback (areaNames, tokenWords)
import Run.Catalog (AnyStep (..), shownEdges, stepNamed, termSkips)
import Run.Role (
    LeadRole,
    RoleDef (..),
    SomeFlow (..),
    graphOf,
    leadFlows,
    leadName,
    leadOf,
    leadRoles,
    role,
 )
import Run.Role qualified as Role
import Run.Table (Row (runner), Runner (..), Steps, row)
import Shared.Show (tshow)
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Fuel (
    Fuel (..),
    PerFuel (..),
    SkipWhen (..),
    UnreadFiles (..),
    atFuel,
    byLevel,
    fuelLabel,
    fullReview,
    largeFixWidens,
    skepticCalls,
    unreadFiles,
 )
import Shared.Stored.StepArtifact (areaText)

{- | The flow's states in the term's order: who runs each, and where each of
its outcomes goes. An optional block's skip is a state of its own, the
lead's: the lead's 'fuel' rows say when a level takes its @skip@.
-}
states :: OpenGraph -> Steps -> Text
states g steps =
    table
        ["State", "Run by", "Arrows out"]
        [ [stateNameText (placeName place), runBy place, arrowsOut place]
        | place <- Set.toList (places g)
        ]
  where
    {- A group's fork fans out and its await waits for the children; a pure
    join passes at once; any other unnamed state, a pick or a skip, is the lead's own.
    -}
    runBy place = case (stepNamed place.name, Map.lookup place g.groupStates) of
        _ | Map.member place g.joins -> "join"
        (Just (AnyStep _ (SomeStep s)), _) -> case (row steps s).runner of
            Agent agent _ -> roleText agent
            Inline -> "you"
        (Nothing, Just (Forking _)) -> "fan-out"
        (Nothing, Just (Awaiting _)) -> "await"
        (Nothing, Nothing) -> "you"
    arrowsOut place =
        Text.intercalate
            "; "
            [ eventLabel place event <> ": " <> target edge.to
            | (event, edge) <- shownEdges g place
            ]
    target = \case
        At place -> stateNameText (placeName place)
        Out -> "end"
        Exit -> "exit"

{- | Whose Fuel rows a block holds: a lead's, by the role that leads its
flows, or a worker's that reads how deep it goes. A lead's rows say how many
and whether; a worker's say how deep, so each fact shows once. A reviewer
reads none.
-}
data FuelRole = Lead LeadRole | Researcher | Refactorer
    deriving stock (Eq, Show)

-- | Every role that reads Fuel rows, in the order @--role@ offers them: a lead once, by its first flow.
fuelRoles :: [FuelRole]
fuelRoles = map Lead leadRoles <> [Researcher, Refactorer]

-- | As @--role@ takes it: a lead by its role's name, so no name is spelled twice.
fuelRoleName :: FuelRole -> Text
fuelRoleName = \case
    Lead lead -> roleText (leadName lead)
    Researcher -> "researcher"
    Refactorer -> "refactorer"

-- | A row of a role's Fuel table: its name, then what each level allows.
data FuelRow = FuelRow {name :: Text, cells :: PerFuel Text}
    deriving stock (Eq, Show)

{- | One table of a role's Fuel rows: a lead's holds one flow's, a worker's
holds its depth, alike in every flow.
-}
data FuelTable = FuelTable {flow :: Maybe FlowName, rows :: [FuelRow]}
    deriving stock (Eq, Show)

{- | Where a role reads its Fuel rows: pasted in its file, a column per
level, or printed by @state next@ and @state resume@ at its run's level
alone. A lead its own run starts reads them printed. A role spawned as a
worker may run with no run of its own, so its file is its only source.
-}
data FuelSource = Pasted | Printed
    deriving stock (Eq, Show)

fuelSource :: FuelRole -> FuelSource
fuelSource = \case
    Lead lead -> leadSource lead
    Researcher -> Pasted
    Refactorer -> Pasted

{- | Where a lead reads its rows, keyed on the lead since one file holds them
for every flow it leads: printed only when each of its flows prints them, so
a lead of mixed flows pastes them all rather than lose one flow's.
-}
leadSource :: LeadRole -> FuelSource
leadSource lead
    | all ((== Printed) . flowSource) (leadFlows lead) = Printed
    | otherwise = Pasted

{- | Where the lead of a flow reads its rows: exhaustive, so a new flow
decides. The review-lead is spawned as a worker, often with no
@state next@ of its own to print them.
-}
flowSource :: FlowName -> FuelSource
flowSource = \case
    EngineerFlow -> Printed
    TenXFlow -> Printed
    ArchitectFlow -> Printed
    UpgraderFlow -> Printed
    FleetFlow -> Printed
    ReviewFlow -> Pasted
    PrReviewFlow -> Pasted

{- | What @state render fuel --role@ prints: the tables the role's file
pastes, or for a role whose rows @state next@ prints, a line saying its
file pastes none.
-}
fuelRendered :: FuelRole -> Text
fuelRendered fuelRole = case fuelSource fuelRole of
    Pasted -> fuel fuelRole
    Printed ->
        "state next prints the "
            <> fuelRoleName fuelRole
            <> " Fuel rows at the run's Fuel: its file pastes none\n"

{- | The block @state next@ and @state resume@ print for a run of this flow
at its level: its lead's rows at that level alone, when its file pastes none.
-}
fuelBlock :: FlowName -> Fuel -> Maybe Text
fuelBlock flow level = case leadSource lead of
    Printed ->
        Just
            ("Your Fuel rows at " <> fuelLabel level <> ":\n\n" <> fuelAt level (Lead lead))
    Pasted -> Nothing
  where
    lead = leadOf flow

-- | The role's Fuel tables with a column per level, as its file pastes them.
fuel :: FuelRole -> Text
fuel = fuelColumns (minBound :| [succ minBound .. maxBound])

-- | The role's Fuel tables with one level's column alone.
fuelAt :: Fuel -> FuelRole -> Text
fuelAt level = fuelColumns (level :| [])

{- | The role's Fuel tables under the table's header, a column per level
given, in that order. A lead of several flows reads one per flow, each
captioned by its flow's name.
-}
fuelColumns :: NonEmpty Fuel -> FuelRole -> Text
fuelColumns levels fuelRole = case fuelTables fuelRole of
    [one] -> fuelTable one.rows
    several -> Text.intercalate "\n" (map captioned several)
  where
    fuelTable shown =
        table
            ("Step" : map fuelLabel (toList levels))
            [r.name : [atFuel level r.cells | level <- toList levels] | r <- shown]
    captioned one =
        foldMap (\flow -> "In the `" <> flowText flow <> "` flow:\n\n") one.flow
            <> fuelTable one.rows

{- | The rows a role reads, each from the one place that owns it. A lead
reads, per flow it leads, its meters, its skips, then the caps of the work
it spawns.
-}
fuelTables :: FuelRole -> [FuelTable]
fuelTables = \case
    Lead lead ->
        [ FuelTable
            (Just flow)
            (meterRows (graphOf flow) <> skipRows (flowSkips flow) <> spawnRows flow)
        | flow <- leadFlows lead
        ]
    Researcher -> [FuelTable Nothing [FuelRow "Research depth" (byLevel researchDepth)]]
    Refactorer -> [FuelTable Nothing [FuelRow "Refactor depth" (byLevel refactorDepth)]]

{- | The meters a level caps differently, read off the flow's graph, which
carries its term's budgets: a meter is a row by its name, in the flow's
order, a choice's actions in the order the term declares them. One capped
alike at every level is no row. At a level whose skips leave its state
unreached, such as Low's derisk, its cell says so.
-}
meterRows :: OpenGraph -> [FuelRow]
meterRows g =
    [ FuelRow
        (someMeterName cap.meter)
        ( byLevel
            ( \level ->
                if Set.member metered.place (reachedAt level)
                    then meterCell cap.meter level (atFuel level cap.limit)
                    else "skipped"
            )
        )
    | (metered, cap) <- sortOn (uncurry shownOrder) (Map.toList g.caps)
    , varies cap.limit
    ]
  where
    reachedAt level = reachable g.inPort (Role.fuelGraph level g).edges

{- | When each optional block runs, by level, one row per block the flow
draws as optional ('Engine.Graph.Combinator.skippable'), titled by its name:
a block a flow draws twice is one row.
-}
skipRows :: [(Name, PerFuel SkipWhen)] -> [FuelRow]
skipRows skips =
    [ FuelRow (Text.toTitle (nameText name)) (fmap runs when)
    | (name, when) <- nub skips
    ]
  where
    runs = \case
        Never -> "always"
        AtOrBelow most -> "above about " <> tshow most <> " changed lines"
        Always -> "never"

-- | The rows of the work a lead spawns and reviews itself, past its flow's meters.
spawnRows :: FlowName -> [FuelRow]
spawnRows = \case
    EngineerFlow ->
        [FuelRow "Skill dry run" skillDryRun]
            <> capRows (Work.spanCaps Slice.kind)
            <> [fullReviewRow]
    TenXFlow -> []
    ArchitectFlow -> []
    UpgraderFlow -> []
    FleetFlow -> []
    ReviewFlow ->
        reviewerRows
            <> [ fullReviewRow
               , FuelRow "Large fix widens on" largeFixWidens
               ]
    -- A pr-review reviews a PR once, never a fix, so no fix row.
    PrReviewFlow ->
        reviewerRows
            <> [ FuelRow "Skeptic calls" (fmap (\calls -> "up to " <> tshow calls) skepticCalls)
               ]
            <> capRows (Work.spanCaps Verifier.kind)
  where
    reviewerRows =
        capRows (Work.spanCaps Reviewer.kind)
            <> [ FuelRow
                    "Files per shard"
                    (byLevel (const ("up to " <> tshow ReviewLog.maxShardFiles)))
               , FuelRow "Requirement groups" groupsCells
               , FuelRow "Review agents" reviewAgents
               , FuelRow "Unread files" (fmap unreadCell unreadFiles)
               ]
    unreadCell = \case
        LeaveUnread -> "left unread, listed in the review"
        HandToSuccessor -> "the reviewer is resumed, else a successor reads them"
    fullReviewRow = FuelRow "Full review of a fix to" (byLevel (areasText . fullReview))
    areasText areas =
        Text.intercalate
            ", "
            [ Text.replace "-" " " (areaText area)
            | area <- [minBound .. maxBound]
            , Set.member area areas
            ]

-- | A work kind's caps, each a row: one alike at every level too, such as its nodes in flight.
capRows :: [Work.Cap] -> [FuelRow]
capRows caps = [FuelRow cap.name (fmap (capCell cap.bounds) cap.limit) | cap <- caps]

-- | A cap's cell: @up to 3@, or a node's workers in all, @4 attempts (1 + 3 respawns)@.
capCell :: Work.Bounds -> Natural -> Text
capCell bounds limit = case bounds of
    Work.UpTo -> "up to " <> tshow limit
    Work.Attempts ->
        tshow limit <> " attempts (1 + " <> tshow (toInteger limit - 1) <> " respawns)"

-- | The optional blocks of the flow, with the levels that skip each.
flowSkips :: FlowName -> [(Name, PerFuel SkipWhen)]
flowSkips flowName = case (role flowName).flow of
    SomeFlow flow -> termSkips flow

-- | Whether a level differs from another: a value alike at every level is no Fuel step.
varies :: (Eq a) => PerFuel a -> Bool
varies values = length (nub (toList values)) > 1

{- | Every work kind's caps per Fuel, each named as its row: the engineer's
slices, a review's reviewers, a pr-review's verifiers, then the 10x's tasks.
-}
workCaps :: [Work.Cap]
workCaps =
    Work.spanCaps Slice.kind
        <> Work.spanCaps Reviewer.kind
        <> Work.spanCaps Verifier.kind
        <> Work.caps Task.kind

{- | How many requirement groups a review draws at each level, in words for
any count: 'Requirement.requirementGroups' is the rule.
-}
groupsCells :: PerFuel Text
groupsCells =
    PerFuel
        { low = "up to " <> tshow Requirement.lowCeiling
        , balanced = perSize <> ", at most " <> tshow Requirement.balancedCeiling
        , max = perSize
        }
  where
    perSize = "1 per " <> tshow Requirement.groupSize <> " requirements"

{- | A meter's cell: what the level allows, and for re-reviews what each
fixes. How deep a researcher goes is the researcher's own row.
-}
meterCell :: SomeMeter -> Fuel -> Limit -> Text
meterCell meter level limit
    | meter == SomeMeter Research = researchers limit
    | meter == SomeMeter DeriskResearch = deriskResearchers limit
    | meter == SomeMeter PickRows = upTo limit <> reReviewDepth level
    | otherwise = upTo limit
  where
    researchers = \case
        UpTo 1 -> "1 for all"
        other -> upTo other
    -- Derisk spawns its skeptic first; its per-group cap is half the
    -- gathering's ('Flows.Blocks.Logic.Block.derisk'), which the kernel cannot count.
    deriskResearchers = \case
        UpTo 1 -> "the skeptic alone"
        PerGroup -> "half the open groups"
        other -> upTo other
    upTo = \case
        UpTo most -> "up to " <> tshow most
        PerGroup -> "one per group"

-- | How far each researcher goes, in every flow; how many run is its lead's Researchers row.
researchDepth :: Fuel -> Text
researchDepth = \case
    Low -> "8 calls, notes past the hand-back limit"
    Balanced -> "15 calls, notes"
    Max -> "30 calls, notes, top 5 facts re-checked"

-- | How deep a refactor goes; whether it runs is its lead's Refactor row.
refactorDepth :: Fuel -> Text
refactorDepth = \case
    Low -> "quick: items 1-3, no `tests.md`"
    Balanced -> "full"
    Max -> "full"

-- | What a re-review fixes, beyond how many run.
reReviewDepth :: Fuel -> Text
reReviewDepth = \case
    Low -> ", blockers and Not met fixed only"
    Balanced -> ""
    Max -> ""

-- | Who answers each kind of question: 'authority', row for row.
kinds :: Text
kinds =
    table
        ("Kind" : map rungText rungs)
        [ kindName kind : map (ruleText . (`authority` kind)) rungs
        | kind <- [minBound .. maxBound :: Kind]
        ]
  where
    rungs = [minBound .. maxBound]
    ruleText = \case
        Answers -> "answers"
        AnswersIf cond -> "answers if " <> condText cond
        Forwards -> "forwards"
        NeverAsked -> "never asked"
    -- A lead's, the review-lead's and the orchestrator's column is headed by the role on that rung.
    rungText = \case
        Worker -> "worker"
        Role.Lead -> roleText (role EngineerFlow).name
        ReviewLead -> roleText (role ReviewFlow).name
        Orchestrator -> roleText (role TenXFlow).name
        User -> "user"
    condText = \case
        RuleTest -> "it passes the rule test"
        FitsBreakdown -> "the task plan fits the confirmed breakdown"
        ObviousOrAnswered -> "the user already answered it, or it is obvious"
        OneRetry -> "no retry was spent on it yet"

{- | The kernel's severity caps ('Facts.Review.Logic.Clamp'), a row per case: the
highest severity a pr-review finding posts at while the case holds. The
least of every cap that holds wins.
-}
severityCaps :: Text
severityCaps =
    table
        ["Cap", "When", "Highest severity"]
        ( [
              [ source ByTestCode
              , "every location is test code"
              , highest (codeCap (pure Test))
              ]
          ]
            <> [ [source ByExposure, statedText stated, exposureCell stated]
               | stated <- map Stated [minBound .. maxBound] <> [Unstated]
               ]
            <> [ [source ByCategory, categoryLabel kind, Finding.severityText cap]
               | kind <- [minBound .. maxBound]
               , Just cap <- [categoryCap kind]
               ]
        )
  where
    source s = "`" <> capSourceName s <> "`"
    statedText = \case
        Stated exposure -> exposureText exposure
        Unstated -> "none, or another word"

-- | One cell, unless a category caps apart from the rest: then each such, and the rest as "other".
exposureCell :: Stated -> Text
exposureCell stated =
    case [ (kind, cap)
         | kind <- [minBound .. maxBound]
         , let cap = exposureCap stated kind
         , cap /= other
         ] of
        [] -> highest other
        apart ->
            Text.intercalate
                "; "
                ( [categoryLabel kind <> ": " <> highest cap | (kind, cap) <- apart]
                    <> ["other: " <> highest other]
                )
  where
    other = exposureCap stated OtherCase

-- | The severity a cap allows: with no cap, any.
highest :: Maybe Finding.Severity -> Text
highest = Finding.severityText . fromMaybe maxBound

-- | The paragraph every implementer, refactorer and fixer brief carries.
stopRule :: Text
stopRule =
    Text.unlines
        [ "> A question that blocks your work and that the repo, this brief and the plan"
        , "> do not settle, or choosing differently from a decision the plan states:"
        , "> stop at once. Commit and push the work you have, if any, as a"
        , "> normal commit with no WIP marker and `Remaining: <what is left>` in its"
        , "> body and as a line of your hand-back, plus `(does not build yet)` when"
        , "> it does not build."
        , "> Start your hand-back with `"
            <> needsDecision
            <> " <question>`, then that commit, what"
        , "> you tried and the evidence paths. Spawn no researcher."
        ]

needsDecision :: Text
needsDecision = tokenWordText NeedsDecisionWord

-- | The line a fixer brief carries after 'stopRule': the hand-back refuses any other @Touches:@ name.
touchesRule :: Text
touchesRule =
    Text.unlines
        [ "> End your hand-back with a `Touches:` line, what your fix changed, bare"
        , "> names only, comma-separated: " <> areaNames <> "."
        ]

-- | The line a review-lead brief carries instead of 'stopRule'.
planWrong :: Text
planWrong =
    Text.unlines
        [ "> The plan is wrong when a finding shows a wrong approach, a requirement that"
        , "> cannot be met, scope the plan does not hold, or a data-model or auth"
        , "> redesign. Do not stop early: finish the review, then make"
        , "> `"
            <> needsDecision
            <> " plan wrong: <finding>` the first line of your return, before"
        , "> the usual report. Every other finding, security included, goes in the table"
        , "> as usual."
        ]

{- | The paragraph each lead skill carries on what the hooks may miss: its
spawn and hand-back rules are the advice's own ('missedStepHook'), wrapped
as Markdown.
-}
hooksRule :: Text
hooksRule =
    Text.unlines . wrap 76 . Text.words $
        "**Hooks are best effort.** A worker's hand-back line lands in its own transcript, so the hooks may miss it. "
            <> capitalised (missedStepHook code)
            <> "."
  where
    code command = "`" <> command <> "`"
    capitalised text = case Text.uncons text of
        Just (first, rest) -> Text.cons (toUpper first) rest
        Nothing -> text

{- | The @Gap:@ line every agent hands back, as a malformed one is told
('gapLineRule'), then whose fix each source names and when each severity fits.
-}
gaps :: Text
gaps =
    Text.unlines $
        ["`" <> gapLineRule <> "`", ""]
            <> [ "- `" <> gapSourceText s <> "`: " <> gapSourceMeaning s <> "."
               | s <- [minBound .. maxBound :: GapSource]
               ]
            <> [""]
            <> [ "- `" <> severityText s <> "`: " <> severityMeaning s <> "."
               | s <- [minBound .. maxBound :: Severity]
               ]

-- | Words into lines of at most this many characters, greedily; a longer word stands alone.
wrap :: Int -> [Text] -> [Text]
wrap width = go
  where
    go = \case
        [] -> []
        word : rest -> fill word rest
    fill current = \case
        word : rest
            | Text.length current + 1 + Text.length word <= width ->
                fill (current <> " " <> word) rest
        rest -> current : go rest

{- | The line every step runner's brief carries: a hand-back whose line 1
opens with no token goes unrecorded where the run needs one (#439).
-}
handbackRule :: Text
handbackRule =
    Text.unlines
        [ "> Line 1 of your hand-back opens with one token, its payload on the same line,"
        , "> one of: "
            <> Text.intercalate ", " ["`" <> word <> "`" | word <- tokenWords]
            <> "."
        ]

-- | A Markdown table: the header, its rule, then a line per row.
table :: [Text] -> [[Text]] -> Text
table header body =
    Text.unlines
        [line header, "|" <> Text.intercalate "|" (map (const "---") header) <> "|"]
        <> rows body

rows :: [[Text]] -> Text
rows = Text.unlines . map line

-- | A row: a cell's own pipe is escaped, so it cannot split the cell (GFM).
line :: [Text] -> Text
line cells = "| " <> Text.intercalate " | " (map (Text.replace "|" "\\|") cells) <> " |"
