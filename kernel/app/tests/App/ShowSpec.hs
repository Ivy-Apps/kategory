module App.ShowSpec (spec) where

import App.Render qualified as Render
import App.Show (
    BriefRefusal (..),
    Holding (..),
    WorkerBegin (..),
    beginText,
    brief,
    briefPart,
    briefSection,
    showRun,
    workerBegin,
 )
import App.Testlib.World (saysAll)
import Data.Bifunctor (bimap)
import Data.ByteString qualified as BS
import Data.Either (fromLeft, fromRight)
import Data.Foldable (for_)
import Data.List ((\\))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf16LE)
import Engine.Graph.Flow (Runner (..))
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Decision (DecidedBy (..), Decision (..))
import Engine.Run.Stored.Event (EngineEvent (SpanStarted, Started), Start (..))
import Engine.Run.Stored.Span (
    Checkout (..),
    Harness (..),
    SpanOrigin (..),
    SpanStart (..),
 )
import Engine.Run.Stored.Weight (Weight (Important))
import Facts.Gaps.Api (GapEvent (Gapped))
import Facts.Gaps.Testlib.GapGen (bareGap)
import Facts.Notes.Api (NoteEvent (Noted))
import Facts.Review.Api (
    Depth (..),
    LockedReviewer (..),
    Repair (..),
    ReviewEvent (ReviewerPlanted),
    Reviewer (..),
    placedSlot,
    wholeDiff,
 )
import Facts.Review.Testlib.Fixtures (findingId)
import Facts.Workgraph.Api (
    Outcome (SliceDone),
    Slice (..),
    SliceJob (..),
    WorkgraphEvent (SliceAdded),
 )
import Hedgehog (assert, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handbacks.Api (tokenWords)
import Processes.Handover.Api (Tokens (..))
import Processes.Hooks.Api (
    Begin (..),
    Denial (..),
    DeniedCall (..),
    Denier (..),
    ErrorKind (..),
    FlagName (..),
    GuardName (..),
    InputRepair (..),
    LeadSkill (..),
    Observation (..),
    SessionEndReason (..),
 )
import Run.Catalog (outcome)
import Run.Event (
    Event (Observed, OfEngine, OfGap, OfNote, OfReview, OfWorkgraph, Took),
    decisionEvent,
 )
import Run.Job (BriefPart (..), Job (..), Prompted (..))
import Run.Role (leads)
import Run.State (RunState (..), Worker (..))
import Run.Table (agentRoles)
import Run.Testlib.LogLines (fuelSet, logOf, start, started)
import Run.Testlib.RunGen (
    flowGraph,
    forkGraph,
    g,
    happyPath,
    loadSteps,
    replayedOn,
    runAt,
    toSlice,
 )
import Run.Testlib.SessionGen (runLabels)
import Shared.Stored.Artifact (absPathText)
import Shared.Stored.FlowName (
    FlowName (ReviewFlow),
    ReviewedFlow (..),
    reviewedFlow,
 )
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (AgentId (..), Key (..), SpanId (..), runIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    ReviewTarget (..),
    RunFlow (Reviews),
    Url (..),
 )
import Shared.Stored.Text (knownVerbatim)
import Shared.Stored.Tier (Tier (..))
import Shared.Testlib.Spelled (requirementId, sliceId, titled)
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldNotBe,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the texts that need no run" $ do
    steps <- runIO loadSteps
    -- The steps a role runs, as a section it does not run names them.
    let stepsOf role = fromLeft [] (briefSection steps role (StateName "no such step"))

    describe "a role's brief" $ do
        it
            "is refused at a step the role does not run, naming each step it runs, for every step runner"
            $ for_ (filter (isNothing . leads) (agentRoles steps))
            $ \role ->
                briefAt steps g (runAt []) role Nothing
                    `shouldBe` Left (NoStepHere (stepsOf role))

        it
            "names every hand-back token for line 1 in each section, for every step runner"
            $ for_ (agentRoles steps)
            $ \role ->
                for_ (stepsOf role) $ \name ->
                    briefSection steps role name `shouldSatisfy` \case
                        Right text -> all (\word -> ("`" <> word) `Text.isInfixOf` text) tokenWords
                        Left _ -> False

        it "names every hand-back token for line 1 at a step the role runs" $ do
            let atImplement = runAt (fuelSet Balanced : take 18 happyPath)
            briefAt steps g atImplement (AgentRole "implementer") Nothing `shouldSatisfy` \case
                Right text ->
                    take 1 (Text.lines text) == ["## implement_slice"]
                        && all (\word -> ("`" <> word) `Text.isInfixOf` text) tokenWords
                Left _ -> False

        it "gives an implementer its step's task, then the stop rule" $
            briefSection steps (AgentRole "implementer") (StateName "implement_slice")
                `shouldSatisfy` \case
                    Right text ->
                        take 1 (Text.lines text) == ["## implement_slice"]
                            && Render.stopRule `Text.isSuffixOf` text
                    Left _ -> False

        it "gives a fixer the stop rule" $
            for_ (stepsOf (AgentRole "fixer")) $ \name ->
                briefSection steps (AgentRole "fixer") name
                    `shouldSatisfy` either (const False) (Render.stopRule `Text.isSuffixOf`)

        it "gives a review-lead the plan-wrong line" $
            for_ (stepsOf (AgentRole "review-lead")) $ \name ->
                briefSection steps (AgentRole "review-lead") name
                    `shouldSatisfy` either (const False) (Render.planWrong `Text.isSuffixOf`)

        it "is refused for a role that runs no step, naming no step" $
            briefAt steps g (runAt []) (AgentRole "Explore") Nothing
                `shouldBe` Left (NoStepHere [])

    describe "a reviewer's brief"
        $ it
            "asks for a line the diff shows in a pr-review alone, and is else the same as in a review"
        $ for_ [Locked (Blockers Standard), Grouped 1 (requirementId 1 :| [])]
        $ \reviewer -> do
            let placed = wholeDiff reviewer
                briefIn flow =
                    let graph = flowGraph (reviewedFlow flow)
                        run = reviewing graph flow placed
                     in Text.lines
                            <$> briefPart
                                steps
                                graph
                                run
                                run.start.worktree
                                (AgentRole "reviewer")
                                (OfReviewer (placedSlot placed))
                onlyIn xs ys = (\\) <$> briefIn xs <*> briefIn ys
            onlyIn PrReview Review
                `shouldBe` Right
                    [ "Give each finding a line of the new file the diff shows; for a deleted line, the nearest line left in its hunk. When the diff breaks code elsewhere, give the changed line and name the broken place in the why."
                    ]
            onlyIn Review PrReview `shouldBe` Right []

    describe "one section of a role's brief" $ do
        let researcher = AgentRole "researcher"
            reviewer = AgentRole "reviewer"
            headings = filter ("## " `Text.isPrefixOf`) . Text.lines

        it "holds only the step named, then the hand-back rule" $
            case briefSection steps researcher (StateName "research") of
                Right text ->
                    (headings text, Render.handbackRule `Text.isInfixOf` text)
                        `shouldBe` (["## research"], True)
                Left _ -> expectationFailure "no research section"

        it "is the role's sections, for every section, in order" $
            traverse
                (briefSection steps (AgentRole "review-lead"))
                [StateName "review_code", StateName "re_review"]
                `shouldSatisfy` either
                    (const False)
                    ( \texts ->
                        foldMap headings texts
                            == ["## review_code", "## re_review"]
                    )

        it "gives a review lane role only the review_group section" $
            briefSection steps (AgentRole "blockers-reviewer") (StateName "align_plan")
                `shouldBe` Left [StateName "review_group"]

        it "names the role's sections when it runs no such step" $
            briefSection steps reviewer (StateName "implement")
                `shouldBe` Left [StateName "review_group"]

    describe "state show" $ do
        it
            "lists which hook records the spawn and the hand-back of each step a subagent runs"
            $ shown steps []
                `shouldSatisfy` saysAll
                    [ "hooks:\n"
                    , "  gather/research.spawned: the spawn hook, as the lead spawns a researcher\n"
                    , "  gather/research.handed_back: the handback hook, at its hand-back\n"
                    , "  if a hook missed: after the spawn, if state next does not count it running, run state record <step>.spawned once; at its hand-back, if you recorded its spawn by hand or state next still counts it running, pipe it into state handback <role>, or echo FAILED \"<why>\" | state handback <role> if it died with none; a child run's init records its own spawn, and a child run whose agent died with none takes state record gone <child run> \"<why>\", never FAILED\n"
                    ]

        it "lists the run's gaps, oldest first, each after its seq" $
            shown steps [OfGap (Gapped (bareGap "one")), OfGap (Gapped (bareGap "two"))]
                `shouldSatisfy` Text.isInfixOf
                    "gaps:\n  1 harness other slowdown \"one\" (area plan, by engineer): open\n  2 harness other slowdown \"two\" (area plan, by engineer): open\n"

        it "lists the lines each label is on, oldest first, by label" $ do
            let events =
                    [ fuelSet Balanced
                    , OfNote (Noted "traps" "cold cache" (runLabels ["design"]) Useful)
                    , OfNote (Noted "live" "on main" mempty Core)
                    , OfNote (Noted "traps" "warm cache" (runLabels ["code", "design"]) Archive)
                    ]
            shown steps events
                `shouldSatisfy` Text.isInfixOf "labels:\n  code: r7f2:4\n  design: r7f2:2, r7f2:4\n"

        it "lists what the harness was observed doing, each after its seq" $ do
            let events =
                    [ fuelSet Balanced
                    , Observed
                        (AgentErrored (AgentKey (AgentId "a1b2")) RateLimited "You've hit\nyour limit")
                    , Observed (SessionEnded EndedByExit Nothing)
                    ]
            shown steps events
                `shouldSatisfy` Text.isInfixOf
                    "observed:\n  2 agent error rate_limited (subagent a1b2): You've hit your limit\n  3 session ended: exited\n"

        it "lists the context sizes and the loaded items it observed" $ do
            let events =
                    [ fuelSet Balanced
                    , Observed (HandoverContext (Tokens 312480))
                    , Observed (ResumeContext (Tokens 41210))
                    , Observed (ItemLoaded 2 (Tokens 2304))
                    ]
            shown steps events
                `shouldSatisfy` Text.isInfixOf
                    "observed:\n  2 context at handover: 312480 tokens\n  3 context at resume: 41210 tokens\n  4 loaded the item at seq 2, ~2304 tokens\n"

        it "lists a repaired hand-back by its role, its finding and the repair's case" $ do
            let events =
                    [ fuelSet Balanced
                    , Observed
                        ( HandbackRepaired
                            (AgentRole "blockers-reviewer")
                            (findingId "1.blockers.4")
                            (ExposureUnread "publik")
                        )
                    , Observed
                        ( HandbackRepaired
                            (AgentRole "verifier")
                            (findingId "1.blockers.4")
                            (VerdictReread "1.blockers.4 unproven no caller reaches it")
                        )
                    ]
            shown steps events
                `shouldSatisfy` Text.isInfixOf
                    "observed:\n  2 hand-back repaired (blockers-reviewer, 1.blockers.4): exposure_unread\n  3 hand-back repaired (verifier, 1.blockers.4): verdict_reread\n"

        it "lists a decision by who made it, and a denied call by its blocker" $ do
            let events =
                    [ fuelSet Balanced
                    , decisionEvent (Decision Lead Important (knownVerbatim "Kept\nSQLite"))
                    , Observed
                        ( CallDenied
                            ( Denial
                                Main
                                Nothing
                                (ShellCall "git push")
                                (Guard (GuardName "wait-guard"))
                                "wait for the checks"
                            )
                        )
                    ]
            shown steps events
                `shouldSatisfy` Text.isInfixOf
                    "observed:\n  2 decision by the lead, important: Kept SQLite\n  3 call denied (main agent) by hook wait-guard\n"

        it "lists a repaired input on one line, its line breaks escaped" $ do
            let repaired =
                    Observed . InputRepaired $
                        InputRepair {flag = FlagName "--tasks", given = "t1,\nt2", readAs = "t1,t2"}
            shown steps [fuelSet Balanced, repaired]
                `shouldSatisfy` Text.isInfixOf
                    "observed:\n  2 input repaired: --tasks \"t1,\\nt2\" read as \"t1,t2\"\n"

        it "cuts a repaired input's line short, however long its text" $ do
            let long = Text.replicate 500 "word "
                repaired =
                    Observed . InputRepaired $
                        InputRepair {flag = FlagName "<brief>", given = long <> "\n", readAs = long}
                told = Text.lines (shown steps [fuelSet Balanced, repaired])
            [ Text.length line < 200
              | line <- told
              , "input repaired: <brief>" `Text.isInfixOf` line
              ]
                `shouldBe` [True]

        it "lists no labels when no line carries one" $
            shown
                steps
                [fuelSet Balanced, OfNote (Noted "traps" "cold cache" mempty Useful)]
                `shouldSatisfy` (not . Text.isInfixOf "labels:")

    describe "how work begins" $ do
        let reviewer = AgentRole "reviewer"
            alignPlan = AgentRole "align-plan"
            implementer = AgentRole "implementer"

        it
            "gives a step runner with no run in its worktree nothing, for every step runner"
            $ for_ (filter (isNothing . leads) (agentRoles steps))
            $ \role ->
                beginText steps Nothing (SpawnedWorker role) `shouldBe` ""

        it "gives an align-plan spawned alone at align_plan that step's brief" $ do
            let state = spawned atAlignPlanEvents [(alignPlan, "Check the plan.")]
            toldIn steps state alignPlan unprompted
                `shouldBe` fromRight "" (briefSection steps alignPlan (StateName "align_plan"))

        it
            "gives a reviewer spawned beside the advice, at a step it does not run, no brief"
            $ toldIn steps (spawned atReviewEvents [(reviewer, "Look.")]) reviewer unprompted
                `shouldBe` ""

        it
            "tells a worker with no open span of its role nothing: its prompt is its brief"
            $ toldIn steps (runAt atAlignPlanEvents) alignPlan unprompted
                `shouldBe` ""

        it
            "tells an unprompted one of two implementers both unheld nothing"
            $ toldIn steps twoSlices implementer unprompted
                `shouldBe` ""

        it "gives one of two implementers both unheld the slice its prompt briefed" $
            toldIn
                steps
                twoSlices
                implementer
                (Unlinked mempty (Briefed (Set.singleton firstSpan)))
                `shouldSatisfy` Text.isPrefixOf "Slice: s1\n"

        it "gives an implementer the slice whose span no other agent holds" $
            toldIn
                steps
                twoSlices
                implementer
                (Unlinked (Set.singleton firstSpan) Unprompted)
                `shouldBe` fromRight
                    ""
                    ( briefPart
                        steps
                        g
                        twoSlices
                        twoSlices.start.worktree
                        implementer
                        (OfSlice (sliceId "s2"))
                    )

        it
            "keeps a linked implementer's own slice while another span of its role is open"
            $ do
                workerBegin steps g twoSlices implementer (Linked firstSpan)
                    `shouldSatisfy` \case
                        Keeps job -> job.part == Just (OfSlice (sliceId "s1"))
                        _ -> False
                toldIn steps twoSlices implementer (Linked firstSpan)
                    `shouldSatisfy` Text.isPrefixOf "Slice: s1\n"

        it "tells an agent linked to a span that ended nothing" $
            toldIn steps twoSlices implementer (Linked (SpanId 999))
                `shouldBe` ""

        it
            "gives the line naming its state brief for a brief past 10,000 UTF-16 units"
            $ do
                let state =
                        sliced (Text.replicate 5000 "\x1F600") [(implementer, "Slice: s1\nBrief: v1")]
                toldIn steps state implementer unprompted
                    `shouldBe` "state: this worker's brief is printed by `state brief implementer --slice s1`.\n"

        it
            "holds at most one step's section and at most 10,000 UTF-16 units, for any spans and holding"
            . hedgehog
            $ do
                events <-
                    forAll (Gen.element [atAlignPlanEvents, atReviewEvents, slicedEvents "build"])
                opened <-
                    forAll
                        ( Gen.list
                            (Range.linear 0 4)
                            ((,) <$> Gen.element (agentRoles steps) <*> Gen.element briefs)
                        )
                role <- forAll (Gen.element (agentRoles steps))
                let state = spawned events opened
                    -- Each open span, and one that ended.
                    spans = SpanId 999 : [SpanId worker.spawnedAt | worker <- state.workers]
                holding <-
                    forAll
                        ( Gen.choice
                            [ Linked <$> Gen.element spans
                            , Unlinked . Set.fromList
                                <$> Gen.subsequence spans
                                <*> Gen.choice
                                    [pure Unprompted, Briefed . Set.fromList <$> Gen.subsequence spans]
                            ]
                        )
                let told = toldIn steps state role holding
                assert (length (filter ("## " `Text.isPrefixOf`) (Text.lines told)) <= 1)
                assert (BS.length (encodeUtf16LE told) `div` 2 <= 10000)

        it
            "tells a spawned engineer its run starts at the init line of its prompt, then state next"
            $ beginText steps Nothing SpawnedLead
                `shouldSatisfy` saysAll ["`state init` line", "`state next`"]

        it
            "tells a worker at a fork of child runs of the flow its role leads its run starts as a lead's"
            $ toldAtFork steps (ChildRuns ReviewFlow) (AgentRole "review-lead")
                `shouldBe` beginText steps Nothing SpawnedLead

        it
            "tells a worker at a fork of agents of its role, a role that leads a flow, its run starts as a lead's"
            $ toldAtFork steps (Agents (AgentRole "review-lead")) (AgentRole "review-lead")
                `shouldBe` beginText steps Nothing SpawnedLead

        it
            "gives a review-lead at a fork of agents of its role the line that starts its review run under this run"
            $ do
                let (kids, run) = forkedAt (Agents (AgentRole "review-lead"))
                (Text.lines <$> briefAt steps kids run (AgentRole "review-lead") Nothing)
                    `shouldSatisfy` either
                        (const False)
                        (elem (reviewStart run "<branch>"))

        it
            "gives a review-lead under a run drafted locally the line that reviews its diff from the drafted base"
            $ do
                let (kids, forked) = forkedAt (Agents (AgentRole "review-lead"))
                    run =
                        forked
                            { drafted = Just (DraftPr (Url "local") (Branch "epic/base") (Branch "feature"))
                            }
                (Text.lines <$> briefAt steps kids run (AgentRole "review-lead") Nothing)
                    `shouldSatisfy` either
                        (const False)
                        (elem (reviewStart run "epic/base"))

        it
            "tells a review-lead to record its Fuel line only after the line that starts its run"
            $ do
                let (kids, run) = forkedAt (Agents (AgentRole "review-lead"))
                    split =
                        break ("state init" `Text.isInfixOf`)
                            . Text.lines
                            <$> briefAt steps kids run (AgentRole "review-lead") Nothing
                    fuelSetBefore = any ("fuel.set" `Text.isInfixOf`)
                (bimap fuelSetBefore (drop 1) <$> split)
                    `shouldBe` Right
                        ( False
                        ,
                            [ "Once init succeeds, record the Fuel line in a new call: state record fuel.set <level>."
                            ]
                        )

        it
            "tells a worker at a fork of agents of a role that leads no flow no lead's start"
            $ toldAtFork steps (Agents (AgentRole "researcher")) (AgentRole "researcher")
                `shouldNotBe` beginText steps Nothing SpawnedLead

        it
            "tells a lead skill it begins with state init, then state next, typed or called alike"
            $ do
                beginText steps Nothing (TypedSkill EngineerSkill Nothing)
                    `shouldBe` beginText steps Nothing (CalledSkill TenXSkill)
                beginText steps Nothing (TypedSkill EngineerSkill Nothing)
                    `shouldSatisfy` saysAll ["`state init ...`", "`state next`"]
  where
    shown steps events = showRun steps g (runAt events) (logOf (started :| events))
    -- The brief of a run that works where it started.
    briefAt steps graph run = brief steps graph run run.start.worktree
    -- A run of this review flow of a diff from main, with this reviewer planted.
    reviewing graph flow placed =
        replayedOn graph . logOf $
            OfEngine (Started start {flow = Reviews flow (ReviewsFrom (Branch "main"))})
                :| [fuelSet Balanced, OfReview (ReviewerPlanted placed)]
    -- The plan done and refined to align_plan; the run past refactor, at review.
    atAlignPlanEvents = fuelSet Balanced : take 12 happyPath
    atReviewEvents = fuelSet Balanced : take 23 happyPath
    -- Two slices drawn, s1 and s2, their implementers spawned in that order.
    twoSlices =
        sliced
            "build"
            [ (AgentRole "implementer", "Slice: s1\nBrief: v1")
            , (AgentRole "implementer", "Slice: s2\nBrief: v1")
            ]
    firstSpan = case twoSlices.workers of
        first : _ -> SpanId first.spawnedAt
        [] -> error "two slices open no span"
    -- The run at the slices' await, s1 and s2 drawn with this brief.
    slicedEvents drawn =
        fuelSet Balanced
            : toSlice
                <> [ OfWorkgraph (SliceAdded (Slice (sliceId "s1") [] (titled drawn) Builds))
                   , OfWorkgraph (SliceAdded (Slice (sliceId "s2") [] (titled drawn) Builds))
                   , Took mempty (outcome SliceDone)
                   ]
    sliced drawn = spawned (slicedEvents drawn)
    -- The run after these events, then a span opened per role and brief, in order.
    spawned events opened =
        runAt
            ( events
                <> [ OfEngine
                        ( SpanStarted
                            (SpanStart role role claudeCode text Nothing Nothing Nothing NoRepo Fresh)
                        )
                   | (role, text) <- opened
                   ]
            )
    claudeCode = Harness "claude-code"
    -- What a worker of this role is told as it begins at this state, so held.
    toldIn steps state role holding =
        beginText
            steps
            (Just (g, state, state.start.worktree, workerBegin steps g state role holding))
            (SpawnedWorker role)
    unprompted = Unlinked mempty Unprompted
    briefs = ["Slice: s1\nBrief: v1", "Slice: s2", "Reviewer: blockers", "Look.", ""]
    -- What an unprompted worker of this role is told at a fork of this runner.
    toldAtFork steps runner role =
        beginText
            steps
            (Just (kids, state, state.start.worktree, begun))
            (SpawnedWorker role)
      where
        (kids, state) = forkedAt runner
        begun = workerBegin steps kids state role unprompted
    -- The line that starts a review run under this run, from this base.
    reviewStart run base =
        "cd "
            <> Text.pack (absPathText run.start.worktree)
            <> " && state init --notes <dir> --flow review --parent "
            <> runIdText run.run
            <> " --base "
            <> base
    -- The run just started, at the @kids@ fork of 'forkGraph'.
    forkedAt runner =
        ( forkGraph runner
        , replayedOn (forkGraph runner) (logOf (started :| []))
        )
