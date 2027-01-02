module App.NextSpec (spec) where

import App.Next
import App.Record (
    Option (..),
    Starts (PipesHandback),
    commandOption,
    spawnChildOption,
 )
import App.Testlib.ActionGen (genAction)
import App.Testlib.PrintedPr (printedPr)
import Control.Monad (when)
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime)
import Engine.Graph.Flow (scopePath)
import Engine.Graph.Graph (Node (..), Place (..), placeName, places)
import Engine.Graph.Step (SomeStep (..), StepSet (stepName))
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Graph.Stored.Waiting (Waiting (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Rung (Rung (Lead))
import Engine.Run.Stored.Child (
    Child (..),
    Said (..),
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Concern (Concern (..))
import Engine.Run.Stored.Event (
    EngineEvent (
        Extended,
        Overridden,
        Restarted,
        SpanBound,
        SpanEnded,
        SpanStarted,
        Started,
        WorkerHandedBack
    ),
    Start (..),
 )
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (
    ChildTask (..),
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Engine.Run.Stored.Span (
    AgentGone (..),
    Checkout (..),
    HandoverReason (..),
    Harness (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
    unreported,
 )
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Testlib.ChildGen (childOf, genSaid)
import Engine.Testlib.SpanGen (genAgentGone)
import Facts.Delivery.Api (Outcome (..), Readiness (..))
import Facts.Planning.Api (Outcome (..))
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Asking (..),
    Basis (..),
    Kind (..),
    Proposal (..),
    Question (..),
    QuestionEvent (..),
    Refusal (MustAnswer),
    Route (..),
 )
import Facts.Questions.Api qualified as Ask (deliver)
import Facts.Review.Api (
    LockedReviewer (..),
    Outcome (..),
    Placed (..),
    RaisedIn (ThisRound),
    ReviewEvent (..),
    Reviewer (..),
    ReviewerMove (..),
    Severity (Major),
    Shard (..),
    ShardRef (WholeDiff),
    ShardScope (Whole),
    Slot,
    Tier (Code),
    Tiered (..),
    Verification (Unproven),
    VerifierGroup (..),
    atLine,
    placedSlot,
 )
import Facts.Review.Api qualified as Raise (Raise (At))
import Facts.Review.Api qualified as Seed
import Facts.Review.Api qualified as Slot
import Facts.Review.Testlib.Fixtures (findingAt, findingId, path, reason)
import Facts.Review.Testlib.Fixtures qualified as Review (line)
import Facts.Workgraph.Api (
    Outcome (..),
    TaskState (..),
    WorkgraphEvent (..),
    awaitedNamed,
 )
import Facts.Workgraph.Api qualified as Task
import Facts.Workgraph.Testlib.SliceGen (genTaskState)
import Hedgehog (Gen, PropertyT, assert, cover, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Api qualified as Relay
import Processes.Hooks.Api (ToolName (..))
import Run.Catalog (AnyStep (..), allSteps)
import Run.Event
import Run.Fold (Triaging (..), replay)
import Run.Role (drawnSteps, skipHere)
import Run.State (RunState (..), Worker (..), WorkerNode (..))
import Run.State qualified as State
import Run.Table (Steps)
import Run.Testlib.EventGen (answeredHere, corrected, genStopgapEvent)
import Run.Testlib.LogLines (fuelSet, logOf, start, started)
import Run.Testlib.Outcomes (pickOf, runOf, skipOf)
import Run.Testlib.RunGen (
    architectGraph,
    enoughIn,
    finalized,
    flowGraph,
    g,
    genAccepted,
    genAcceptedOn,
    givenPrompt,
    happyPath,
    loadSteps,
    replayedOn,
    resumeTail,
    reviewGraph,
    runAt,
    runUnder,
    securityGraph,
    securityScope,
    spawnPrompt,
    spawnedIn,
    tenXAt,
    tenXGraph,
    tenXReplay,
    ticketWritten,
 )
import Run.Testlib.SessionGen (genStart)
import Run.Testlib.SpanLines (childSpawned)
import Shared.Github.PrView (PrRef (..), PrView (..))
import Shared.Stored.FlowName (
    FlowName (..),
    LedFlow (..),
    ReviewedFlow (..),
    flowText,
    ledFlow,
 )
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (
    AgentId (..),
    EventId (Numbered),
    SpanId (..),
    TaskRef (..),
 )
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    Label (..),
    Picks (..),
    PlanCall (..),
    ReviewTarget (..),
    RunFlow (..),
    Sha (..),
    Shape (..),
    Task (..),
    TaskId (..),
    Url (..),
    epicNameText,
    runFlowName,
 )
import Shared.Stored.Text (OneLine)
import Shared.Testlib.ArtifactGen (
    genEpicName,
    genEpicPrefix,
    genNearMiss,
    genSha,
 )
import Shared.Testlib.Spelled (oneLine, run, runId, shardId, titled)
import Shared.Testlib.TaskFixtures (commit, plainTask, refTo, sha, ticketUrl)
import Shared.Testlib.TaskGen (genRunFlow, genShape)
import Shared.Testlib.TextGen (genOneLine, genText)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.Next" $ do
    steps <- runIO loadSteps
    let next facts state =
            commandsOnly
                (advise steps (flowGraph (runFlowName state.start.flow)) facts state).action
        explainedAt state =
            explained
                Map.empty
                state.start
                (advise steps (flowGraph (runFlowName state.start.flow)) noFacts state)

    it "advice_is_equal_under_any_principal_of_one_task_shape_up_to_delivery"
        . hedgehog
        $ do
            events <- forAll genAccepted
            facts <- forAll genFacts
            one <- forAll genStart
            other <- forAll genStart
            -- One task shape for both: a round on an existing PR skips ready by its shape, not by who asks.
            let under from =
                    runUnder
                        start
                            { principal = confirming (shapedAs one.principal from.principal)
                            , interface = from.interface
                            }
                        events
                decided state = (due facts state, advise steps g facts state)
            decided (under one) === decided (under other)

    it
        "ci_is_deferred_exactly_when_the_pr_github_shows_is_open_and_into_an_epic_else_when_the_logged_draft_is"
        . hedgehog
        $ do
            from <- forAll genStart
            logged <- forAll genBase
            shown <- forAll . Gen.frequency $ [(1, pure Nothing), (2, Just <$> genShown)]
            let under = start {principal = from.principal, interface = from.interface}
                (into, base) = maybe logged fst shown
                over = any ((`elem` [IsMerged, IsClosed]) . (.readiness) . snd) shown
                deferred = into == AnEpic && not over
                opens prefix (Branch name) = prefix `Text.isPrefixOf` name
            cover 10 "into epic/<name>" (into == AnEpic && opens "epic/" base)
            cover 10 "into epic-<name>" (into == AnEpic && opens "epic-" base)
            cover 10 "into a near miss of an epic" (into == NearMiss)
            cover 10 "into main" (into == Main)
            cover 10 "deferred" deferred
            cover 5 "into an epic, but over" (into == AnEpic && over)
            cover 5 "no PR shown, an epic logged" (isNothing shown && fst logged == AnEpic)
            cover 5 "no PR shown, no epic logged" (isNothing shown && fst logged /= AnEpic)
            cover
                5
                "an epic logged, a PR into no epic shown"
                (isJust shown && fst logged == AnEpic && into /= AnEpic)
            due noFacts {pr = snd <$> shown} (runUnder under (atCiDraftedInto (snd logged)))
                === if deferred then Just (stepTook AwaitCiDeferred) else Nothing

    it "advice_is_equal_with_or_without_stopgaps" . hedgehog $ do
        events <- forAll genAccepted
        facts <- forAll genFacts
        stopgaps <-
            forAll
                ( Gen.list
                    (Range.linear 1 10)
                    ((,) <$> Gen.int (Range.linear 0 (length events)) <*> genStopgapEvent)
                )
        -- Each stopgap event goes in at its drawn place among the run's events.
        let withStopgaps =
                foldr (\(i, stopgap) es -> take i es <> [stopgap] <> drop i es) events stopgaps
            decided state = (due facts state, advise steps g facts state)
        decided (runUnder start withStopgaps) === decided (runUnder start events)

    describe "a worker's hand-back no question took up" $ do
        it "leads every flow but a fleet run's, its facts as without one" . hedgehog $ do
            flow <- forAll (Gen.filter (/= Leads Fleet) genRunFlow)
            (without, with, (role, line) :| _) <- withHandbacks steps flow

            with.action === TriageHandback role line
            with.facts === without.facts

        it "never leads a fleet run: it only adds a fact" . hedgehog $ do
            (without, with, handbacks) <- withHandbacks steps (Leads Fleet)

            cover 20 "more than one waits" (length handbacks > 1)
            let step advice = (advice.action, advice.more, advice.at, advice.leads, advice.prompt)
            step with === step without
            let (same, added) = splitAt (length without.facts) with.facts
            same === without.facts
            length added === length handbacks

    -- So a check of a step's name and a match on a wait's give one advice in either order.
    it "no_step_has_a_waits_name" $
        [ stepName s
        | AnyStep _ (SomeStep s) <- allSteps <> drawnSteps
        , isJust (awaitedNamed (stepName s))
        ]
            `shouldBe` []

    describe "pullRequestOf" $ do
        it "reads back the PR gh prints" . hedgehog $ do
            pr <- forAll genPullRequest
            pullRequestOf (printedPr pr) === Right (Just pr)

        it "reads gh's no-PR failure as no PR" $
            pullRequestOf (PrViewFailed "no pull requests found for branch \"b\"\n")
                `shouldBe` Right Nothing

        it "says why GitHub was not read" $
            map
                pullRequestOf
                [ PrViewTimedOut 10
                , PrViewFailed
                    "error connecting to api.github.com\ncheck your internet connection\n"
                , PrViewPrinted
                    "{\"url\":\"u\",\"baseRefName\":\"main\",\"baseRefOid\":\"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa\",\"headRefName\":\"b\",\"isDraft\":false,\"state\":\"LOCKED\"}"
                ]
                `shouldBe` [ Left "gh pr view timed out after 10s"
                           , Left "gh pr view: error connecting to api.github.com"
                           , Left "gh pr view printed no PR: Error in $: unknown PR state LOCKED"
                           ]

    describe "prRef" $ do
        it "reads the PR a review reviews by its URL, whatever its shape" . hedgehog $ do
            shape <- forAll genShape
            url <- forAll (Url <$> genText)
            cover 10 "a round" (shape /= OwnPr)
            cover 10 "its own PR" (shape == OwnPr)
            prRef (Reviews Review (ReviewsPr url)) shape === PrAt url

        it "reads the branch's PR for any other run of its own PR" . hedgehog $ do
            flow <- forAll genFlowNamingNoPr
            prRef flow OwnPr === BranchPr

        it "reads a round's PR by its URL for any other run" . hedgehog $ do
            flow <- forAll genFlowNamingNoPr
            url <- forAll (Url <$> genText)
            prRef flow (RoundOn url) === PrAt url

    describe "fuel" $ do
        it "advises a root's Fuel step first, the user asked only when no Fuel is given" $
            (\advice -> (commandsOnly advice.action, last (Text.lines advice.prompt)))
                (advise steps g noFacts (runAt []))
                `shouldBe` ( offering ["state record fuel.set <fuel>"]
                           , "No Fuel given yet: take your brief's or the request's Fuel line; with none, ask the user once: low, balanced, max."
                           )

    describe "gather" $ do
        it
            "offers each action and enough at the gather's pick, each by its pick and where it leads"
            $ explainedAt (runAt (knobs Balanced)) `shouldBe` gatherPick

        it
            "says the research pick spawns a researcher in the background where the interface can"
            $ last
                ( explained
                    Map.empty
                    start {interface = Set.insert Background start.interface}
                    (advise steps g noFacts (runAt (knobs Balanced)))
                )
                `shouldBe` "  state record gather.research - on to gather/research, which spawns a researcher in the background"

        it
            "says the research pick spawns a researcher by the spawner tool in a run whose spawner spawns"
            $ last
                ( explained
                    spawnAgents
                    start
                        { flow = Reviews Review (ReviewsFrom (Branch "main"))
                        , principal = ByUser OwnPr
                        , interface = Set.fromList [Background, Spawner]
                        }
                    (advise steps g noFacts (runAt (knobs Balanced)))
                )
                `shouldBe` "  state record gather.research - on to gather/research, which spawns a researcher by spawn_agents"

        it
            "advises a researcher's spawn at the research state, the hook recording it, as its SPAWN says"
            $ do
                explained
                    Map.empty
                    child
                    (advise steps g noFacts (runAt (knobs Balanced <> [pickResearch])))
                    `shouldBe` [ "at gather/research: a step a researcher subagent runs"
                               , "next: spawn it with the task below, then state next"
                               , "if a hook missed: after the spawn, if state next does not count it running, run state record gather/research.spawned once; at its hand-back, if you recorded its spawn by hand or state next still counts it running, pipe it into state handback researcher, or echo FAILED \"<why>\" | state handback researcher if it died with none"
                               , "outcomes:"
                               , "  spawned - back to gather, the gather loop's next round"
                               ]
                deliver Map.empty child (Spawn (AgentRole "researcher") Nothing)
                    `shouldBe` "SPAWN researcher background: no"

        it
            "prints each action's task on its own line, so the researcher's reads apart from the interview's"
            $ length (Text.lines (advise steps g noFacts (runAt (knobs Balanced))).prompt)
                `shouldBe` 2

        it "advises the 10x's gather as the engineer's, with no Fuel ask" $
            next noFacts tenXStarted `shouldBe` choosing

        it "waits at the researchers' await after enough while a researcher is open" $
            next
                noFacts
                (runAt (knobs Balanced <> researched <> [took "gather" "enough"]))
                `shouldBe` offering ["end your turn"]

        it "offers enough again once every researcher handed back" $
            explainedAt
                ( runAt
                    ( knobs Balanced
                        <> researched
                        <> [ stepTook ResearchHandedBack
                           , OfEngine
                                ( SpanEnded
                                    (SpanId (fromIntegral (length (knobs Balanced <> researched))))
                                    (NoHandback Nothing)
                                    unreported
                                    Nothing
                                )
                           ]
                    )
                )
                `shouldBe` explainedAt (runAt (knobs Balanced))

        it "asks the user whether to go on once the questions are used up" $
            next noFacts (runAt (knobs Balanced <> questions 60))
                `shouldBe` Ask Stuck "Interview questions: 60 of 60 used, none left: go on?"

        it
            "asks the user whether to go on at the questions' end, after a Stuck question before it"
            $ next
                noFacts
                (runAt (knobs Balanced <> answeredYes goOn gathering <> questions 60))
                `shouldBe` Ask Stuck "Interview questions: 60 of 60 used, none left: go on?"

        it "asks the user whether to go on once the researchers are used up" $
            next noFacts (runAt (knobs Low <> researched))
                `shouldBe` Ask Stuck "Researchers: 1 of 1 used, none left: go on?"

        it "extends on the user's yes, or ends the gather" $ do
            let onStuck = knobs Balanced <> questions 60 <> answeredYes goOn gathering
            next noFacts (runAt onStuck)
                `shouldBe` offering
                    [ "state record gather.enough"
                    , "state record gather.research"
                    , "state record extend <why>"
                    ]
            next noFacts (runAt (onStuck <> [OfEngine (Extended "the user goes on")]))
                `shouldBe` choosing

    it "names where a spawned step's outcomes lead, for the hook records them" $
        explainedAt (atPick Balanced [picked [], fixDone])
            `shouldBe` [ "at re_review: a step a review-lead subagent runs"
                       , "next: spawn it with the task below, then state next"
                       , "if a hook missed: at its hand-back, if you recorded its spawn by hand or state next still counts it running, pipe it into state handback review-lead, or echo FAILED \"<why>\" | state handback review-lead if it died with none"
                       , "outcomes:"
                       , "  clean - on to describe"
                       , "  rows - back to pick, the fix loop's next round"
                       ]

    it
        "advises spawning the child review run at the review fork, its init moving the run on"
        $ next noFacts (runAt (past 23))
            `shouldSatisfy` offers (== ["state brief review-lead"])

    it
        "says the review fork's child spawns in the foreground where the interface has no background"
        $ explainedAt (runAt (past 23))
            `shouldSatisfy` any
                ( \line ->
                    "  state brief review-lead - " `Text.isPrefixOf` line
                        && " a review-lead with it in the foreground" `Text.isSuffixOf` line
                )

    describe "pick" $ do
        it "offers pick.loop while a re-review is left" $
            next noFacts (atPick Balanced [])
                `shouldSatisfy` offers (any ("state record pick.loop" `Text.isPrefixOf`))

        it "offers only pick.final once no re-review is left" $
            next noFacts (atPick Low looped)
                `shouldSatisfy` offers (all ("state record pick.final" `Text.isPrefixOf`))

        it "offers pick.final beside the fixer at a stuck fix once Stuck was asked" $ do
            let stuckAt asked =
                    atPick Balanced (looped <> [picked ["A"]] <> asked)
                finalLeads = filter ("pick.final" `Text.isInfixOf`) . explainedAt . stuckAt
            map finalLeads [[], ruledStuck "stop"]
                `shouldBe` [ []
                           ,
                               [ "  state record pick.final [--row <label>]... [--verdict R<number>=<met|not-met|unverified>]... - on to describe"
                               ]
                           ]

        it
            "offers pick.final beside the re-review once Stuck was answered at fix in this round"
            $ filter
                ("pick.final" `Text.isInfixOf`)
                ( explainedAt . atPick Balanced $
                    stuckRounds ["A"] ["A"] <> ruledStuck "go on" <> [fixDone]
                )
                `shouldBe` [ "  state record pick.final [--row <label>]... [--verdict R<number>=<met|not-met|unverified>]... - on to describe"
                           ]

        it "stuck_is_asked_once_a_round" . hedgehog $ do
            same <- forAll (Gen.element ["A", "B", "C"])
            first <- forAll (Gen.subsequence ["A", "B", "C"])
            second <- forAll (Gen.subsequence ["A", "B", "C"])
            third <- forAll (Gen.subsequence ["A", "B", "C"])
            answer <- forAll (Gen.element ["go on", "stop", "change course"])
            let answered = stuckRounds (same : first) (same : second) <> ruledStuck answer
                isStuck = \case
                    Ask Stuck _ -> True
                    _ -> False
            -- The round goes on from fix to re-review: its Stuck question stays answered.
            isStuck (next noFacts (atPick Max (answered <> [fixDone]))) === False
            -- The re-review's rows start the next round: still stuck, it is asked again.
            isStuck
                (next noFacts (atPick Max (answered <> fixed <> [picked (same : third)])))
                === True

    describe "confirm" $ do
        -- The Confirm these events lead to, asked and answered so.
        let confirmAnswered events choice =
                events <> asked <> [answeredHere question.qid (Chose choice) TheUser]
              where
                (question, asked, _) = byRow (runAt events) Confirm (oneLine "the plan holds?")
        it "asks Confirm at confirm" $
            next noFacts atConfirm `shouldSatisfy` \case
                Ask Confirm _ -> True
                _ -> False

        it "asks Confirm once, then advises its outcome" $
            next noFacts (runAt (confirmAnswered (past 14) "confirmed"))
                `shouldBe` offering
                    [ "state record confirm.confirmed"
                    , "state record confirm.adjusted"
                    , "state record confirm.questions"
                    ]

        it "asks Confirm again once questions take the plan back through present" $
            next noFacts (runAt (confirmAnswered (past 14) "questions" <> questioned 1))
                `shouldSatisfy` \case
                    Ask Confirm _ -> True
                    _ -> False

        it "still asks Confirm past the 20th question, and extend grants 20 more" $ do
            let atQuestion n = runAt (past 14 <> questioned n)
                extended = questioned 20 <> [OfEngine (Extended "the user goes on")]
            ( next noFacts (atQuestion 19)
                , next noFacts (atQuestion 20)
                , foldMap
                    (spentOf "Questions")
                    [atQuestion 20, runAt (past 14 <> extended)]
                )
                `shouldBe` ( Ask Confirm "the presented plan: confirmed, or adjusted, or questions?"
                           , Ask Confirm "the presented plan: confirmed, or adjusted, or questions?"
                           , ["Questions: 20 of 20 used, none left", "Questions: 0 of 20 used, 20 left"]
                           )

        it
            "offers extend before the exits once Confirm is answered at the questions' cap"
            $ next noFacts (runAt (confirmAnswered (past 14 <> questioned 20) "questions"))
                `shouldBe` offering
                    [ "state record extend <why>"
                    , "state record confirm.adjusted"
                    , "state record confirm.confirmed"
                    ]

        it
            "asks Confirm no second time once extend follows its answer at the questions' cap"
            $ next
                noFacts
                ( runAt
                    ( confirmAnswered (past 14 <> questioned 20) "questions"
                        <> [OfEngine (Extended "the user asks questions first")]
                    )
                )
                `shouldBe` offering
                    [ "state record confirm.confirmed"
                    , "state record confirm.adjusted"
                    , "state record confirm.questions"
                    ]

        it
            "shows the correction at gather and plan, and no more once the plan is written"
            $ do
                let adjusted =
                        past 14 <> [stepTook ConfirmAdjusted, stepTook (AdjustDone fewer)]
                map
                    (replanned . runAt)
                    [adjusted, adjusted <> take 7 happyPath, adjusted <> take 8 happyPath]
                    `shouldBe` [[shownFewer], [shownFewer], []]

    describe "the propose block" $ do
        let settledRun task events =
                runUnder
                    start
                        { Event.principal =
                            ByRole (Parent (runId "p1") (InFan task)) OwnPr ParentDecided
                        , Event.interface = Set.empty
                        }
                    (fuelSet Balanced : take 8 happyPath <> events)
        it
            "runs a settled plan's refine passes at Balanced, for an architect's and a 10x's child"
            $ [ ( due nothingRead (settledRun task [])
                , State.nodeName (settledRun task [Took mempty (runOf "refine")]).at
                )
              | task <- [Untasked, Tasked (TaskId "t1")]
              ]
                `shouldBe` replicate
                    2
                    (Just (Took mempty (runOf "refine")), StateName "simplify_plan")

    describe "the architect" $ do
        let architectRun = architectOf . (knobs Balanced <>)
            nextOn = next noFacts . architectRun
        it "asks the architect's Fuel first, as the engineer's" $
            next noFacts (architectOf []) `shouldBe` next noFacts (runAt [])

        it
            "offers each talk action and enough at its one pick"
            $ nextOn []
                `shouldBe` offering
                    [ "state record architect.discuss"
                    , "state record architect.enough"
                    , "state record architect.explain"
                    , "state record architect.finalize"
                    , "state record architect.prompt"
                    , "state record architect.research"
                    , "state record architect.review"
                    ]

        it "runs an explain inline, back to the pick" $
            nextOn [took "architect" "explain"]
                `shouldBe` offering ["state record explain.done"]

        it "spawns a review-lead at review" $
            nextOn [took "architect" "review"]
                `shouldBe` Spawn (AgentRole "review-lead") Nothing

        it
            "opens finalize at derisk's pick once its skip runs it, as the engineer's derisk"
            $ nextOn [took "architect" "finalize", Took mempty (runOf "derisk")]
                `shouldBe` offering
                    [ "state record derisk.enough"
                    , "state record derisk.interview"
                    , "state record derisk.research"
                    ]

        it "adopts a confirmed design by itself, then offers its delivery" $
            let confirmed = architectRun (init (finalized "design.md"))
             in (due noFacts confirmed, nextOn (finalized "design.md"))
                    `shouldBe` ( Just (stepTook AdoptDone)
                               , offering
                                    [ "state record deliver.doc"
                                    , "state record deliver.issue"
                                    , "state record deliver.notes"
                                    ]
                               )

        {- Every entry point (state next, state ask, resume, the spawn hook)
        commits what 'due' names until it names nothing
        ("App.Shell.Settled"'s settledRun), with GitHub's facts or none: so each entry here is one
        such settle, under its own facts.
        -}
        it "appends_adopt_done_once_however_many_entry_points_settle_a_confirmed_design"
            . hedgehog
            $ do
                talk <-
                    concat
                        <$> forAll
                            ( Gen.list
                                (Range.linear 0 3)
                                ( Gen.element
                                    [ [took "architect" "explain", stepTook ExplainDone]
                                    , ticketWritten
                                    ]
                                )
                            )
                entries <-
                    forAll (Gen.list (Range.linear 1 4) (Gen.choice [pure nothingRead, genFacts]))
                let confirmed = knobs Balanced <> talk <> init (finalized "design.md")
                    adopts = length . filter (== stepTook AdoptDone)
                    -- Bounded, so a 'due' that never settles fails rather than hangs.
                    settle facts = go (10 :: Int)
                      where
                        go 0 events = events
                        go n events = case due facts (architectOf events) of
                            Nothing -> events
                            Just event -> go (n - 1) (events <> [event])
                    settled = foldl (flip settle) confirmed entries
                adopts settled - adopts confirmed === 1
                settle nothingRead settled === settled

        it "writes the issue at the ticket step, its url recorded" $
            nextOn (finalized "design.md" <> [took "deliver" "issue"])
                `shouldBe` offering ["state record ticket.written <url>"]

        it "writes a doc, its path recorded" $
            nextOn (finalized "design.md" <> [took "deliver" "doc"])
                `shouldBe` offering ["state record doc.written <path>"]

        it "asks which prompt to write: an engineer's or a 10x's" $
            nextOn [took "architect" "prompt"]
                `shouldBe` offering
                    [ "state record prompt_kind.10x"
                    , "state record prompt_kind.engineer"
                    ]

        it
            "asks whether to give an engineer's prompt or spawn on it, then has it written"
            $ let engineerPrompt =
                    [ took "architect" "prompt"
                    , took "prompt_kind" "engineer"
                    ]
                  how way = engineerPrompt <> [took "prompt_how" way]
               in ( nextOn engineerPrompt
                  , nextOn (how "give")
                  , nextOn (how "spawn")
                  )
                    `shouldBe` ( offering
                                    [ "state record prompt_how.give"
                                    , "state record prompt_how.spawn"
                                    ]
                               , offering ["state record brief.written <path>"]
                               , offering ["state record spawn/brief.written <path>"]
                               )

        it "briefs a child engineer on its prompt, with no confirm" $
            nextOn spawnPrompt
                `shouldBe` offering ["state brief engineer"]

        it "gives a second engineer's prompt after a spawn with no extend" $
            nextOn (spawnPrompt <> [childSpawned] <> givenPrompt <> take 3 givenPrompt)
                `shouldBe` offering ["state record brief.written <path>"]

        it "gives a 10x's prompt only, back at the talk once written" $
            let tenX =
                    [ took "architect" "prompt"
                    , took "prompt_kind" "10x"
                    ]
             in ( nextOn tenX
                , nextOn (tenX <> [tookIn (scopePath "10x") (BriefWritten "/n/p.md")])
                )
                    `shouldBe` ( offering ["state record 10x/brief.written <path>"]
                               , nextOn []
                               )

        it "ends with no ticket on enough, naming its notes file" $
            nextOn (enoughIn "architect")
                `shouldBe` Done (ArchitectEnd architectNotes Nothing [])

        it "ends naming its notes file and the ticket's url it wrote" $
            nextOn (ticketWritten <> enoughIn "architect")
                `shouldBe` Done (ArchitectEnd architectNotes (Just ticketUrl) [])

        it
            "tells the discussion to send its Explain message before each question, in the same turn"
            $ ( advise
                    steps
                    architectGraph
                    noFacts
                    (architectRun [took "architect" "discuss"])
              ).prompt
                `shouldSatisfy` any
                    ( \line ->
                        "Discuss:" `Text.isPrefixOf` line
                            && "First send the Explain message" `Text.isInfixOf` line
                            && "then the question as text" `Text.isInfixOf` line
                            && "in the same turn" `Text.isInfixOf` line
                    )
                    . Text.lines

    it "names a subagent's role with its article" $
        map
            (Text.isPrefixOf "at refactor: a step a refactorer subagent runs")
            (take 1 (explainedAt (runAt (past 22))))
            `shouldBe` [True]

    it "advises a scoped step's outcomes under their qualified names" $ do
        let atSecurityPick =
                replayedOn securityGraph . logOf $
                    started
                        :| [ stepTook (ReviewRows sha)
                           , stepTook (PickFinal (Picks Set.empty Map.empty))
                           , tookIn securityScope (ReviewRows sha)
                           ]
        commandsOnly (advise steps securityGraph noFacts atSecurityPick).action
            `shouldBe` offering
                [ "state record security/pick.final [--row <label>]... [--verdict R<number>=<met|not-met|unverified>]..."
                , "state record security/pick.loop [--row <label>]... [--verdict R<number>=<met|not-met|unverified>]..."
                ]

    describe "due" $ do
        it "records nothing at the gather's choice" $
            due noFacts (runAt (knobs Low)) `shouldBe` Nothing

        it "skips the refactor at or below its changed lines" $
            due noFacts {changedLines = Just 100} atRefactor
                `shouldBe` Just (Took mempty (skipOf "refactor"))

        it
            "runs the refactor above its changed lines, and leaves it to the agent when they are unknown"
            $ map
                (\changed -> due noFacts {changedLines = changed} atRefactor)
                [Just 101, Nothing]
                `shouldBe` [Just (Took mempty (runOf "refactor")), Nothing]

        -- Fuel is the only dial: no skip state waits on an agent's pick once the changed lines are read.
        it
            "fuel_is_the_only_dial: records the way on at every skip state, in every flow, at every Fuel"
            $ [ (flowText flowName, placeName place, fuel, changed)
              | flowName <- [minBound .. maxBound]
              , place <- Set.toList (places (flowGraph flowName))
              , isJust (skipHere place.name)
              , fuel <- [minBound .. maxBound]
              , changed <- [0, 100, 101, 1000]
              , isNothing
                    ( due
                        noFacts {changedLines = Just changed}
                        (runAt (knobs fuel)) {State.at = At place}
                    )
              ]
                `shouldBe` []

        it "skips a block its Fuel always skips, whatever the changed lines" $
            [ due noFacts {changedLines = changed} atLowRefactor
            | changed <- [Just 0, Just 1000, Nothing]
            ]
                `shouldBe` replicate 3 (Just (Took mempty (skipOf "refactor")))

        it "says what decides the refactor when its changed lines are unknown" $
            skippable atRefactor
                `shouldBe` ["Balanced: skip it at or below 100 changed lines, else run it"]

        it "records the draft PR GitHub already has" $
            due
                withPr {pr = Just (prOf IsDraft)}
                (runAt (past 15))
                `shouldBe` Just (stepTook (DraftDone draftPr))

        it "takes a merged or closed PR on the branch for an old one, not the draft" $
            [ due
                withPr {pr = Just (prOf over)}
                (runAt (past 15))
            | over <- [IsMerged, IsClosed]
            ]
                `shouldBe` [Nothing, Nothing]

        it "waits on CI on the engineer's own PR, by its url" $
            next withPr (runAt (past 27))
                `shouldBe` AwaitOn (CiOn (PrsKnown (prUrl :| [])))

        it
            "offers a wait on CI its green and red alone: the kernel records a deferred one"
            $ map (.command) (advise steps g withPr (runAt (past 27))).leads
                `shouldBe` ["state record await_ci.green", "state record await_ci.red <check>..."]

        it
            "leaves the wait on CI to the agent when no PR was read and the logged draft goes into main"
            $ due noFacts (runAt (past 27)) `shouldBe` Nothing

        it "defers the CI of a round's PR into an epic, then skips ready" $
            [ due
                noFacts
                    { pr =
                        Just (prOf IsReady) {draft = DraftPr prUrl (Branch "epic/limits") (Branch "b")}
                    }
                (runUnder userRound (past 27 <> went))
            | went <- [[], [stepTook AwaitCiDeferred]]
            ]
                `shouldBe` [ Just (stepTook AwaitCiDeferred)
                           , Just (stepTook (ReadySkipped prUrl))
                           ]

        it "records ready once GitHub says the PR is ready" $
            due withPr {pr = Just (prOf IsReady)} atReady
                `shouldBe` Just (stepTook (ReadyDone prUrl))

        it "asks the user to confirm a user's round's plan, as before targets" $ do
            let roundAtConfirm = runUnder userRound (past 14)
            (due withPr roundAtConfirm, next withPr roundAtConfirm)
                `shouldSatisfy` \case
                    (Nothing, Ask Confirm _) -> True
                    _ -> False

        it
            "records a user's round's PR in review as its draft, and skips ready though GitHub says it is ready"
            $ [ due
                    withPr {pr = Just (prOf IsReady)}
                    (runUnder userRound (past n))
              | n <- [15, 28]
              ]
                `shouldBe` [Just (stepTook (DraftDone draftPr)), Just (stepTook (ReadySkipped prUrl))]

    describe "the 10x's fan-out" $ do
        let t1 = plainTask "t1" []
            t2 = plainTask "t2" []
            heavy name = (plainTask name []) {heavy = True}
            asks = Question (QId (runId "c1") 1) Design (oneLine "which store?")
            fromChild = OfWorkgraph (Spawned (childOf "c1" "t1")) : asksUp "c1" asks
            nextIn tasks = next noFacts . tenXAt tasks
            -- What the run states of each task.
            taskLines tasks =
                filter ("task " `Text.isPrefixOf`) . factLines tenXGraph noFacts . tenXAt tasks
            -- The children state show says a restart lost.
            shownLost state =
                [ runId lost
                | "task" : _ : "child" : lost : rest <-
                    map Text.words (factLines tenXGraph noFacts state)
                , "lost at a restart" `Text.isPrefixOf` Text.unwords rest
                ]
            -- The children state next resumes as lost at a restart.
            resumedLost state =
                [ child'
                | let advice = advise steps tenXGraph noFacts state
                , Resume child' why <- advice.action : advice.more
                , "lost at a restart" `Text.isPrefixOf` why
                ]
        it "spawns the next free task" $
            nextIn (t1 :| [t2]) [OfWorkgraph (Spawned (childOf "c1" "t1"))]
                `shouldBe` engineerFor "t2"
        it "offers a 10x child at its fork, where the architect's offers none" $
            map
                ( \lead ->
                    "state brief 10x" `Text.isInfixOf` (spawnChildOption lead EngineerFlow).means
                )
                [TenXFlow, ArchitectFlow]
                `shouldBe` [True, False]
        it
            "has a child that ended unrecorded handed back first, one it holds finished never"
            $ [ next
                    noFacts {ended = [runId "c1"]}
                    (tenXAt (t1 :| [t2]) (OfWorkgraph (Spawned (childOf "c1" "t1")) : said))
              | said <-
                    [[], [childFinished "c1" "done"]]
              ]
                `shouldBe` [ offering ["state handback engineer"]
                           , offering ["state record task t1 review <url>"]
                           ]
        it "spawns a second heavy task while one runs" $
            nextIn (heavy "t1" :| [heavy "t2"]) [OfWorkgraph (Spawned (childOf "c1" "t1"))]
                `shouldBe` engineerFor "t2"
        it "awaits a dependency's merge, not a park of its dependent" $ do
            let reviewed =
                    [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                    , childFinished "c1" "PR #1"
                    , OfWorkgraph (TaskMoved (refTo "t1") (InReview prUrl))
                    ]
            map
                (nextIn (t1 :| [plainTask "t2" ["t1"]]))
                [reviewed, reviewed <> [OfWorkgraph (TaskMoved (refTo "t1") (Merged prUrl))]]
                `shouldBe` [ AwaitMerge ((TaskId "t1", Just prUrl) :| [])
                           , engineerFor "t2"
                           ]
        it "stops the run at merge once every task is parked" $
            nextIn
                (t1 :| [t2])
                [ OfWorkgraph (TaskMoved (refTo "t1") (Parked "out of scope" Nothing))
                , OfWorkgraph (TaskMoved (refTo "t2") (Parked "not needed" Nothing))
                ]
                `shouldBe` offering ["state stop blocked \"all tasks parked\""]
        it "waits on the children while a task's dependencies run" $
            nextIn
                (t1 :| [plainTask "t2" ["t1"]])
                [OfWorkgraph (Spawned (childOf "c1" "t1"))]
                `shouldBe` AwaitChildren (TaskId "t1" :| [])
        it "spawns the next task once a spawn is recorded, never the same task twice" $
            map
                (nextIn (t1 :| [t2]))
                [ [OfWorkgraph (Spawning (refTo "t1"))]
                , [OfWorkgraph (Spawning (refTo "t1")), OfWorkgraph (Spawning (refTo "t2"))]
                ]
                `shouldBe` [ engineerFor "t2"
                           , AwaitChildren (TaskId "t1" :| [TaskId "t2"])
                           ]
        it
            "resumes the next child once a resume is recorded, never the same child twice"
            $ do
                let asks2 = Question (QId (runId "c2") 1) Design (oneLine "which queue?")
                    both =
                        fromChild
                            <> [ OfQuestion (RuledOn asks.qid ruling)
                               , OfWorkgraph (Spawned (childOf "c2" "t2"))
                               ]
                            <> asksUp "c2" asks2
                            <> [OfQuestion (RuledOn asks2.qid ruling)]
                map
                    (nextIn (t1 :| [t2]))
                    [ both <> [OfWorkgraph (Resumed (runId "c1") Nothing)]
                    , both
                        <> [ OfWorkgraph (Resumed (runId "c1") Nothing)
                           , OfWorkgraph (Resumed (runId "c2") Nothing)
                           ]
                    ]
                    `shouldBe` [ Resume (runId "c2") "with the answer to c2:1: confirmed"
                               , AwaitChildren (TaskId "t1" :| [TaskId "t2"])
                               ]
        it "sends a child lost at a restart again, and waits on it once resumed" $ do
            let lost = [OfWorkgraph (Spawned (childOf "c1" "t1")), OfEngine Restarted]
            map
                (nextIn (t1 :| []))
                [lost, lost <> [OfWorkgraph (Resumed (runId "c1") Nothing)]]
                `shouldBe` [ Resume (runId "c1") "lost at a restart: a fresh engineer with its spawn prompt"
                           , AwaitChildren (TaskId "t1" :| [])
                           ]
        it
            "sends a child whose agent is gone a fresh agent, saying why, and waits on it once resumed"
            $ do
                let spawned = [OfWorkgraph (Spawned (childOf "c1" "t1"))]
                map
                    (nextIn (t1 :| []))
                    [ spawned <> [OfWorkgraph (Gone (runId "c1") (HandoverBy User))]
                    , spawned
                        <> [OfWorkgraph (Gone (runId "c1") (Released (oneLine "its session closed")))]
                    , spawned
                        <> [ OfWorkgraph (Gone (runId "c1") (HandoverBy User))
                           , OfWorkgraph (Resumed (runId "c1") Nothing)
                           ]
                    ]
                    `shouldBe` [ Resume (runId "c1") "handed over (user): a fresh engineer with its spawn prompt"
                               , Resume
                                    (runId "c1")
                                    "released: its session closed: a fresh engineer with its spawn prompt"
                               , AwaitChildren (TaskId "t1" :| [])
                               ]
        it "spawns a task added mid-run" $
            nextIn
                (t1 :| [])
                [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                , OfWorkgraph (TaskAdded 1 (plainTask "fix" []))
                ]
                `shouldBe` engineerFor "fix"
        it "waits on CI no more once the child is resumed" $
            nextIn
                (t1 :| [])
                [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                , handedBack "c1" (Awaits Ci (oneLine "https://pr/1"))
                , OfWorkgraph (Resumed (runId "c1") Nothing)
                ]
                `shouldBe` AwaitChildren (TaskId "t1" :| [])
        it "triages a child's stop before a retry, and retries once it is asked" $ do
            let stop = Stop Blocked "no access"
                stopped = [OfWorkgraph (Spawned (childOf "c1" "t1")), handedBack "c1" (Ended stop)]
                triaged = Question (QId (runId "r7f2") 1) Stuck (oneLine "retry?")
            map
                (nextIn (t1 :| []))
                [ stopped
                , stopped
                    <> [ askedFrom "c1" triaged
                       , OfQuestion (RuledOn triaged.qid ruling)
                       ]
                ]
                `shouldBe` [ TriageStop (runId "c1") (Just (TaskId "t1")) stop
                           , engineerFor "t1"
                           ]
        it "offers no retry of a task once its second child stops" $ do
            let stop = Stop Blocked "no access"
                triaged = Question (QId (runId "r7f2") 1) Stuck (oneLine "retry?")
                twice =
                    [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                    , handedBack "c1" (Ended stop)
                    , askedFrom "c1" triaged
                    , OfQuestion (RuledOn triaged.qid ruling)
                    , OfWorkgraph (Spawned (childOf "c2" "t1"))
                    , handedBack "c2" (Ended stop)
                    ]
            nextIn (t1 :| []) twice
                `shouldBe` TriageStop (runId "c2") Nothing stop
            let again = Question (QId (runId "r7f2") 2) Stuck (oneLine "retry again?")
            nextIn (t1 :| []) (twice <> [askedFrom "c2" again])
                `shouldBe` Triage again ForwardsOnly
        it "waits on the user's answer to a stopped child's question before a retry" $ do
            let stuckOn = Question (QId (runId "r7f2") 1) Stuck (oneLine "retry?")
                forwarded =
                    [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                    , handedBack "c1" (Ended (Stop Blocked "no access"))
                    , askedFrom "c1" stuckOn
                    , OfQuestion (Forwarded stuckOn.qid TheUser)
                    ]
            map
                (nextIn (t1 :| []))
                [forwarded, forwarded <> [answeredHere stuckOn.qid (Chose "retry") TheUser]]
                `shouldBe` [ AwaitAnswer stuckOn
                           , engineerFor "t1"
                           ]
        it
            "waits on the merge loop at merge, and ends only once every task is merged or parked"
            $ do
                let inReview =
                        [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                        , childFinished "c1" "PR #1"
                        , OfWorkgraph (TaskMoved (refTo "t1") (InReview prUrl))
                        ]
                map
                    (nextIn (t1 :| []))
                    [inReview, inReview <> [OfWorkgraph (TaskMoved (refTo "t1") (Merged prUrl))]]
                    `shouldBe` [ AwaitMerge ((TaskId "t1", Just prUrl) :| [])
                               , offering ["state record merge.done <pr-url>", "state record merge.next_round"]
                               ]
        it
            "leaves the fan-out past a merged task's child once its agent is released, not lost or handed over"
            $ do
                let movedTo status =
                        [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                        , OfWorkgraph (TaskMoved (refTo "t1") status)
                        ]
                    merged = movedTo (Merged prUrl)
                    released = OfWorkgraph (Gone (runId "c1") (Released (oneLine "its work is merged")))
                map
                    (State.nodeName . (.at) . tenXAt (t1 :| []))
                    [ merged
                    , merged <> [OfEngine Restarted]
                    , merged <> [OfWorkgraph (Gone (runId "c1") (HandoverBy Context))]
                    , merged <> [released]
                    , movedTo (InReview prUrl) <> [released]
                    , merged <> [released, OfWorkgraph (Resumed (runId "c1") Nothing)]
                    ]
                    `shouldBe` map
                        StateName
                        ["engineers", "engineers", "engineers", "merge", "engineers", "engineers"]
        it
            "leaves the fan-out past a merged task's released child after a restart with a task open"
            $ do
                let merges engineer task =
                        [ OfWorkgraph (Spawned (childOf engineer task))
                        , OfWorkgraph (TaskMoved (refTo task) (Merged prUrl))
                        , OfWorkgraph (Gone (runId engineer) (Released (oneLine "its work is merged")))
                        ]
                State.nodeName
                    ( tenXAt
                        (t1 :| [t2])
                        (merges "c1" "t1" <> [OfEngine Restarted] <> merges "c2" "t2")
                    ).at
                    `shouldBe` StateName "merge"
        it
            "records and awaits the merge of a task ruled IMPORTANT, by its child or the run, like any other"
            $ do
                let byChild =
                        [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                        , handedBack "c1" (Finished (oneLine "PR #1") Important)
                        ]
                    byRun =
                        fromChild
                            <> [ OfQuestion (RuledOn asks.qid ruling {weight = Important})
                               , childFinished "c1" "PR #1"
                               ]
                map
                    (nextIn (t1 :| []))
                    [ byChild
                    , byRun
                    , byChild <> [OfWorkgraph (TaskMoved (refTo "t1") (InReview prUrl))]
                    ]
                    `shouldBe` [ offering ["state record task t1 review <url>"]
                               , offering ["state record task t1 review <url>"]
                               , AwaitMerge ((TaskId "t1", Just prUrl) :| [])
                               ]
        {- parallel's identity law as a run sees it: @parallel g f@ is @traverse f@,
        so its results come back in the items' order, whatever order the
        children hand back in.
        -}
        it
            "parallel_identity_gives_the_merge_the_prs_in_fork_order_whatever_order_the_engineers_hand_back_in"
            . hedgehog
            $ do
                n <- forAll (Gen.int (Range.linear 1 4))
                let indices = map (Text.pack . show) [1 .. n]
                    task i = "t" <> i
                    back i =
                        [ childFinished ("c" <> i) "PR"
                        , OfWorkgraph (TaskMoved (refTo (task i)) (InReview (Url ("pr" <> i))))
                        ]
                handBacks <- forAll (Gen.shuffle indices)
                nextIn
                    (NonEmpty.fromList [plainTask (task i) [] | i <- indices])
                    ( [OfWorkgraph (Spawned (childOf ("c" <> i) (task i))) | i <- indices]
                        <> foldMap back handBacks
                    )
                    === AwaitMerge
                        (NonEmpty.fromList [(TaskId (task i), Just (Url ("pr" <> i))) | i <- indices])
        it "spawns a task added at the merge" $ do
            let merged =
                    [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                    , childFinished "c1" "PR #1"
                    , OfWorkgraph (TaskMoved (refTo "t1") (Merged prUrl))
                    ]
            nextIn (t1 :| []) (merged <> [OfWorkgraph (TaskAdded 1 (plainTask "fix" []))])
                `shouldBe` engineerFor "fix"
        it "resumes a ruled child while the user holds another child's question" $ do
            let asks2 = Question (QId (runId "c2") 1) Security (oneLine "token in env?")
                forwarded =
                    fromChild
                        <> [ OfQuestion (RuledOn asks.qid ruling)
                           , OfWorkgraph (Spawned (childOf "c2" "t2"))
                           ]
                        <> asksUp "c2" asks2
                        <> [OfQuestion (Forwarded asks2.qid TheUser)]
            map
                (nextIn (t1 :| [t2]))
                [forwarded, forwarded <> [OfWorkgraph (Resumed (runId "c1") Nothing)]]
                `shouldBe` [Resume (runId "c1") "with the answer to c1:1: confirmed", AwaitAnswer asks2]
        it "records a finished task's PR when the child's READY named none" $
            map
                ( nextIn (t1 :| [t2])
                    . ([OfWorkgraph (Spawned (childOf "c1" "t1")), childFinished "c1" "done"] <>)
                )
                [[], [OfWorkgraph (TaskMoved (refTo "t1") (InReview prUrl))]]
                `shouldBe` [ offering ["state record task t1 review <url>"]
                           , engineerFor "t2"
                           ]
        it "states a child's question no more once it is answered" $
            taskLines (t1 :| []) (fromChild <> [OfQuestion (RuledOn asks.qid ruling)])
                `shouldBe` ["task t1: child c1 waits to resume, tries 1"]
        it "triages a child's question before anything else" $
            nextIn (t1 :| [t2]) fromChild
                `shouldBe` Triage asks RulesOrForwards
        it "resumes a child with the ruling on its question" $
            nextIn (t1 :| []) (fromChild <> [OfQuestion (RuledOn asks.qid ruling)])
                `shouldBe` Resume (runId "c1") "with the answer to c1:1: confirmed"
        it
            "resumes a child whose agent a restart lost as a fresh agent, with the answer"
            $ map
                (nextIn (t1 :| []))
                [ fromChild <> [OfEngine Restarted, OfQuestion (RuledOn asks.qid ruling)]
                , fromChild <> [OfQuestion (RuledOn asks.qid ruling), OfEngine Restarted]
                ]
                `shouldBe` replicate
                    2
                    ( Resume
                        (runId "c1")
                        "lost at a restart: a fresh engineer with its spawn prompt and the answer to c1:1: confirmed"
                    )
        it
            "resumes a child that asked, was resumed, then handed over as a fresh agent, with the answer"
            $ nextIn
                (t1 :| [])
                ( fromChild
                    <> [ OfQuestion (RuledOn asks.qid ruling)
                       , OfWorkgraph (Resumed (runId "c1") Nothing)
                       , OfWorkgraph (Gone (runId "c1") (HandoverBy Context))
                       ]
                )
                `shouldBe` Resume
                    (runId "c1")
                    "handed over (context): a fresh engineer with its spawn prompt and the answer to c1:1: confirmed"
        it "resumes by message a child that asked again after its fresh agent started" $ do
            let asks2 = Question (QId (runId "c1") 2) Design (oneLine "which queue?")
            nextIn
                (t1 :| [])
                ( fromChild
                    <> [ OfEngine Restarted
                       , OfQuestion (RuledOn asks.qid ruling)
                       , OfWorkgraph (Resumed (runId "c1") Nothing)
                       ]
                    <> asksUp "c1" asks2
                    <> [OfQuestion (RuledOn asks2.qid ruling)]
                )
                `shouldBe` Resume (runId "c1") "with the answer to c1:2: confirmed"
        it "resumes a child with the answer that came down for its question" $
            nextIn
                (t1 :| [])
                ( fromChild
                    <> [ OfQuestion (Forwarded asks.qid TheUser)
                       , answeredHere asks.qid (Chose "postgres") TheUser
                       ]
                )
                `shouldBe` Resume (runId "c1") "with the answer to c1:1: postgres"
        it "waits on the CI or merge a child handed back" $
            [ nextIn
                (t1 :| [])
                [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                , handedBack "c1" (Awaits on (oneLine "https://pr/1"))
                ]
            | on <- [Ci, Merge]
            ]
                `shouldBe` [AwaitOn (CiOn (PrsKnown (prUrl :| []))), AwaitOn (MergeOf "https://pr/1")]
        it "waits on CI with no PR known when the child handed up none" $
            nextIn
                (t1 :| [])
                [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                , handedBack "c1" (Awaits Ci (oneLine "the PR"))
                ]
                `shouldBe` AwaitOn (CiOn PrUnknown)
        it "waits on a finished task's CI, recording nothing" $ do
            let inCi =
                    [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                    , OfWorkgraph (TaskMoved (refTo "t1") (InCi prUrl))
                    , childFinished "c1" "PR #1"
                    ]
            (nextIn (t1 :| []) inCi, due noFacts (tenXAt (t1 :| []) inCi))
                `shouldBe` (AwaitOn (CiOn (PrsKnown (prUrl :| []))), Nothing)
        it "waits on the CI of every finished task's PR at once" $
            nextIn
                (t1 :| [t2])
                [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                , OfWorkgraph (Spawned (childOf "c2" "t2"))
                , OfWorkgraph (TaskMoved (refTo "t1") (InCi prUrl))
                , OfWorkgraph (TaskMoved (refTo "t2") (InCi (Url "https://pr/2")))
                , childFinished "c1" "PR #1"
                , childFinished "c2" "PR #2"
                ]
                `shouldBe` AwaitOn (CiOn (PrsKnown (prUrl :| [Url "https://pr/2"])))
        it "advises each other task's own action beside the most urgent, one per task" $ do
            let ruled = fromChild <> [OfQuestion (RuledOn asks.qid ruling)]
                advice = advise steps tenXGraph noFacts (tenXAt (t1 :| [t2, plainTask "t3" []]) ruled)
            (advice.action, advice.more)
                `shouldBe` ( Resume (runId "c1") "with the answer to c1:1: confirmed"
                           ,
                               [ engineerFor "t2"
                               , engineerFor "t3"
                               ]
                           )
        it "advises nothing beside a task's action when no other task has one" $
            (advise steps tenXGraph noFacts (tenXAt (t1 :| [plainTask "t2" ["t1"]]) [])).more
                `shouldBe` []
        it "states each task's child, PR and tries" $
            taskLines
                (t1 :| [t2])
                (fromChild <> [OfWorkgraph (TaskMoved (refTo "t1") (InCi prUrl))])
                `shouldBe` [ "task t1: child c1 asks c1:1, PR ci https://pr/1, tries 1"
                           , "task t2: not started, tries 0"
                           ]
        it "states a task's agent at work and its held wakes" $
            taskLines
                (t1 :| [])
                ( fromChild
                    <> [ OfQuestion (RuledOn asks.qid ruling)
                       , OfWorkgraph (Resumed (runId "c1") Nothing)
                       , OfWorkgraph (Held (refTo "t1") (Url "https://pr/1#c"))
                       ]
                )
                `shouldBe` ["task t1: child c1 running, agent at work, tries 1, held https://pr/1#c"]
        it "states a child lost at a restart" $
            taskLines
                (t1 :| [])
                [OfWorkgraph (Spawned (childOf "c1" "t1")), OfEngine Restarted]
                `shouldBe` ["task t1: child c1 lost at a restart, tries 1"]
        it
            "still_shows_a_parked_tasks_child_as_lost_past_the_fan_out_where_next_resumes_none"
            $ do
                let state =
                        tenXAt
                            (t1 :| [t2])
                            [ OfWorkgraph (Spawned (childOf "c1" "t1"))
                            , OfWorkgraph (TaskMoved (refTo "t1") (Parked "out of scope" Nothing))
                            , OfWorkgraph (TaskMoved (refTo "t2") (Parked "not needed" Nothing))
                            , OfWorkgraph (TaskMoved (refTo "t1") (InCi prUrl))
                            ]
                (State.nodeName state.at, shownLost state, resumedLost state)
                    `shouldBe` (StateName "merge", [runId "c1"], [])
        it
            "show_says_a_child_lost_at_a_restart_exactly_where_next_resumes_it_at_the_fan_out"
            . hedgehog
            $ do
                let tasks = t1 :| [t2]
                events <- forAll (genFanOutEvents tasks)
                let state = tenXAt tasks events
                    shown = shownLost state
                    atFanOut = State.nodeName state.at == StateName "engineers"
                cover 10 "a child lost at a restart" (atFanOut && not (null shown))
                when atFanOut $
                    Set.fromList shown === Set.fromList (resumedLost state)
        it
            "gone_keeps_tries_frees_its_task_and_resumes_a_fresh_agent_until_resumed"
            . hedgehog
            $ do
                -- The generator never names t3 nor c5: c5 is a live child that never
                -- handed back, at an unsettled task, whatever ran before it.
                let tasks = t1 :| [t2, plainTask "t3" []]
                    gone = runId "c5"
                    triesOf state =
                        [ Work.tries Task.kind fan task
                        | fan <- Map.elems state.fans
                        , task <- map (.id) (toList tasks)
                        ]
                    freshFor run' state =
                        [ why
                        | Resume resumed why <-
                            let advice = advise steps tenXGraph noFacts state in advice.action : advice.more
                        , resumed == run'
                        , "a fresh engineer" `Text.isInfixOf` why
                        ]
                events <-
                    (<> [OfWorkgraph (Spawned (childOf "c5" "t3"))])
                        <$> forAll (genFanOutEvents tasks)
                cause <- forAll genAgentGone
                before <- evalEither (tenXReplay tasks events)
                after <-
                    evalEither (tenXReplay tasks (events <> [OfWorkgraph (Gone gone cause)]))
                let standings =
                        [ (Set.member ref.task fan.atWork, Work.standing Task.kind fan c)
                        | fan <- Map.elems after.fans
                        , Just c <- [Work.lookupChild fan gone]
                        , Tasked ref <- [c.child.task]
                        ]
                triesOf after === triesOf before
                standings === [(False, Work.Orphaned)]
                assert (not (null (freshFor gone after)))
                resumed <-
                    evalEither
                        ( tenXReplay
                            tasks
                            (events <> [OfWorkgraph (Gone gone cause), OfWorkgraph (Resumed gone Nothing)])
                        )
                freshFor gone resumed === []

    describe "the reviewers' await" $ do
        let workerOf ops fuel events =
                take 4 (Text.words (deliver Map.empty state.start advice.action))
              where
                state = reviewersAt ops fuel events
                advice = advise steps reviewGraph noFacts state
            continues = Set.singleton Continuer
        it
            "resumes a reviewer's agent that handed over files unread, where the interface continues one"
            $ let state = reviewersAt continues Balanced handedOver
               in deliver
                    (Map.singleton ContinuerTool (ToolName "SendMessage"))
                    state.start
                    (advise steps reviewGraph noFacts state).action
                    `shouldBe` "RESUME a6 --reviewer house-rules@api with SendMessage - send it: Files still to read, the others read already: none. Read them on your bar's tool budget, counted afresh from this message. Report only findings not already in your first hand-back."
        it "spawns a successor, not a RESUME, once the resume's window passed" $
            let state = reviewersAt continues Balanced handedOver
                workerAt seconds =
                    take 4 . Text.words . deliver Map.empty state.start $
                        ( resumesLapsed
                            (addUTCTime (seconds + resumeWindow) handedBackAt)
                            (reviewersLog continues Balanced handedOver)
                            state
                            (advise steps reviewGraph noFacts state)
                        ).action
             in map workerAt [-1, 0]
                    `shouldBe` [["RESUME", "a6", "--reviewer", "house-rules@api"], reviewerSpawned]
        it "spawns a successor where the interface continues no agent" $
            workerOf Set.empty Balanced handedOver
                `shouldBe` reviewerSpawned
        it "spawns a successor once the kernel stopped waiting on the resumed agent" $
            workerOf
                continues
                Balanced
                ( handedOver
                    <> [continuation, OfReview (ReviewerMoved apiHouseRules ReviewerStopped)]
                )
                `shouldBe` reviewerSpawned
        it "spawns a successor where the resumed agent handed over again" $
            workerOf
                continues
                Balanced
                ( handedOver
                    <> [ continuation
                       , OfEngine (SpanBound (SpanId 9) (AgentId "a6"))
                       , handsOver (SpanId 9)
                       ]
                )
                `shouldBe` reviewerSpawned
        it "never resumes a reviewer's agent at Low, which leaves its files unread" $
            workerOf continues Low handedOver `shouldBe` reviewerSpawned
        it
            "has the lead wait with state await, not end its turn, while a resumed agent works"
            $ take 3 (workerOf continues Balanced (handedOver <> [continuation]))
                `shouldBe` ["RUN", "state", "await"]
        it "has the lead await, not resume again, once it sent the RESUME" $
            let state = reviewersAt continues Balanced handedOver
                advice = resumesSent (advise steps reviewGraph noFacts state)
             in map
                    (take 3 . Text.words . deliver Map.empty state.start)
                    (advice.action : advice.more)
                    `shouldBe` [["RUN", "state", "await"]]

    it
        "at the verifiers' await, tells how each group is briefed, and what to do for a missed hook"
        $ let verifying =
                replayedOn
                    (flowGraph PrReviewFlow)
                    ( logOf
                        ( OfEngine
                            ( Started
                                start {Event.flow = Reviews PrReview (ReviewsFrom (Branch "main"))}
                            )
                            :| [ fuelSet Balanced
                               , OfReview
                                    ( FindingRaised
                                        (Raise.At (ThisRound WholeDiff Nothing))
                                        (findingAt "1.blockers.1" (atLine (path "src/Api.hs") (Review.line 3)) Major)
                                    )
                               , OfReview
                                    (VerifierPlanted (VerifierGroup 1) (findingId "1.blockers.1" :| []))
                               , OfReview
                                    (VerifierPlanted (VerifierGroup 2) (findingId "1.blockers.2" :| []))
                               , OfReview
                                    ( FindingVerified
                                        (findingId "1.blockers.1")
                                        (Unproven (reason "no trace found"))
                                    )
                               , OfEngine (Overridden (StateName "verifiers") "the findings are kept")
                               ]
                        )
                    )
              advice = advise steps (flowGraph PrReviewFlow) noFacts verifying
           in (toList advice.at, advice.missed)
                `shouldBe` (
                               [ "at verifiers: 1 of 2 verifier groups done"
                               , "next: the await ends by itself once every verifier group is done"
                               , "spawn every verifier SPAWN names, as many per message as the harness allows; respawn one the harness refused for its cap in the next batch"
                               , "each call takes its own SPAWN line's background; wait for each: a background child dies when you hand back"
                               , "each verifier's prompt is the whole output of state brief verifier --verifier <id>, pasted as printed: the spawn hook refuses any other prompt"
                               , "its line Verifier: <id> names the group SPAWN names: its spawn and hand-back move that group"
                               ]
                           , Just
                                "if a hook missed: at its hand-back, if you recorded its spawn by hand or state next still counts it running, pipe it into state handback verifier --verifier 2, or echo FAILED \"<why>\" | state handback verifier --verifier 2 if it died with none"
                           )

    it "at the triage, tells how to settle a concern a hand-back left" $
        let atTriage =
                reviewersAt
                    Set.empty
                    Balanced
                    [ OfReview (ReviewerPlanted apiPlaced)
                    , OfReview (ReviewerMoved apiHouseRules ReviewerSent)
                    , OfReview
                        ( ReviewerMoved
                            apiHouseRules
                            ( ReviewerHandedBack
                                (Concerned ReadyWord (Concern ("the limiter resets" :| ["no coverage"])))
                                Nothing
                            )
                        )
                    , OfEngine (Overridden (StateName "triage") "the reviewers are done")
                    ]
         in drop 2 (toList (advise steps reviewGraph noFacts atTriage).at)
                `shouldBe` [ "no finding is left to decide"
                           , "settle each concern below: state concern raise <id> < \"<path>\" raises the findings its text holds, or --decide <id>=dropped:<drop-reason> drops it"
                           , "1.house-rules.c1 from house-rules@api:"
                           , "  the limiter resets"
                           , "  no coverage"
                           ]

    describe "awaitStep" $ do
        let stepAt seconds events =
                awaitStep
                    (addUTCTime (seconds + resumeWindow) handedBackAt)
                    (reviewersLog continues Balanced events)
                    (reviewersAt continues Balanced events)
            continues = Set.singleton Continuer
            running = handedOver <> [continuation]
        it "waits on a resume advised but not yet started until its window ends" $
            map (`stepAt` handedOver) [-1, 0]
                `shouldBe` [InWindow, Expired (apiHouseRules :| [])]
        it "waits on a resumed agent at work until its window ends" $
            map (`stepAt` running) [-1, 0]
                `shouldBe` [InWindow, Expired (apiHouseRules :| [])]
        it "has landed once the resumed agent handed back" $
            stepAt
                0
                ( running
                    <> [OfEngine (SpanBound (SpanId 9) (AgentId "a6")), handsOver (SpanId 9)]
                )
                `shouldBe` Landed
        it "has landed once the kernel stopped waiting on the resume" $
            stepAt 0 (running <> [OfReview (ReviewerMoved apiHouseRules ReviewerStopped)])
                `shouldBe` Landed
        it "awaits nothing where the interface continues no agent" $
            awaitStep
                (addUTCTime resumeWindow handedBackAt)
                (reviewersLog Set.empty Balanced handedOver)
                (reviewersAt Set.empty Balanced handedOver)
                `shouldBe` Landed

    describe "deliver" $ do
        it "never tells a lead under a parent run or a caller to notify the user"
            . hedgehog
            $ do
                from <- forAll genStart
                action <- forAll genAction
                assert
                    ( Ask.deliver from.principal == TheUser
                        || not ("notify the user" `Text.isInfixOf` deliver Map.empty from action)
                    )

        it "spawns in the background only where the interface can" $
            map
                ( \ops ->
                    deliver
                        Map.empty
                        start {interface = Set.fromList ops}
                        (Spawn (AgentRole "implementer") Nothing)
                )
                [[], [Background]]
                `shouldBe` ["SPAWN implementer background: no", "SPAWN implementer background: yes"]

        it
            "names the spawner tool the harness names in a strict run that has one, and only there"
            $ let review principal ops =
                    start
                        { flow = Reviews Review (ReviewsFrom (Branch "main"))
                        , principal
                        , interface = Set.fromList ops
                        }
               in [ deliver tool (review principal ops) (Spawn (AgentRole "researcher") Nothing)
                  | (tool, principal, ops) <-
                        [
                            ( spawnAgents
                            , ByUser OwnPr
                            , [Background, Spawner]
                            )
                        , (Map.empty, ByUser OwnPr, [Spawner])
                        ,
                            ( spawnAgents
                            , ByUser OwnPr
                            , [Background]
                            )
                        ,
                            ( spawnAgents
                            , ByCaller OwnPr
                            , [Background, Spawner]
                            )
                        ]
                  ]
                    `shouldBe` [ "SPAWN researcher by spawn_agents"
                               , "SPAWN researcher by your spawner tool"
                               , "SPAWN researcher background: yes"
                               , "SPAWN researcher background: yes"
                               ]

        it
            "triages a question before an older one that is parked or sent up"
            $ do
                let design n = Question (QId run n) Design (oneLine "which?")
                    asked n = OfQuestion (Asked (Asking (design n) (StateName "implement") Itself) mempty)
                    sentUp = OfQuestion (Forwarded (QId run 1) TheUser)
                    parked = OfQuestion (QuestionParked (QId run 1) (oneLine "later"))
                map
                    (\since -> next nothingRead (runAt ([asked 1, sentUp] <> since <> [asked 2])))
                    [[], [parked]]
                    `shouldBe` replicate 2 (Triage (design 2) ForwardsOnly)

        it
            "names a basis in the triage line of a Security question, and an event only where the plan settles it"
            $ map
                ( \(kind, how) ->
                    deliver Map.empty start (Triage (Question which.qid kind which.text) how)
                )
                [ (Design, RulesOrForwards)
                , (Design, RulesSettledOrForwards)
                , (Security, RulesOrForwards)
                ]
                `shouldBe` [ "RUN state rule r7f2:1 --answer <answer> --why <why> --cost <cost> | state forward r7f2:1 - Design r7f2:1: which store?"
                           , "RUN state rule r7f2:1 --answer <answer> --why <why> --cost <cost> --basis <event-id> | state forward r7f2:1 - Design r7f2:1: which store?"
                           , "RUN state rule r7f2:1 --answer <answer> --why <why> --cost <cost> --basis <event-id>|obvious:<why> | state forward r7f2:1 - Security r7f2:1: which store?"
                           ]

        it "offers a question in triage exactly the moves the run's log takes"
            . hedgehog
            $ do
                flow <- forAll Gen.enumBounded
                kind <- forAll Gen.enumBounded
                from <- forAll (Gen.element [Itself, Subagent (AgentRole "skeptic")])
                -- Under a parent run twice as often: only there does a plan settle a question.
                principal <-
                    forAll . Gen.element $
                        [start.principal, ByCaller OwnPr, child.principal, child.principal]
                basis <-
                    forAll . Gen.element $
                        [ Nothing
                        , Just (Obvious (oneLine "read"))
                        , Just (AnsweredBy (Numbered run 1))
                        , Just (AnsweredBy (Numbered run 0))
                        ]
                let asked = Question (QId run 1) kind (oneLine "which?")
                    began = start {Event.flow = Leads flow, principal}
                    logged events =
                        replay
                            (flowGraph (ledFlow flow))
                            ( logOf
                                ( OfEngine (Started began)
                                    :| OfQuestion (Asked (Asking asked (StateName "gather") from) mempty)
                                    : events
                                )
                            )
                line <- deliver Map.empty began . next nothingRead <$> evalEither (logged [])
                let offered command = command `Text.isInfixOf` line
                    taken = isRight . logged . pure
                    settledOnly = offered "--basis <event-id>" && not (offered "obvious:")
                    -- Line 1 asks the question, so it settles nothing. Line 0 is any other.
                    asOffered = case basis of
                        Nothing -> not (offered "--basis")
                        Just (Obvious _) -> not settledOnly
                        Just (AnsweredBy event) -> event /= Numbered run 1 || not settledOnly
                cover 10 "ruled only" (offered "state rule" && not (offered "state forward"))
                cover
                    10
                    "forwarded only"
                    (offered "state forward" && not (offered "state rule"))
                cover 5 "ruled on a settling event" settledOnly
                (offered "state rule" && asOffered, offered "state forward")
                    === ( taken (OfQuestion (RuledOn asked.qid ruling {basis}))
                        , taken (OfQuestion (Forwarded asked.qid (Ask.deliver began.principal)))
                        )

        it "asks the user a forwarded question, or hands it back to a parent run" $
            [deliver Map.empty from (AwaitAnswer which) | from <- [start, child]]
                `shouldBe` [ "ASK Design r7f2:1: which store? - " <> asText
                           , "HANDBACK NEEDS_DECISION Design r7f2:1: which store?"
                           ]

        it "names the task an engineer is spawned for" $
            deliver
                Map.empty
                start {interface = Set.fromList [Background]}
                (engineerFor "t1")
                `shouldBe` "SPAWN engineer --task t1 background: yes"

        it "resumes a child, or waits on the children" $
            map
                (deliver Map.empty awaiting)
                [ Resume (runId "c1") "with the answer to c1:1: postgres"
                , AwaitChildren (TaskId "t1" :| [TaskId "t2"])
                , AwaitMerge ((TaskId "t1", Just prUrl) :| [])
                ]
                `shouldBe` [ "RESUME c1 with the answer to c1:1: postgres" <> resumeTail "c1"
                           , "AWAIT children: tasks t1 t2 - end your turn; each hand-back wakes you"
                           , "AWAIT merge tasks t1 - run your skill's merge loop"
                           ]

        it
            "hands the merges it awaits up by their PRs where the interface cannot wait, a task with none by its id"
            $ deliver
                Map.empty
                child
                (AwaitMerge ((TaskId "t1", Just prUrl) :| [(TaskId "t2", Nothing)]))
                `shouldBe` "HANDBACK AWAIT merge https://pr/1 t2"

        it
            "puts a child's stop to triage as a retry of its task while one is left, else as a question from the child"
            $ [ deliver
                    Map.empty
                    start
                    (TriageStop (runId "c1") task (Stop Blocked "no access"))
              | task <- [Just (TaskId "t1"), Nothing]
              ]
                `shouldBe` [ "RUN state retry t1 --why <why> | state retry t1 --reopen --why <why> | state ask --kind <kind> --from c1 <question> - triage: BLOCKED no access"
                           , "RUN state ask --kind <kind> --from c1 <question> - triage: BLOCKED no access"
                           ]

        it "waits on CI or a merge itself only where the interface can" $
            [ deliver Map.empty from (AwaitOn awaited)
            | awaited <- [CiOn (PrsKnown (prUrl :| [])), MergeOf "u"]
            , from <- [awaiting, start]
            ]
                `shouldBe` [ "AWAIT ci https://pr/1 - run `pr-ci-wait https://pr/1` as a background shell task; its last line names the outcome"
                           , "HANDBACK AWAIT ci https://pr/1"
                           , "AWAIT merge u - run your skill's merge loop"
                           , "HANDBACK AWAIT merge u"
                           ]

        it "names one CI wait per PR it waits on" $
            deliver
                Map.empty
                awaiting
                (AwaitOn (CiOn (PrsKnown (prUrl :| [Url "https://pr/2"]))))
                `shouldBe` "AWAIT ci https://pr/1 https://pr/2 - run `pr-ci-wait https://pr/1`, `pr-ci-wait https://pr/2` as background shell tasks, one each; each last line names its PR's outcome"

        it "names no CI wait command while the PR is unknown" $
            [ deliver Map.empty from (AwaitOn (CiOn PrUnknown))
            | from <- [awaiting, start]
            ]
                `shouldBe` [ "AWAIT ci the PR - wait for CI as your instructions say, then record its result"
                           , "HANDBACK AWAIT ci the PR"
                           ]

        it "delivers the other tasks' actions under the first, never under a hand-back" $ do
            let beside first = (bareAdvice "" first) {more = [engineerFor "t2"]}
            [ deliverMore Map.empty from (beside first)
              | (from, first) <-
                    [ (start, AwaitAnswer which)
                    , (child, AwaitAnswer which)
                    , (child, Resume (runId "c1") "go")
                    ]
              ]
                `shouldBe` [ ["SPAWN engineer --task t2 background: no"]
                           , []
                           , ["SPAWN engineer --task t2 background: no"]
                           ]

        it
            "notifies at ready only where the interface can, so a child run leaves it to its parent"
            $ do
                let ready = advise steps g noFacts atReady
                map (`deliverPrompt` ready) [start {interface = Set.singleton Notify}, child]
                    `shouldBe` [ready.prompt <> " Then notify.", ready.prompt]
        it "ends as DONE for the user, READY for a parent run" $
            [ deliver Map.empty from (Done (OutputEnd (Just (Url "https://pr/1"))))
            | from <- [start, child]
            ]
                `shouldBe` ["DONE https://pr/1", "HANDBACK READY https://pr/1"]

        it "prints the title's command under DONE, never under HANDBACK READY" $
            [ "title the run: state record title \"<words>\""
                `elem` explained Map.empty from ended
            | let ended =
                    (advise steps g noFacts atReady)
                        { action = Done (OutputEnd (Just (Url "https://pr/1")))
                        }
            , from <- [start, child]
            ]
                `shouldBe` [True, False]

        it "stops for the user, or hands the stop back to a parent run" $
            [ deliver Map.empty from (Stopped (Stop (Gave OutOfRounds) "review"))
            | from <- [start, child]
            ]
                `shouldBe` [ "STOP rounds review - the run is over: say why in one line"
                           , "HANDBACK BLOCKED out of rounds: review"
                           ]

    describe "heldBy" $ do
        let fixer = [fixerAtWork]
            finished =
                ( bareAdvice
                    "at the end: the flow is done"
                    (Done (OutputEnd (Just (Url "https://pr/1"))))
                )
                    { leads = [commandOption "state record x" ""]
                    , facts = ["fuel: balanced"]
                    }
        it
            "holds a hand-back to a parent while a worker is at work, naming it in house format"
            $ heldBy child fixer finished
                `shouldBe` finished
                    { action = AwaitWorker fixerAtWork
                    , leads = []
                    , facts =
                        [ "state handback: fixer (spawned at event 7) is still at work - its hand-back is not recorded"
                        , "fix: wait for it, or state handback fixer for its report, or state void 7 \"<why>\" for a lost one"
                        , "fuel: balanced"
                        ]
                    }
        it
            "lets the hand-back go with no worker at work, and holds a line that hands nothing back"
            $ [ heldBy child [] finished
              , heldBy start fixer finished
              , heldBy child fixer finished {action = Spawn (AgentRole "fixer") Nothing}
              ]
                `shouldBe` [finished, finished, finished {action = Spawn (AgentRole "fixer") Nothing}]
        it "awaits the worker by its role and the event that spawned it" $
            deliver
                Map.empty
                child
                (AwaitWorker fixerAtWork)
                `shouldBe` "AWAIT worker fixer (spawned at event 7) - end your turn; its hand-back wakes you"

    describe "drained" $ do
        let question = Question (QId run 3) Design (oneLine "which store?")
            fixer = AwaitWorker fixerAtWork
            taskless = Map.empty
            advised = bareAdvice "at plan"
            after handing workers action =
                (\advice -> (advice.action, advice.more))
                    ( drained
                        Relay.EndsByHand
                        handing
                        Relay.OwesNone
                        workers
                        taskless
                        (advised action)
                    )
            runs command means = Run (commandOption command means :| [])
            handover =
                runs
                    Relay.handoverCommand
                    "no agent is at work: hand the run over to a fresh session"
            ended = uncurry runs (Relay.endingCommand Relay.EndsByHand)
            left =
                [ Ask Design "which store?"
                , Triage question RulesOnly
                , AwaitAnswer question
                , OnHold question (oneLine "above")
                , AwaitOn (CiOn PrUnknown)
                , TriageStop (runId "c1") Nothing (Stop Blocked "no access")
                , TriageHandback (AgentRole "fixer") (oneLine "BLOCKED no access")
                , AwaitMerge ((TaskId "t1", Nothing) :| [])
                , Spawn (AgentRole "researcher") Nothing
                , runs "state record plan.done" "on"
                ]
            starting =
                [ Spawn (AgentRole "fixer") Nothing
                , Resume (runId "c1") "go on"
                , ResumeReviewer (AgentId "a1") apiHouseRules Set.empty
                , Run (spawnChildOption TenXFlow EngineerFlow :| [])
                ]
            waits =
                [ fixer
                , AwaitChildren (TaskId "t1" :| [])
                , Run (Option "state handback" "pipe it" PipesHandback :| [])
                ]
            over = [Stopped (Stop (Gave Blocked) "no access"), Done (OutputEnd Nothing)]
        it "hands over before what a successor can take, with no agent at work" $
            map (after Relay.Drains []) left
                `shouldBe` [(handover, [action]) | action <- left]
        it "holds back what starts new work, and hands over" $
            map (after Relay.Drains []) starting
                `shouldBe` replicate 4 (handover, [])
        it "lets an agent at work, a hand-back to pipe in or the run's end come first" $
            map (after Relay.Drains []) (waits <> over)
                `shouldBe` [(action, []) | action <- waits <> over]
        it "waits on a worker at work where it holds back what comes next" $
            [ after handing [fixerAtWork] action
            | handing <- [Relay.Drains, Relay.HandedOn]
            , action <- starting
            ]
                `shouldBe` replicate 8 (fixer, [])
        it "leaves all but the run's end to the successor once handed over" $
            map (after Relay.HandedOn []) (left <> starting <> waits <> over)
                `shouldBe` replicate 17 (ended, [])
                    <> [(action, []) | action <- over]

    it
        "tells the lead at the slices' await to spawn every ready slice in as few messages as the harness allows"
        $ explainedAt atImplement
            `shouldSatisfy` any
                ( "spawn every slice SPAWN names, as many per message as the harness allows"
                    `Text.isPrefixOf`
                )

    describe "ownAsk" $ do
        it "forwards a Design question to the user before the plan is confirmed" $
            byRow atConfirm Design (oneLine "which store?")
                `shouldBe` askedUp which confirmStep askUser TheUser

        it
            "leaves a Design question bound for the user to the run once its plan is confirmed"
            $ byRow atImplement Design (oneLine "which store?")
                `shouldBe` ( which
                           , [OfQuestion (Asked (Asking which slicesAwait Itself) mempty)]
                           , "ANSWER yourself"
                           )

        it "hands a Design question back to a parent run" $
            byRow
                (runUnder child (past 18))
                Design
                (oneLine "which store?")
                `shouldBe` askedUp
                    which
                    slicesAwait
                    "HANDBACK NEEDS_DECISION Design r7f2:1: which store?"
                    (ParentRun parent)

        it "forwards the Confirm to whoever started the run, at every Fuel" $
            [ line
            | fuel <- [minBound .. maxBound]
            , from <- [start, child]
            , let (_, _, line) =
                    byRow
                        (runUnder from (knobs fuel <> take 14 happyPath))
                        Confirm
                        (oneLine "the plan holds?")
            ]
                `shouldBe` concat
                    (replicate 3 [askUser, "HANDBACK NEEDS_DECISION Confirm r7f2:1: the plan holds?"])

        it "leaves a Pick question to the run itself" $
            byRow atImplement Pick (oneLine "which rows?")
                `shouldBe` ( whichRows
                           ,
                               [ OfQuestion
                                    ( Asked
                                        (Asking whichRows slicesAwait Itself)
                                        mempty
                                    )
                               ]
                           , "ANSWER yourself"
                           )

        it
            "sends a question its row answers to the user at once, asked and forwarded: up to a parent from a child"
            $ [ ownAsk state (QId state.run 1) ToUser Pick (oneLine "which rows?") mempty
              | state <- [atConfirm, runUnder child (past 18)]
              ]
                `shouldBe` [ Right (askedUp whichRows confirmStep askUser TheUser)
                           , Right
                                ( askedUp
                                    whichRows
                                    slicesAwait
                                    "HANDBACK NEEDS_DECISION Pick r7f2:1: which rows?"
                                    (ParentRun parent)
                                )
                           ]

        it "leaves a question put to the user to the run once its plan is confirmed" $
            fmap
                (\(_, events, line) -> (events, line))
                (ownAsk atImplement (QId run 1) ToUser Pick (oneLine "which rows?") mempty)
                `shouldBe` Right
                    (
                        [ OfQuestion
                            ( Asked
                                (Asking whichRows slicesAwait Itself)
                                mempty
                            )
                        ]
                    , "ANSWER yourself"
                    )

        it "refuses to send the user a question the run's row must answer itself" $
            ownAsk atImplement (QId run 1) ToUser Fact (oneLine "which file?") mempty
                `shouldBe` Left (MustAnswer (QId run 1) Lead Fact)
  where
    -- The user reads the question as the turn's last text, so no tool call may follow it;
    -- the line names how to record the answer, under the question's id.
    asText =
        "notify the user, then write the question as your final text, with no tool call after it; then state answer r7f2:1 <answer>"
    askUser = "ASK user: " <> asText
    noFacts = nothingRead
    withPr = noFacts {pr = Just (prOf IsDraft)}
    prOf = PullRequest draftPr (Sha (Text.replicate 40 "a"))
    prUrl = Url "https://pr/1"
    draftPr = DraftPr prUrl (Branch "main") (Branch "b")
    userRound = start {principal = ByUser (RoundOn prUrl)}
    parent = runId "p1"
    child =
        start
            { principal =
                ByRole (Parent parent (InFan (Tasked (TaskId "t1")))) OwnPr ChildConfirms
            , interface = Set.empty
            }
    which = Question (QId run 1) Design (oneLine "which store?")
    whichRows = Question (QId run 1) Pick (oneLine "which rows?")
    ruling =
        Proposal
            (oneLine "confirmed")
            (oneLine "the plan holds")
            (oneLine "none")
            Nothing
            Routine
    slicesAwait = StateName "implementers"
    confirmStep = StateName "confirm"
    atImplement = runAt (past 18)
    atConfirm = runAt (past 14)
    fewer = corrected "fewer files, one module"
    shownFewer = "Re-plan for: fewer files, one module"
    replanned = replanned' g
    replanned' graph = filter ("Re-plan for: " `Text.isPrefixOf`) . factLines graph noFacts
    spentOf meter state =
        [ line | line <- factLines g noFacts state, (meter <> ": ") `Text.isPrefixOf` line
        ]
    atRefactor = runAt (past 21)
    atLowRefactor = runAt (knobs Low <> take 21 happyPath)
    -- This many question rounds on the presented plan, each back through present.
    questioned n = concat (replicate n [stepTook ConfirmQuestions, stepTook PresentDone])
    -- As init starts a 10x: at Max, given.
    tenXStarted =
        replayedOn tenXGraph . logOf $
            OfEngine (Started start {Event.flow = Leads TenX}) :| [fuelSet Max]
    gathering = StateName "gather"
    -- A researcher spawned, its span started: open in the ledger until it ends.
    researched =
        spawnedIn "gather"
            <> [ OfEngine
                    ( SpanStarted
                        ( SpanStart
                            (AgentRole "researcher")
                            (AgentRole "researcher")
                            (Harness "claude-code")
                            "research"
                            Nothing
                            Nothing
                            Nothing
                            NoRepo
                            Fresh
                        )
                    )
               ]
    pickResearch = took "gather" "research"
    -- Each put to the user at the interview and answered, then back at the gather's pick.
    questions n =
        took "gather" "interview"
            : foldMap (`answeredYes` StateName "interview") asked
                <> [stepTook InterviewAsked]
      where
        asked = [Question (QId run i) Design (oneLine "a question") | i <- [1 .. n]]
    goOn = Question (QId run 100) Stuck (oneLine "go on?")
    -- The run's question at this step, put to the user, who said yes.
    answeredYes question step =
        [ OfQuestion (Asked (Asking question step Itself) mempty)
        , OfQuestion (Forwarded question.qid TheUser)
        , answeredHere question.qid (Chose "yes") TheUser
        ]
    -- What @state next@ explains at the gather's pick.
    gatherPick =
        [ "at gather: a branch you pick"
        , "next: take one option below, then state next"
        , "options:"
        , "  state record gather.enough - on to gather/researchers"
        , "  state record gather.interview - on to interview"
        , "  state record gather.research - on to gather/research, which spawns a researcher in the foreground"
        ]
    choosing =
        offering
            [ "state record gather.enough"
            , "state record gather.interview"
            , "state record gather.research"
            ]
    atReady = runAt (past 28)
    -- One review round with a row, fixed, and the next round's rows.
    looped = picked ["A"] : fixed
    atPick fuel rest =
        runAt (knobs fuel <> take 23 happyPath <> [stepTook (ReviewRows sha)] <> rest)
    picked rows = stepTook (PickLoop (Picks (Set.fromList (map Label rows)) Map.empty))
    fixDone = stepTook (FixDone commit)
    fixed = [fixDone, stepTook (ReReviewRows sha)]
    -- Two review rounds picking these rows, at fix in the second.
    stuckRounds one two = [picked one] <> fixed <> [picked two]
    -- Past its plan's confirm, the run rules on its own Stuck question.
    ruledStuck answer =
        [ OfQuestion (Asked (Asking goOn (StateName "fix") Itself) mempty)
        , OfQuestion
            ( RuledOn
                goOn.qid
                (Proposal (oneLine answer) (oneLine "why") (oneLine "cost") Nothing Routine)
            )
        ]
    -- A question of the run's own sent up: asked, then forwarded at once.
    askedUp question step line above =
        ( question
        ,
            [ OfQuestion (Asked (Asking question step Itself) mempty)
            , OfQuestion (Forwarded question.qid above)
            ]
        , line
        )
    -- The start of a lead whose interface can wait.
    awaiting = start {interface = Set.singleton Await}
    -- The harness's spawner tool, named.
    spawnAgents = Map.singleton SpawnerTool (ToolName "spawn_agents")
    fixerAtWork = Worker (AgentRole "fixer") (AgentRole "fixer") 7 OnNoNode

{- | The advice of a run of this flow without and with these hand-backs, logged
together somewhere before its last event: none is taken once a run is over.
-}
withHandbacks ::
    Steps ->
    RunFlow ->
    PropertyT IO (Advice, Advice, NonEmpty (AgentRole, OneLine))
withHandbacks steps flow = do
    events <- forAll (genAcceptedOn [] graph)
    at <- forAll (Gen.int (Range.linear 0 (max 0 (length events - 1))))
    handbacks <-
        forAll . Gen.nonEmpty (Range.linear 1 3) $
            (,) . AgentRole <$> genText <*> genOneLine
    let (before, after) = splitAt at events
        heard = [OfEngine (WorkerHandedBack role line) | (role, line) <- toList handbacks]
        advised =
            advise steps graph nothingRead
                . replayedOn graph
                . logOf
                . (OfEngine (Started start {Event.flow = flow}) :|)
    pure (advised events, advised (before <> heard <> after), handbacks)
  where
    graph = flowGraph (runFlowName flow)

-- | The run's own question as its row sends it, which no row refuses.
byRow :: RunState -> Kind -> OneLine -> (Question, [Event], Text)
byRow state kind text =
    either (error . show) id (ownAsk state (QId state.run 1) ByRow kind text mempty)

knobs :: Fuel -> [Event]
knobs fuel = [fuelSet fuel]

-- | A Balanced engineer run past this many events of 'happyPath'.
past :: Int -> [Event]
past n = knobs Balanced <> take n happyPath

-- | 'past' up to the wait on CI, its draft PR logged with this base.
atCiDraftedInto :: Branch -> [Event]
atCiDraftedInto base =
    past 15
        <> [stepTook (DraftDone (DraftPr (Url "u") base (Branch "b")))]
        <> drop 16 (take 27 happyPath)

-- | A pick's or a skip's outcome taken: this way out of this step.
took :: Text -> Text -> Event
took step way = Took mempty (pickOf step way)

-- | The spawn of an engineer for this task.
engineerFor :: Text -> Action
engineerFor task = Spawn (AgentRole "engineer") (Just (ForTask (TaskId task)))

handedBack :: Text -> Said -> Event
handedBack child = OfWorkgraph . HandedBack (runId child) Nothing

-- | The child finished as Routine, its line saying this.
childFinished :: Text -> Text -> Event
childFinished child line = handedBack child (Finished (oneLine line) Routine)

-- | The question asked at the fan-out in this child's name.
askedFrom :: Text -> Question -> Event
askedFrom child question =
    OfQuestion
        (Asked (Asking question (StateName "engineers") (ChildRun (runId child))) mempty)

-- | The child hands its question up, and the run asks it.
asksUp :: Text -> Question -> [Event]
asksUp child question = [handedBack child (AsksUp question.qid), askedFrom child question]

-- | An advice of this action where the run is so, its other fields empty.
bareAdvice :: Text -> Action -> Advice
bareAdvice where' action = Advice action [] (where' :| []) Nothing [] [] "" False []

-- | An architect run of these events.
architectOf :: [Event] -> RunState
architectOf events =
    replayedOn architectGraph . logOf $
        OfEngine (Started start {Event.flow = Leads Architect}) :| events

-- | The notes file an architect run of 'start' names at its end.
architectNotes :: FilePath
architectNotes = "notes/notes.md"

-- | Whether the commands a 'Run' offers hold.
offers :: ([Text] -> Bool) -> Action -> Bool
offers holds = \case
    Run options -> holds (map (.command) (toList options))
    _ -> False

-- | A 'Run' of these commands, each meaning left to the specs that pin it.
offering :: [Text] -> Action
offering = Run . fmap (`commandOption` "") . NonEmpty.fromList

-- | The action with each option's meaning and spawn dropped: most specs pin only the commands.
commandsOnly :: Action -> Action
commandsOnly = \case
    Run options -> Run (fmap (\option -> commandOption option.command "") options)
    other -> other

genFacts :: Gen Facts
genFacts =
    Facts
        <$> Gen.maybe (Gen.integral (Range.linear 0 300))
        <*> Gen.maybe genPullRequest
        <*> pure []
        <*> pure []
        <*> pure Nothing

{- | A fan-out's run over these tasks: children spawned, restarts, resumes,
hand-backs and task moves on few ids, keeping those the fold accepts.
-}
genFanOutEvents :: NonEmpty Task -> Gen [Event]
genFanOutEvents tasks = do
    drawn <- Gen.list (Range.linear 0 30) event
    pure (foldl accepted [] drawn)
  where
    child = Gen.element ["c1", "c2", "c3", "c4"]
    task = Gen.element ["t1", "t2"]
    event =
        Gen.choice
            [ OfWorkgraph . Spawned <$> (childOf <$> child <*> task)
            , pure (OfEngine Restarted)
            , OfWorkgraph <$> (Resumed . runId <$> child <*> pure Nothing)
            , OfWorkgraph
                <$> ( HandedBack . runId
                        <$> child
                        <*> pure Nothing
                        <*> genSaid
                    )
            , OfWorkgraph <$> (TaskMoved . refTo <$> task <*> genTaskState)
            ]
    accepted kept e = either (const kept) (const (kept <> [e])) (tenXReplay tasks (kept <> [e]))

genPullRequest :: Gen PullRequest
genPullRequest = genPullRequestInto . snd =<< genBase

genPullRequestInto :: Branch -> Gen PullRequest
genPullRequestInto base =
    PullRequest . (\url -> DraftPr (Url url) base (Branch "b"))
        <$> genText
        <*> genSha
        <*> Gen.element [IsDraft, IsReady, IsMerged, IsClosed]

-- | The PR GitHub shows, and what it goes into.
genShown :: Gen ((Into, Branch), PullRequest)
genShown = do
    base <- genBase
    (base,) <$> genPullRequestInto (snd base)

-- | What a PR goes into.
data Into = AnEpic | NearMiss | Main
    deriving stock (Eq, Show)

-- | A PR's base branch, an epic's twice as often: its name follows either prefix.
genBase :: Gen (Into, Branch)
genBase =
    Gen.frequency
        [
            ( 2
            , (AnEpic,) . Branch
                <$> ((<>) <$> genEpicPrefix <*> (epicNameText <$> genEpicName))
            )
        , (1, (NearMiss,) . Branch . snd <$> genNearMiss)
        , (1, pure (Main, Branch "main"))
        ]

-- | The second principal with the first's task shape.
shapedAs :: Principal -> Principal -> Principal
shapedAs like = \case
    ByRole parent _ plan -> ByRole parent shape plan
    ByUser _ -> ByUser shape
    ByCaller _ -> ByCaller shape
  where
    shape = case like of
        ByRole _ s _ -> s
        ByUser s -> s
        ByCaller s -> s

-- | The principal with the plan left to its run: a plan its parent decided is advice of its own.
confirming :: Principal -> Principal
confirming = \case
    ByRole parent shape _ -> ByRole parent shape ChildConfirms
    ByUser shape -> ByUser shape
    ByCaller shape -> ByCaller shape

{- | A review run of a branch at this Fuel, its interface these ops, after
its plan and these events: at its reviewers' await while one is unsettled.
-}
reviewersAt :: Set.Set Op -> Fuel -> [Event] -> RunState
reviewersAt ops fuel events =
    replayedOn reviewGraph (reviewersLog ops fuel events)

-- | The log 'reviewersAt' replays: its line at seq n logged n seconds after the first.
reviewersLog :: Set.Set Op -> Fuel -> [Event] -> NonEmpty Envelope
reviewersLog ops fuel events =
    logOf
        ( OfEngine
            ( Started
                start
                    { Event.flow = Reviews Review (ReviewsFrom (Branch "main"))
                    , interface = ops
                    }
            )
            :| [ fuelSet fuel
               , OfEngine (Overridden (StateName "review_plan") "the sources are gathered")
               ]
            <> events
        )

-- | When 'handedOver''s span 6 handed over: its line is seq 8 of 'reviewersLog'.
handedBackAt :: UTCTime
handedBackAt = (NonEmpty.last (reviewersLog Set.empty Balanced handedOver)).ts

-- | The house-rules lane on shard api, which reads src/Api.hs and src/Ui.hs.
apiHouseRules :: Slot
apiHouseRules = placedSlot apiPlaced

apiPlaced :: Placed
apiPlaced = Placed (Locked HouseRules) (Slot.Planned (shardId "api"))

{- | The house-rules lane planted on shard api, the plan done, then the lane
sent as span 6, bound to agent a6, which handed over with its files unread.
-}
handedOver :: [Event]
handedOver =
    [ OfReview (ReviewerPlanted apiPlaced)
    , OfReview
        ( ShardPlanned
            ( Shard
                (shardId "api")
                (titled "the API")
                (titled "its handlers change together")
                (path "src/Api.hs" :| [path "src/Ui.hs"])
                []
                []
                Whole
            )
        )
    , stepTook (ReviewPlanDone (Tiered Code Seed.noFacts) [])
    , reviewerSpan Fresh
    , OfEngine (SpanBound (SpanId 6) (AgentId "a6"))
    , handsOver (SpanId 6)
    ]

-- | Span 6's agent resumed, as span 9.
continuation :: Event
continuation = reviewerSpan (Continues (SpanId 6))

-- | A span of the house-rules lane on shard api.
reviewerSpan :: SpanOrigin -> Event
reviewerSpan origin =
    OfEngine
        ( SpanStarted
            ( SpanStart
                (AgentRole "house-rules-reviewer")
                (AgentRole "reviewer")
                (Harness "claude-code")
                "Review it.\nReviewer: house-rules@api\n"
                Nothing
                Nothing
                Nothing
                NoRepo
                origin
            )
        )

-- | This span handed over: its AWAIT.
handsOver :: SpanId -> Event
handsOver span' =
    OfEngine
        ( SpanEnded
            span'
            (WithHandback (Told AwaitWord) "AWAIT files left")
            unreported
            Nothing
        )

-- | The fresh spawn of the house-rules lane on shard api, its first words.
reviewerSpawned :: [Text]
reviewerSpawned = ["SPAWN", "house-rules-reviewer", "--reviewer", "house-rules@api"]

-- | A run's flow that names no PR: a lead, or a review of a base branch.
genFlowNamingNoPr :: Gen RunFlow
genFlowNamingNoPr = Gen.filter namesNoPr genRunFlow
  where
    namesNoPr = \case
        Leads _ -> True
        Reviews _ (ReviewsPr _) -> False
        Reviews _ (ReviewsFrom _) -> True
