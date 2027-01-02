module App.CommandSpec (spec) where

import App.Command (
    Command (..),
    InitArgs (..),
    Origin (..),
    RunCommand (..),
    anyEvent,
    argvText,
    explain,
    failureText,
    help,
    openQid,
    parseCommand,
    parseHook,
    unknownEvent,
 )
import App.Command qualified as Command
import App.Record (Recordable (..), Recording (..), recordables, usageOf)
import App.Render (fuelRoleName, fuelRoles)
import App.ShowTarget (ShowTarget (LineOf))
import App.Testlib.World (saysAll)
import Control.Monad ((>=>))
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Either (fromLeft, fromRight, isRight)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Engine.Graph.Flow (scopePath, unqualify)
import Engine.Graph.Graph (Cap (..), Node (..), OpenGraph (..), Place (..))
import Engine.Graph.Meter (someMeterName)
import Engine.Graph.Path (unrecorded)
import Engine.Graph.Step (SomeStep (..), eventText)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Stop (..), StopReason (..))
import Engine.Run.Stored.Decision (DecidedBy (Lead), Decision (Decision))
import Engine.Run.Stored.Event (EngineEvent (..))
import Engine.Run.Stored.Principal (ChildTask (..), Link (..), Parent (..))
import Engine.Run.Stored.Span (HandoverReason (..))
import Engine.Run.Stored.Weight (Weight (..))
import Engine.Store.Query (
    Bounds (..),
    DecisionsForm (..),
    Group (..),
    Period (..),
    Range (..),
    Report (RunsReport),
    Window (..),
    parseSince,
 )
import Engine.Store.Search qualified as Search
import Facts.Gaps.Api qualified as Gap
import Facts.Gaps.Testlib.GapGen (gapText)
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (..),
    Location (..),
    NoteEvent (..),
    RankedBy (..),
    Retier (..),
    StopgapAt (..),
    stopgapKeyRule,
 )
import Facts.Notes.Testlib.StopgapGen (stopgapKey)
import Facts.Planning.Api (Outcome (..), parseCorrection)
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Kind (..),
    Need (..),
    Proposal (..),
    QuestionEvent (..),
    Route (..),
    kindName,
 )
import Facts.Review.Api (
    DiffFacts (..),
    Outcome (..),
    ReviewEvent (..),
    ReviewerId (GroupId),
    ShardRef (WholeDiff),
    Slot (..),
    Sweep (..),
    Tier (..),
    Tiered (..),
    noFacts,
 )
import Facts.Review.Api qualified as Log (ShardScope (..))
import Facts.Review.Api qualified as Review
import Facts.Review.Testlib.Fixtures qualified as Review
import Facts.Workgraph.Api qualified as Task
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Options.Applicative qualified as Optparse
import Processes.Autonomous.Api qualified as Autonomous
import Processes.Chief.Api (
    Claim (..),
    ClaimedSource (..),
    Relayed (..),
    pickedText,
    typedText,
 )
import Processes.Chief.Api qualified as Command (
    ChiefStep (ListActs, SwitchMode),
 )
import Processes.Handover.Api (Handover (..), Review (..), cursorText)
import Run.Catalog (
    AnyStep (..),
    historicalSteps,
    leadRecords,
    outcome,
    outcomeDecoders,
    outcomeEvent,
    stepEvents,
    unrecordedEvents,
 )
import Run.Event (Event (..), decisionEvent, stepTook, tookIn)
import Run.Fold (childFlowAt)
import Run.Job (BriefPart (..))
import Run.Role (drawnDecoders)
import Run.State (Refusal (..), RunState (..))
import Run.Strictness (Strictness (..))
import Run.Testlib.LogLines (fuelSet)
import Run.Testlib.Outcomes (pickOf)
import Run.Testlib.RunGen (g, happyPath, loadSteps, runAt, securityScope)
import Run.Testlib.SessionGen (runLabels)
import Shared.Console (Exit (..), Failure (..), Usage (..), optparseText)
import Shared.Stored.Artifact (uriRule)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.FlowName (LedFlow (..), ReviewedFlow (..))
import Shared.Stored.Fuel (Fuel (..))
import Shared.Stored.Id (EventRef (..), RunId, SpanId (..), TaskRef (..))
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (
    Branch (..),
    Commit (..),
    Label (..),
    Picks (..),
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    TaskId (..),
    Url (..),
    knownNonBlank,
    shaText,
    shellPathText,
 )
import Shared.Stored.Text (oneLineText, verbatimText)
import Shared.Stored.Tier (Tier (Archive, Core, Useful))
import Shared.Stored.Tier qualified as Item
import Shared.Stored.Words (breaksLine)
import Shared.Testlib.Golden (golden)
import Shared.Testlib.Spelled (
    ijson,
    oneLine,
    requirementId,
    runId,
    titled,
    uri,
    verbatim,
 )
import Shared.Testlib.TaskFixtures (mergeSha, sha)
import Shared.Testlib.TextGen (genWildText)
import System.Exit (ExitCode (..))
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.Command" $ do
    steps <- runIO loadSteps
    let
        -- The command, else a refusal's what or a usage error's first line.
        parse argv = case parseCommand steps argv of
            Right (_, parsed) -> first (.what) parsed
            Left said -> case usage "state" said of
                Right _ -> Left "help"
                Left text -> Left (Text.takeWhile (/= '\n') text)
        -- The refusal an argv parses to, else why it is none.
        refusal argv = case parseCommand steps argv of
            Right (_, Left failure) -> Right failure
            _ -> Left "not a refusal"
        -- A run started in the notes dir /n with these further options.
        initWith argv = parse (["init", "--notes", "/n"] <> argv)
        -- The labels a note given this one --label parses to.
        noteLabelled raw =
            labelled
                (parse ["note", "--topic", "t", "--tier", "useful", "--label", raw, "text"])
        -- The event @record@ appends, at HEAD 'sha' when it records one.
        recorded argv =
            parse ("record" : argv) >>= \case
                OnRun (Record (Plain event)) -> Right event
                OnRun (Record (AtHead event)) -> Right (event sha)
                -- No verdict to key: the run keys one by its requirement.
                OnRun (Record (Judging [] event)) -> Right (event Map.empty)
                OnRun (Record (Picking rows [] event)) -> Right (event (Picks rows Map.empty))
                -- No fixer handed back: the round touched nothing.
                OnRun (Record (JoinsFix event)) -> Right (event Set.empty)
                _ -> Left "not a record"
        -- A triage's decisions and outcome, no verdict to key.
        triagedBy argv =
            parse ("record" : "triage.done" : argv) >>= \case
                OnRun (Record (Triaging decisions [] [] event)) -> Right (decisions, event Map.empty)
                _ -> Left "not a triage"
        decidedBy argv = fst <$> triagedBy argv
        -- The decisions of a triage given this one --decide.
        decided form = decidedBy ["--decide", form]
        -- The concerns a triage drops, and why.
        droppedBy argv =
            parse ("record" : "triage.done" : argv) >>= \case
                OnRun (Record (Triaging _ concerns [] _)) -> Right concerns
                _ -> Left "not a triage"
        -- The gap @record gap@ drafts, before the run fills in its area and reporter.
        drafted argv =
            parse ("record" : argv) >>= \case
                OnRun (Record (Filing gap)) -> Right gap
                _ -> Left "not a gap"
        helpOf argv = case parseCommand steps argv of
            Left said -> fromRight "not help" (usage "state" said)
            Right _ -> "not help"
        -- Read on one line: optparse breaks the help at the terminal's width.
        helpSays argv words' = words' `Text.isInfixOf` Text.unwords (Text.words (helpOf argv))

    describe "brief" $ do
        it "takes one step's section" $
            case parse ["brief", "researcher", "--section", "research"] of
                Right (OnRun (Brief (AgentRole "researcher") (Section (StateName "research")))) -> pure ()
                _ -> expectationFailure "not the research section"

        it "takes a whole brief, with a child engineer's task" $
            case parse ["brief", "engineer", "--task", "t1"] of
                Right (OnRun (Brief (AgentRole "engineer") (Whole (Just (TaskId "t1"))))) -> pure ()
                _ -> expectationFailure "not the task's brief"

        it "takes a reviewer's brief by its id" $
            case parse ["brief", "reviewer", "--reviewer", "G2"] of
                Right
                    (OnRun (Brief (AgentRole "reviewer") (OfReviewer (Slot (GroupId 2) WholeDiff)))) -> pure ()
                _ -> expectationFailure "not G2's brief"

        it "refuses a reviewer id that is no lane and no G<n>" $
            fromLeft "parsed" (parse ["brief", "reviewer", "--reviewer", "nope"])
                `shouldSatisfy` Text.isInfixOf "reviewer nope"

        it "refuses a section and a task together" $
            fromLeft
                "parsed"
                (parse ["brief", "engineer", "--task", "t1", "--section", "research"])
                `shouldBe` "Invalid option `--section'"

    describe "record" $ do
        it "parses the Fuel step's level" $
            recorded ["fuel.set", "low"] `shouldBe` Right (fuelSet Low)

        -- 'recordables' is a hand-kept list: a step whose outcome it misses still builds.
        it
            "records every outcome a step or a flow declares, but a forked child's, a pure join's and a historical step's"
            $ [ eventText event
              | event <- map fst (outcomeDecoders <> drawnDecoders)
              , event `notElem` unrecordedEvents
              , event
                    `notElem` [e | AnyStep _ (SomeStep s) <- historicalSteps, e <- stepEvents s]
              , eventText event `notElem` map (.name) recordables
              ]
                `shouldBe` []

        it "records no forked child's or pure join's outcome: no one does" $
            [ name
            | name <- map eventText unrecordedEvents
            , name `elem` map (.name) recordables
            ]
                `shouldBe` []

        it "records a gap with its source and text, words joined back" $
            drafted ["gap", "--source", "code", "no", "hook", "fact"]
                `shouldBe` Right (Gap.draft Gap.Code (gapText "no hook fact"))

        it "refuses a gap with no source, its fix line naming the sources" $
            whyAndFixes
                <$> refusal ["record", "gap", "no", "hook", "fact"]
                `shouldBe` Right
                    ( "who owns the fix, as --source <harness|code|setup>"
                    , pure
                        "state record gap <text> --source <harness|code|setup> [--kind <kernel|prose|tool|permission|ci|process|other>] [--severity <blocker|slowdown|papercut>] [--area <area>] [--evidence <run:seq|url>]..."
                    )

        it "records a gap's kind, severity, area and evidence, the evidence in order" $
            drafted
                [ "gap"
                , "--source"
                , "setup"
                , "--kind"
                , "kernel"
                , "--severity"
                , "blocker"
                , "--area"
                , "fold"
                , "--evidence"
                , "r1:4"
                , "--evidence"
                , "https://github.com/o/r/issues/2"
                , "a"
                , "gap"
                ]
                `shouldBe` Right
                    ( Gap.GapDraft
                        Gap.Setup
                        Gap.Kernel
                        Gap.Blocker
                        (Just (Gap.GapArea (oneLine "fold")))
                        (gapText "a gap")
                        [ Gap.OfEvent (EventRef (runId "r1") 4)
                        , Gap.OfUrl (uri "https://github.com/o/r/issues/2")
                        ]
                    )

        it "refuses an unknown gap source, kind or severity" $
            ( drafted ["gap", "--source", "nope", "a"]
            , drafted ["gap", "--source", "code", "--kind", "nope", "a"]
            , drafted ["gap", "--source", "code", "--severity", "nope", "a"]
            )
                `shouldBe` (Left "record gap", Left "record gap", Left "record gap")

        it "refuses a gap whose --area is more than one line" $
            drafted ["gap", "--source", "code", "--area", "fold\ntasks: done", "a", "gap"]
                `shouldBe` Left "record gap"

        it "refuses a gap whose --area is blank" $
            ( drafted ["gap", "--source", "code", "--area", "", "a", "gap"]
            , drafted ["gap", "--source", "code", "--area", "  ", "a", "gap"]
            )
                `shouldBe` (Left "record gap", Left "record gap")

        it "refuses a gap with no text" $
            recorded ["gap"] `shouldBe` Left "record gap"

        it "records an extend with its why" $
            recorded ["extend", "the", "user", "goes", "on"]
                `shouldBe` Right (OfEngine (Extended "the user goes on"))

        it "records the fixes' join at the PR branch head it names" $
            recorded ["fix.done", shaText mergeSha]
                `shouldBe` Right (stepTook (FixDone (Commit mergeSha Set.empty)))

        it "refuses a fixes' join at a short sha" $
            recorded ["fix.done", "abc123"] `shouldBe` Left "record fix.done"

        it "leaves an event the table lacks, named as typed, to the run to refuse" $
            case parse ["record", "security/deploy.done", "now"] of
                Right (OnRun (RecordUnknown name)) -> name `shouldBe` "security/deploy.done"
                _ -> expectationFailure "not an unknown event"

        it
            "leaves an old pick no flow draws to the run to refuse, though old logs still read it"
            $ case parse ["record", "architect.issue"] of
                Right (OnRun (RecordUnknown name)) -> name `shouldBe` "architect.issue"
                _ -> expectationFailure "not an unknown event"

        it
            "names a plan's path to register it as a plan, its event not read from the file"
            $ case parse ["record", "plan.done", "/notes/plan.md"] of
                Right (OnRun (Record (NamesFile kind path event))) ->
                    (kind, path, event)
                        `shouldBe` ( Artifact.Plan
                                   , "/notes/plan.md"
                                   , stepTook (PlanDone "/notes/plan.md")
                                   )
                _ -> expectationFailure "not a recording that names a file"

        it "records a review's tier, each diff fact off unless its switch is given" $
            map
                (recorded . ("review_plan.done" :))
                [ ["docs-only"]
                , ["code", "--changes-model"]
                , ["code", "--changes-tests"]
                , ["docs-only", "--sweep-hit"]
                , ["docs-only", "--changes-model", "--changes-tests", "--sweep-hit"]
                ]
                `shouldBe` map
                    (Right . stepTook . (`ReviewPlanDone` []))
                    [ Tiered (DocsOnly SweepClean) noFacts
                    , Tiered Code noFacts {changesModel = True}
                    , Tiered Code noFacts {changesTests = True}
                    , Tiered (DocsOnly SweepHit) noFacts
                    , Tiered (DocsOnly SweepHit) (DiffFacts True True)
                    ]

        it "records a review's requirement groups after its tier, one argument each" $
            recorded ["review_plan.done", "code", "R1,R2", "R3"]
                `shouldBe` Right
                    ( stepTook
                        ( ReviewPlanDone
                            (Tiered Code noFacts)
                            [requirementId 1 :| [requirementId 2], requirementId 3 :| []]
                        )
                    )

        it "refuses a sweep hit on a code or sensitive diff: only docs-only is swept" $
            map
                (recorded . ("review_plan.done" :))
                [["code", "--sweep-hit"], ["sensitive", "--sweep-hit"]]
                `shouldBe` replicate 2 (Left "record review_plan.done")

        it
            "refuses a tier that is none of the three, no tier, or a group that is no requirement's"
            $ map
                (recorded . ("review_plan.done" :))
                [["risky"], [], ["code", "docs-only"]]
                `shouldBe` replicate 3 (Left "record review_plan.done")

        it "records each decision a triage takes, in order" $
            triagedBy
                [ "--decide"
                , "1.blockers.1=kept:minor:bug:potential"
                , "--decide"
                , "2.G1.3=dropped:fixed"
                , "--decide"
                , "1.tests.2=dropped:outside_diff"
                ]
                `shouldBe` Right
                    (
                        [
                            ( Review.findingId "1.blockers.1"
                            , Review.Kept Review.Minor (Review.Bug Review.Potential)
                            )
                        , (Review.findingId "2.G1.3", Review.Dropped Review.Fixed)
                        , (Review.findingId "1.tests.2", discarded Review.OutsideDiff)
                        ]
                    , stepTook (TriageDone Map.empty)
                    )

        it "reads each category a keep takes, with its data" $
            map (decided . ("1.G1.1=kept:major:" <>) . fst) categories
                `shouldBe` map (Right . pure . keptMajor . snd) categories

        it "reads each drop reason, with its evidence" $
            map (decided . ("1.G1.1=dropped:" <>) . fst) reasons
                `shouldBe` map
                    (Right . pure . (Review.findingId "1.G1.1",) . Review.Dropped . snd)
                    reasons

        it "reads the proof word in any case, as the bar spells it" $
            map
                (decided . ("1.G1.1=kept:major:" <>))
                ["bug:Potential", "security:CONFIRMED:CWE-79"]
                `shouldBe` map
                    (Right . pure . keptMajor)
                    [ Review.Bug Review.Potential
                    , Review.Security Review.Confirmed (Review.cweIdFrom 79)
                    ]

        it
            "refuses a keep with no category, a category or reason missing its data or given data it takes none of, and an unknown word"
            $ map
                (decided . ("1.G1.1=" <>))
                malformed
                `shouldBe` map (const (Left "record triage.done")) malformed

        it "refuses a decision with every form, each category and each reason" $
            (.why) <$> refusal ["record", "triage.done", "--decide", "1.G1.1=kept:minor"]
                `shouldSatisfy` either
                    (const False)
                    ( saysAll
                        [ "kept:<nit|minor|major|blocker>:<category>|dropped:<reason>"
                        , "security:<proof>[:CWE-<number>]"
                        , "<proof>: confirmed|potential"
                        , "rule:<path>"
                        , "false_positive:<path>:<line>"
                        , "disputed:<text>"
                        ]
                    )

        it "refuses a decision no id names" $
            decided "F1=kept:minor:other" `shouldBe` Left "record triage.done"

        it "puts a --note on the discard of its id alone" $
            decidedBy
                [ "--decide"
                , "1.G1.1=dropped:outside_diff"
                , "--decide"
                , "1.G1.2=dropped:outside_diff"
                , "--note"
                , "1.G1.2=the parser is out of this PR"
                ]
                `shouldBe` Right
                    [ (Review.findingId "1.G1.1", discarded Review.OutsideDiff)
                    ,
                        ( Review.findingId "1.G1.2"
                        , Review.Dropped
                            ( Review.Discarded
                                ( Review.Discard
                                    Review.OutsideDiff
                                    (Just (knownNonBlank "the parser is out of this PR"))
                                )
                            )
                        )
                    ]

        it
            "refuses a --note on a kept id, an earlier thread's drop, an id not decided, or a second one"
            $ map
                decidedBy
                [ ["--decide", "1.G1.1=kept:minor:other", "--note", "1.G1.1=why"]
                , ["--decide", "1.G1.1=dropped:fixed", "--note", "1.G1.1=why"]
                , ["--decide", "1.G1.1=dropped:outside_diff", "--note", "1.G1.2=why"]
                ,
                    [ "--decide"
                    , "1.G1.1=dropped:outside_diff"
                    , "--note"
                    , "1.G1.1=a"
                    , "--note"
                    , "1.G1.1=b"
                    ]
                , ["--decide", "1.G1.1=dropped:outside_diff", "--note", "1.G1.1="]
                ]
                `shouldBe` replicate 5 (Left "record triage.done")

        it "drops a concern with any discard, and its note" $
            droppedBy
                [ "--decide"
                , "1.blockers.c1=dropped:disputed:a matter of taste"
                , "--note"
                , "1.blockers.c1=the repo has no rule on it"
                ]
                `shouldBe` Right
                    [
                        ( Review.concernId "1.blockers.c1"
                        , Review.Discard
                            (Review.Disputed (knownNonBlank "a matter of taste"))
                            (Just (knownNonBlank "the repo has no rule on it"))
                        )
                    ]

        it
            "refuses a concern kept, fixed or refuted: findings are raised from it instead"
            $ map
                (droppedBy . ("--decide" :) . pure)
                [ "1.blockers.c1=kept:minor:other"
                , "1.blockers.c1=dropped:fixed"
                , "1.blockers.c1=dropped:refuted"
                ]
                `shouldBe` replicate 3 (Left "record triage.done")

        it "refuses an option the event does not take" $
            recorded ["refactor.done", "--row", "R1"]
                `shouldBe` Left "Invalid option `--row'"

        it "refuses a row on a triage: its rows are the kept findings" $
            recorded ["triage.done", "--row", "R1"]
                `shouldBe` Left "Invalid option `--row'"

        it "takes a repeated flag once per time it is given" $
            recorded ["pick.final", "--row", "R1", "--row", "R2"]
                `shouldBe` Right
                    (stepTook (PickFinal (Picks (Set.fromList [Label "R1", Label "R2"]) Map.empty)))

        it "keeps an event's free words that start with a dash" $
            recorded ["adjust.done", "-x", "--flag", "added"]
                `shouldBe` maybe
                    (Left "no correction")
                    (Right . stepTook . AdjustDone)
                    (parseCorrection "-x --flag added")

        it "records a step's outcome named inside a scope in that scope" $
            recorded ["security/re_review.rows"]
                `shouldBe` Right (tookIn securityScope (ReReviewRows sha))

        it "refuses a run's event named inside a scope" $
            whatAndWhy
                <$> refusal ["record", "security/gap", "a", "gap"]
                `shouldBe` Right
                    ("record security/gap", "only a step's outcome is named inside a scope")

        it "refuses a scoped event's usage with its qualified name" $
            whatAndFixes
                <$> refusal ["record", "security/plan.done"]
                `shouldBe` Right
                    ("record security/plan.done", pure "state record security/plan.done <path>")

        it "refuses an event's usage with its own fix" $
            whatAndFixes
                <$> refusal ["record", "plan.done"]
                `shouldBe` Right ("record plan.done", pure "state record plan.done <path>")

    describe "the user's rows" $ do
        let
            -- Why @record@ refuses these words, if it does.
            whyOf argv = either id (.why) (refusal ("record" : argv))
            reason = titled "no typed event holds it"
            window = StopgapAt Nothing (stopgapKey "deploy.window")

        it "records an instruction of each kind, the user's words as given" $
            map
                recorded
                [ ["instructed", "goal", "Ship it.\nKeep  it small."]
                , ["instructed", "rule", "no", "new", "verb", "--replaces", "4"]
                ]
                `shouldBe` [ Right
                                ( OfNote
                                    ( Instructed
                                        (Instruction GoalInstruction (verbatim "Ship it.\nKeep  it small.") Nothing)
                                        Nothing
                                    )
                                )
                           , Right
                                ( OfNote
                                    ( Instructed
                                        (Instruction RuleInstruction (verbatim "no new verb") Nothing)
                                        (Just 4)
                                    )
                                )
                           ]

        it
            "refuses an unknown instruction kind, blank words or a --replaces that is no seq"
            $ map
                whyOf
                [ ["instructed", "wish", "x"]
                , ["instructed", "goal", "  "]
                , ["instructed", "goal", "x", "--replaces", "four"]
                ]
                `shouldBe` [ "no instruction kind wish: one of goal|scope|rule|permission"
                           , "the user's words"
                           , "four is no seq: a line's number in the log"
                           ]

        it
            "records a decision by the lead, important only by the flag, words after -- as given"
            $ map
                recorded
                [ ["decision", "Kept", "SQLite"]
                , ["decision", "Kept SQLite", "--important"]
                , ["decision", "--", "--important"]
                ]
                `shouldBe` [ Right (decisionEvent (Decision Lead Routine (verbatim "Kept SQLite")))
                           , Right (decisionEvent (Decision Lead Important (verbatim "Kept SQLite")))
                           , Right (decisionEvent (Decision Lead Routine (verbatim "--important")))
                           ]

        it
            "refuses to record the autonomous mode, with words or none, and names chief's own command for it"
            $ for_ [["go on"], []]
            $ \given ->
                fmap
                    (\failure -> (failure.why, failure.fixes))
                    (refusal (["record", "instructed", "autonomous"] <> given))
                    `shouldBe` Right
                        ( "only chief's own command switches the autonomous mode"
                        , pure "chief autonomous on '<the user's words>'"
                        )

        it
            "records a need naming the tasks it blocks, a repeat once, by their breakdown"
            $ case parse
                [ "record"
                , "user_needed"
                , "add"
                , "the"
                , "key"
                , "--blocks"
                , "t4,t3,t4"
                , "--url"
                , "https://github.com/o/r/settings"
                ] of
                Right (OnRun (Record (OnTasks ids event))) ->
                    (ids, event [TaskRef (TaskId "t3") 2, TaskRef (TaskId "t4") 2])
                        `shouldBe` ( [TaskId "t3", TaskId "t4"]
                                   , OfQuestion
                                        ( UserNeeded
                                            ( Need
                                                (titled "add the key")
                                                (Set.fromList [TaskRef (TaskId "t3") 2, TaskRef (TaskId "t4") 2])
                                                (Just (uri "https://github.com/o/r/settings"))
                                            )
                                        )
                                   )
                _ -> expectationFailure "not a need naming its tasks"

        it "records a need's done in the run of its line, with a note" $
            case parse ["record", "user_needed", "r7f2:5", "--done", "--note", "added"] of
                Right (OnRun (Record (NeedDone ref note))) ->
                    (ref, note) `shouldBe` (EventRef (runId "r7f2") 5, Just (titled "added"))
                _ -> expectationFailure "not a need done"

        it "records the run's title, its words joined" $
            case parse ["record", "title", "Add", "the title event"] of
                Right (OnRun (Record (Plain (OfEngine (Titled title))))) ->
                    title `shouldBe` oneLine "Add the title event"
                _ -> expectationFailure "not a title"

        it "refuses a title that is blank or holds a line break" $
            map whyOf [["title"], ["title", " "], ["title", "Add\nit"]]
                `shouldBe` replicate 3 "the run's title, one line"

        it "refuses a need with a bad url, a blank text, or flags of the other form" $
            map
                whyOf
                [ ["user_needed", "x", "--url", "not a url"]
                , ["user_needed", " "]
                , ["user_needed", "x", "--note", "n"]
                , ["user_needed", "r7f2:5", "--done", "--blocks", "t1"]
                , ["user_needed", "nope", "--done"]
                , ["user_needed", "x", "--blocks", "t1,,t2"]
                ]
                `shouldBe` [ "not a url is not " <> uriRule
                           , "what the user must do, one line"
                           , "--note has no place in a new need"
                           , "--blocks has no place in a need done"
                           , "nope is no need: <run:seq>, as state resume prints it"
                           , "a blocked task's id, as --blocks t3,t4"
                           ]

        it "records the run's stopgap set or unset" $
            map
                recorded
                [
                    [ "stopgap"
                    , "deploy.window"
                    , "{\"days\": [1, 2]}"
                    , "--reason"
                    , "no typed event holds it"
                    ]
                , ["stopgap", "deploy.window", "--unset", "--reason", "no typed event holds it"]
                ]
                `shouldBe` [ Right (OfNote (StopgapSet window (ijson "{\"days\":[1,2]}") reason))
                           , Right (OfNote (StopgapUnset window reason))
                           ]

        it "records a task's stopgap by the task's breakdown" $
            case parse
                [ "record"
                , "stopgap"
                , "deploy.window"
                , "1"
                , "--task"
                , "t1"
                , "--reason"
                , "no typed event holds it"
                ] of
                Right (OnRun (Record (OnTask task event))) ->
                    (task, event (TaskRef (TaskId "t1") 2))
                        `shouldBe` ( TaskId "t1"
                                   , OfNote
                                        ( StopgapSet
                                            (StopgapAt (Just (TaskRef (TaskId "t1") 2)) (stopgapKey "deploy.window"))
                                            (ijson "1")
                                            reason
                                        )
                                   )
                _ -> expectationFailure "not a task's stopgap"

        it "refuses a stopgap with no --reason, before any write" $
            recorded ["stopgap", "deploy.window", "1"]
                `shouldBe` Left "record stopgap"

        it "refuses each bad key and value, saying how to fix it" $
            map
                whyOf
                [ ["stopgap", "Deploy", "1", "--reason", "r"]
                , ["stopgap", "a.b", "{\"a\": 1, \"a\": 2}", "--reason", "r"]
                , ["stopgap", "a.b", "9007199254740992", "--reason", "r"]
                , ["stopgap", "a.b", "\"\\ud800\"", "--reason", "r"]
                , ["stopgap", "a.b", "\"\\ufdd0\"", "--reason", "r"]
                , ["stopgap", "a.b", "null", "--reason", "r"]
                , ["stopgap", "a.b", "\"" <> Text.replicate 1023 "a" <> "\"", "--reason", "r"]
                , ["stopgap", "a.b", "1", "--unset", "--reason", "r"]
                ]
                `shouldBe` [ "Deploy is not " <> stopgapKeyRule
                           , "an object repeats the key a: keep one"
                           , "an integer past 2^53-1, which not every JSON reader reads exactly: quote it as a string"
                           , "the value is no JSON text, or holds a lone surrogate: Cannot decode input: Data.Text.Internal.Encoding.decodeUtf8: Invalid UTF-8 stream"
                           , "a key or string holds the noncharacter U+FDD0, which I-JSON forbids: drop it"
                           , "the value is null: to clear the key, state record stopgap <key> --unset --reason <why>"
                           , "the value takes 1025 octets, past the cap of 1024: keep a stopgap small"
                           , "the key alone: --unset takes no value"
                           ]

        it "shows a switch with no value in its row's usage" $
            [usageOf r | r <- recordables, r.name `elem` ["user_needed", "stopgap"]]
                `shouldBe` [ "<text> | <run:seq> [--blocks <task>,...] [--url <url>] [--done] [--note <text>]"
                           , "<key> <json> | <key> [--unset] [--task <id>] --reason <why>"
                           ]

    describe "context facts" $ do
        it "takes init's goal word for word, and none without --goal" $
            ( goalOf <$> parse ["init", "--notes", "/n/", "--goal", "ship  the  --fix"]
            , goalOf <$> parse ["init", "--notes", "/n/"]
            )
                `shouldBe` (Right (Just "ship  the  --fix"), Right Nothing)

        it "refuses a blank init --goal" $
            goalOf <$> parse ["init", "--notes", "/n/", "--goal", "  "]
                `shouldBe` Left "--goal"

        it "reads a text that is no absolute URI as a file's path, of a file's kind" $
            registered
                (parse ["artifact", "notes/r.md", "--kind", "research", "--tier", "useful"])
                `shouldBe` Right (AtPath Artifact.Research "notes/r.md", Nothing)

        it "reads an absolute URI as a URL, of a URL's kind" $
            registered
                ( parse
                    [ "artifact"
                    , "https://github.com/o/r/issues/7"
                    , "--kind"
                    , "ticket"
                    , "--tier"
                    , "core"
                    ]
                )
                `shouldBe` Right
                    (AtUrl Artifact.Ticket (uri "https://github.com/o/r/issues/7"), Nothing)

        it "takes other as the kind of a file and of a URL" $
            map
                (fmap fst . registered . parse)
                [ ["artifact", "a.bin", "--kind", "other", "--tier", "archive"]
                , ["artifact", "https://example.com/a", "--kind", "other", "--tier", "archive"]
                ]
                `shouldBe` [ Right (AtPath Artifact.OtherFile "a.bin")
                           , Right (AtUrl Artifact.OtherUrl (uri "https://example.com/a"))
                           ]

        it "refuses a kind that does not fit the location, and one of neither" $
            map
                (registered . parse)
                [ ["artifact", "notes.md", "--kind", "ticket"]
                , ["artifact", "https://github.com/o/r#readme", "--kind", "ticket"]
                , ["artifact", "https://github.com/o/r", "--kind", "plan"]
                , ["artifact", "notes.md", "--kind", "idea"]
                ]
                `shouldBe` [ Left "notes.md"
                           , Left "https://github.com/o/r#readme"
                           , Left "--kind plan"
                           , Left "no artifact kind idea"
                           ]

        it "takes the seq an artifact derives from, and refuses one that is no number" $
            ( snd
                <$> registered
                    (parse ["artifact", "a.md", "--kind", "plan", "--tier", "core", "--from", "3"])
            , registered (parse ["artifact", "a.md", "--kind", "plan", "--from", "three"])
            )
                `shouldBe` (Right (Just 3), Left "seq three")

        it
            "takes the seq of the span that made an artifact, and refuses one that is no number"
            $ map
                ( \argv -> case parse (["artifact", "a.md", "--kind", "report", "--tier", "useful"] <> argv) of
                    Right (Register _ _ by _ _) -> Right by
                    Right _ -> Left "not a register"
                    Left why -> Left why
                )
                [["--span", "5"], [], ["--span", "five"]]
                `shouldBe` [Right (Just (SpanId 5)), Right Nothing, Left "seq five"]

        it
            "refuses artifact show, whatever follows it, naming state show of the line given"
            $ map
                ( fmap (\failure -> (failure.exit, failure.fixes))
                    . refusal
                    . (["artifact", "show"] <>)
                )
                [["r1:4"], ["--tier", "r1:4", "x"], [], ["r1"], ["a", "b"], ["--help"]]
                `shouldBe` map
                    (\line -> Right (BadInput, pure ("state show " <> line)))
                    (replicate 2 "r1:4" <> replicate 4 "<run:seq>")

        it "still registers a file named show" $
            registered (parse ["artifact", "./show", "--kind", "plan", "--tier", "core"])
                `shouldBe` Right (AtPath Artifact.Plan "./show", Nothing)

        it "takes a note's topic and tier, and the rest as its text" $
            case parse ["note", "--topic", "traps", "--tier", "core", "the", "cache", "-lies"] of
                Right (OnRun (NoteOn topic text labels tier)) ->
                    (topic, text, labels, tier)
                        `shouldBe` ("traps", "the cache -lies", mempty, Core)
                _ -> expectationFailure "not a note"

        it
            "refuses a note or artifact with no --tier, a fix per tier repeating its words"
            $ map
                (fmap whatAndFixes . refusal)
                [ ["note", "--topic", "traps", "it's cold"]
                , ["artifact", "a.md", "--kind", "plan"]
                ]
                `shouldBe` [ Right
                                ( "--tier"
                                , "state note --tier core --topic traps 'it'\\''s cold'  # a fresh agent must read it"
                                    :| [ "state note --tier useful --topic traps 'it'\\''s cold'  # a fresh agent reads it when it helps"
                                       , "state note --tier archive --topic traps 'it'\\''s cold'  # kept for the record only"
                                       ]
                                )
                           , Right
                                ( "--tier"
                                , "state artifact --tier core a.md --kind plan  # a fresh agent must read it"
                                    :| [ "state artifact --tier useful a.md --kind plan  # a fresh agent reads it when it helps"
                                       , "state artifact --tier archive a.md --kind plan  # kept for the record only"
                                       ]
                                )
                           ]

        it
            "parses each fix of a missing --tier to its tier, its words kept, past a -- too"
            $ map
                ( refusal
                    >=> traverse (fmap tieredText . parse . fixArgv) . toList . (.fixes)
                )
                [ ["note", "--topic", "x", "--", "-1", "is", "it"]
                , ["artifact", "a.md", "--kind", "plan", "--label", "design"]
                , ["retier", "7"]
                ]
                `shouldBe` [ Right [(Just tier, Just "-1 is it") | tier <- [Core, Useful, Archive]]
                           , Right [(Just tier, Nothing) | tier <- [Core, Useful, Archive]]
                           , Right [(Just tier, Nothing) | tier <- [Core, Useful, Archive]]
                           ]

        it "refuses a retier with no --tier, or a tier of no name" $
            map
                (failureWhat . parse)
                [ ["retier", "7"]
                , ["retier", "7", "--tier", "vital"]
                , ["retier", "seven", "--tier", "core"]
                ]
                `shouldBe` [Just "--tier", Just "no tier vital", Just "seq seven"]

        it "takes each --label of a note, a question and an artifact, a repeat once" $
            map
                ( labelled
                    . parse
                    . (<> ["--label", "design", "--label", "code", "--label", "design"])
                )
                [ ["note", "--topic", "traps", "--tier", "useful", "cold"]
                , ["ask", "--kind", "Pick", "which?"]
                , ["ask", "--kind", "Fact", "--from", "researcher", "which?"]
                , ["artifact", "a.md", "--kind", "plan", "--tier", "core"]
                ]
                `shouldBe` replicate 4 (Right (runLabels ["code", "design"]))

        it "takes a label of 1 to 63 letters, digits, - _ or ., case kept" $ do
            let valid = ["a", "Design", "v2.1_draft-B", Text.replicate 63 "x"]
            map noteLabelled valid `shouldBe` map (\raw -> Right (runLabels [raw])) valid

        it
            "refuses a label past 63 characters, with an edge not a letter or digit, or another character"
            $ do
                let invalid =
                        [ ""
                        , Text.replicate 64 "x"
                        , "-design"
                        , "design."
                        , "_x"
                        , "a b"
                        , "a/b"
                        , "x\233"
                        , "a=b"
                        ]
                map noteLabelled invalid `shouldBe` map (Left . ("--label " <>)) invalid

        it "takes a handover's next steps in order" $
            handedOver
                ( parse
                    [ "handover"
                    , "--reason"
                    , "context"
                    , "--summary"
                    , "half done"
                    , "--next"
                    , "a"
                    , "--next"
                    , "b"
                    ]
                )
                `shouldBe` Right
                    (Handover Context (verbatim "half done") (verbatim "a" :| [verbatim "b"]) mempty)

        it
            "takes --reviewed, else names the same command with it, a multi-line word one $'...' word"
            $ map
                (reviewOf . parse)
                [
                    [ "handover"
                    , "--reason"
                    , "context"
                    , "--summary"
                    , "it's\nhalf done"
                    , "--next"
                    , "a"
                    ]
                ,
                    [ "handover"
                    , "--reason"
                    , "context"
                    , "--summary"
                    , "s"
                    , "--next"
                    , "a"
                    , "--reviewed"
                    ]
                ]
                `shouldBe` [ Right
                                ( Unreviewed
                                    "state handover --reviewed --reason context --summary $'it\\'s\\nhalf done' --next a"
                                )
                           , Right Reviewed
                           ]

        it "refuses a handover with no next step" $
            handedOver (parse ["handover", "--reason", "context", "--summary", "half done"])
                `shouldBe` Left "Missing: --next <step>"

        it "refuses a handover whose summary or a next step is blank" $
            map
                (handedOver . parse)
                [ ["handover", "--reason", "context", "--summary", " ", "--next", "a"]
                ,
                    [ "handover"
                    , "--reason"
                    , "context"
                    , "--summary"
                    , "s"
                    , "--next"
                    , "a"
                    , "--next"
                    , "\n"
                    ]
                ]
                `shouldBe` [Left "--summary", Left "--next"]

        it "refuses a handover reason it does not know" $
            handedOver
                (parse ["handover", "--reason", "bored", "--summary", "s", "--next", "a"])
                `shouldBe` Left "no handover reason bored"

    describe "other commands" $ do
        describe "state shard add" $ do
            let add =
                    [ "shard"
                    , "add"
                    , "api"
                    , "--title"
                    , "the API"
                    , "--why"
                    , "it changes"
                    , "--assign"
                    , "src"
                    ]
                scopeOf argv =
                    parse argv >>= \case
                        OnRun (Record (Plain (OfReview (ShardPlanned shard)))) -> Right shard.scope
                        _ -> Left "not a shard"
            it "plans a shard tests-only with --tests, whole without" $
                map scopeOf [add, add <> ["--tests"]]
                    `shouldBe` [Right Log.Whole, Right Log.TestsOnly]

            it "refuses --after: no shard waits on another" $
                scopeOf (add <> ["--after", "ui"]) `shouldBe` Left "Invalid option `--after'"

        it "renders a role's Fuel rows by its name, for every role" $
            [ fuelRole
            | fuelRole <- fuelRoles
            , Right (RenderFuel parsed) <-
                [parse ["render", "fuel", "--role", fuelRoleName fuelRole]]
            , parsed == fuelRole
            ]
                `shouldBe` fuelRoles

        it
            "refuses fuel with an unknown role, no role or a flow, and a role on any other block"
            $ map
                (failureWhat . parse . ("render" :))
                [ ["fuel", "--role", "nope"]
                , ["fuel"]
                , ["fuel", "--role", "engineer", "--flow", "10x"]
                , ["states", "--role", "engineer"]
                ]
                `shouldBe` [ Just "no role nope"
                           , Just "fuel with no --role"
                           , Just "fuel --flow 10x"
                           , Just "--role engineer"
                           ]

        it "lists every role when it refuses an unknown one" $
            (.why)
                <$> refusal ["render", "fuel", "--role", "nope"]
                `shouldBe` Right
                    "--role is one of engineer|10x|architect|upgrader|fleet|review-lead|researcher|refactorer"

        it "takes a question's words as one line, asked by the run itself" $
            case parse ["ask", "--kind", "Scope", "include", "docs?"] of
                Right (OnRun (AskOwn kind how question _)) -> (kind, how, oneLineText question) `shouldBe` (Scope, ByRow, "include docs?")
                _ -> expectationFailure "not a question"

        it "takes --to user as the run's own question sent up at once" $
            case parse ["ask", "--kind", "Pick", "--to", "user", "which", "rows?"] of
                Right (OnRun (AskOwn kind how question _)) ->
                    (kind, how, oneLineText question) `shouldBe` (Pick, ToUser, "which rows?")
                _ -> expectationFailure "not a question sent to the user"

        it
            "keeps the run's own Design or Scope question with --to self, and refuses each other kind"
            $ [ case parse ["ask", "--kind", kindName kind, "--to", "self", "which", "rows?"] of
                    Right (OnRun (AskFrom kept from question _)) -> Right (kept, from, oneLineText question)
                    Right _ -> Left "not a question put to the run"
                    Left refused -> Left refused
              | kind <- [minBound .. maxBound]
              ]
                `shouldBe` [ Left "--to self on a Fact question"
                           , Left "--to self on a Pick question"
                           , Right (Design, Itself, "which rows?")
                           , Right (Scope, Itself, "which rows?")
                           , Left "--to self on a Confirm question"
                           , Left "--to self on a Security question"
                           , Left "--to self on a Stuck question"
                           ]

        it "fixes a --to self its plan cannot settle with the same ask, without --to" $
            fmap whatAndFixes (refusal ["ask", "--kind", "pick", "--to", "self", "q?"])
                `shouldBe` Right
                    ("--to self on a Pick question", pure "state ask --kind Pick \"<question>\"")

        it "refuses --to with --from, and any other --to, naming the two it takes" $
            map
                (fmap whatAndWhy . refusal . (["ask", "--kind", "Design"] <>))
                [ ["--to", "user", "--from", "fixer", "q?"]
                , ["--to", "self", "--from", "fixer", "q?"]
                , ["--to", "10x", "q?"]
                ]
                `shouldBe` [ Right ("--to with --from", ownOnly)
                           , Right ("--to with --from", ownOnly)
                           , Right ("--to 10x", "--to is one of user|self")
                           ]

        it
            "takes an answer as chosen, --other as a reply none of the options covers, and --park as why it waits"
            $ case ( parse ["answer", "r1:1", "use", "Y"]
                   , parse ["answer", "r1:1", "--other", "add", "a", "CLI"]
                   , parse ["answer", "r1:1", "--park", "after", "the", "release"]
                   ) of
                ( Right (OnRun (Answer _ chosen Nothing))
                    , Right (OnRun (Answer _ other Nothing))
                    , Right (OnRun (Park qid why))
                    ) ->
                        (chosen, other, qid, oneLineText why)
                            `shouldBe` (Chose "use Y", Other "add a CLI", "r1:1", "after the release")
                _ -> expectationFailure "not an answer, an other reply and a park"

        it
            "takes answers by code or qid, with the user's words, as chief's relayed ones"
            $ [ case parse argv of
                    Right (RelayAnswers (InTheirWords said answers)) ->
                        Just
                            (verbatimText said, [(typedText to, reply) | (to, reply) <- toList answers])
                    _ -> Nothing
              | argv <-
                    [ ["answer", "K52 A, N7 3", "--said", "K52 A, N7 3"]
                    , ["answer", "k52", "A", "--said", "A"]
                    , ["answer", "0e0e0e0e:4 A, but later", "--said", "A"]
                    , ["answer", "K52", "--other", "both, N7 too", "--said", "both"]
                    ]
              ]
                `shouldBe` [ Just ("K52 A, N7 3", [("K52", Chose "A"), ("N7", Chose "3")])
                           , Just ("A", [("K52", Chose "A")])
                           , Just ("A", [("0e0e0e0e:4", Chose "A, but later")])
                           , Just ("both", [("K52", Other "both, N7 too")])
                           ]

        it "refuses a relayed answer it cannot take, showing the form" $
            traverse
                (fmap whatAndFixes . refusal)
                [ ["answer", "K52 A"]
                , ["answer", "K52 A", "--said", " "]
                , ["answer", "K52", "--said", "A"]
                , ["answer", "A", "--said", "A"]
                , ["answer", "K52 A", "--by", "user", "--said", "A"]
                , ["answer", "K52", "--park", "later", "--said", "later"]
                ]
                `shouldBe` Right
                    [ (what, pure "state answer \"<qid> <answer>\" --said \"<the user's words>\"")
                    | what <-
                        [ "no --said"
                        , "no --said"
                        , "question K52"
                        , "answer A"
                        , "--by"
                        , "--park"
                        ]
                    ]

        it
            "offers --other when a bare code after a comma may be part of the answer before it"
            $ traverse
                (fmap whatAndFixes . refusal)
                [ ["answer", "K52 use S3, R2", "--said", "S3, R2"]
                , ["answer", "K52 A, N7 use S3, R2", "--said", "S3, R2"]
                ]
                `shouldBe` Right
                    [ ( "question R2"
                      , "state answer \"<qid> <answer>\" --said \"<the user's words>\""
                            :| [ "state answer "
                                    <> before'
                                    <> " --other \"<answer>\" --said \"<the user's words>\"  # when the name is part of the answer"
                               ]
                      )
                    | before' <- ["K52", "N7"]
                    ]

        it "takes chief's own answer to one question, on a quote and where it stands" $
            [ case parse argv of
                Right (RelayAnswers (OnProof claim to picked)) ->
                    Just (claim, typedText to, pickedText picked)
                _ -> Nothing
            | argv <-
                [ ["answer", "K52 A", "--quote", "We use sqlite"]
                , ["answer", "0e0e0e0e:4", "A", "--quote", "sqlite", "--file", "docs/rules.md"]
                ]
            ]
                `shouldBe` [ Just (Claim (Quote (knownNonBlank "We use sqlite")) UsersOwnLine, "K52", "A")
                           , Just
                                ( Claim
                                    (Quote (knownNonBlank "sqlite"))
                                    (FileOnMain (Review.path "docs/rules.md"))
                                , "0e0e0e0e:4"
                                , "A"
                                )
                           ]

        it "takes chief acts bare, and refuses an argument to it" $
            [ case parse argv of
                Right (Command.Chief Command.ListActs) -> True
                _ -> False
            | argv <- [["chief", "acts"], ["chief", "acts", "o/r"]]
            ]
                `shouldBe` [True, False]

        it "takes the words that switch the autonomous mode, and the line they replace" $
            [ case parse ("chief" : "autonomous" : argv) of
                Right (Command.Chief (Command.SwitchMode command)) ->
                    Just (command.turn, verbatimText command.words, command.replaces)
                _ -> Nothing
            | argv <-
                [ ["on", "go on"]
                , ["on", "--replaces", "3", "--", "- go on"]
                , ["off", "I'm back", "--replaces", "3"]
                , ["on"]
                , ["on", " "]
                , ["on", "go on", "--replaces", "x"]
                , ["on", "go on", "--replace", "3"]
                , ["maybe", "go on"]
                ]
            ]
                `shouldBe` [ Just (Autonomous.On, "go on", Nothing)
                           , Just (Autonomous.On, "- go on", Just 3)
                           , Just (Autonomous.Off, "I'm back", Just 3)
                           , Nothing
                           , Nothing
                           , Nothing
                           , Nothing
                           , Nothing
                           ]

        it "refuses an answer on proof it cannot take, showing the form" $
            traverse
                ( fmap (\failure -> (failure.exit, failure.what, failure.fixes))
                    . refusal
                    . ("answer" :)
                )
                [ ["K52 A", "--quote", "x", "--said", "A"]
                , ["K52", "--other", "both", "--quote", "x"]
                , ["K52", "--park", "later", "--quote", "x"]
                , ["K52 A", "--quote", "x", "--by", "user"]
                , ["K52 A, N7 B", "--quote", "x"]
                , ["K52 A", "--quote", " "]
                , ["K52 A", "--quote", "a\nb"]
                , ["K52 A", "--file", "docs/rules.md"]
                , ["K52 A", "--file", "docs/rules.md", "--said", "A"]
                , ["K52 A", "--quote", "x", "--file", "/etc/passwd"]
                , ["K52 A", "--quote", "x", "--file", "docs/../../rules.md"]
                ]
                `shouldBe` Right
                    [ ( BadInput
                      , what
                      , pure
                            "state answer \"<qid> <option>\" --quote \"<line>\"  # with --file <path> when the line is in a file of the asking run's repo"
                      )
                    | what <-
                        [ "--said"
                        , "--other"
                        , "--park"
                        , "--by"
                        , "several answers"
                        , "--quote"
                        , "--quote"
                        , "--file"
                        , "--file"
                        , "--file /etc/passwd"
                        , "--file docs/../../rules.md"
                        ]
                    ]

        it "refuses an option no answer takes, never taking it as answer words" $
            traverse
                (fmap whatAndFixes . refusal)
                [ ["answer", "r1:1", "--later", "not now"]
                , ["answer", "r1:1", "use", "--json=x y"]
                , ["answer", "r1:1", "--other", "add", "--later"]
                , ["answer", "r1:1", "--parked", "after the release"]
                , ["answer", "r1:1", "--park", "after", "--later"]
                , ["answer", "r1:1", "--", "--later"]
                , ["answer", "--later", "r1:1", "A"]
                , ["answer", "K52 A", "--later", "--said", "A"]
                , ["answer", "K52 A", "--quote", "x", "--plan-sha256", "ab"]
                , ["chief", "answer", "K52", "A", "--later", "--said", "A"]
                ]
                `shouldBe` Right
                    [ ( what
                      , pure
                            "state answer --help  # run the typed command again with the words quoted as one argument that does not open with --"
                      )
                    | what <-
                        [ "--later"
                        , "--json"
                        , "--later"
                        , "--parked"
                        , "--later"
                        , "--later"
                        , "--later"
                        , "--later"
                        , "--plan-sha256"
                        , "--later"
                        ]
                    ]

        it "takes answer words that only look like an option" $
            [ case parse ("answer" : "r1:1" : words') of
                Right (OnRun (Answer _ answer Nothing)) -> Just answer
                _ -> Nothing
            | words' <- [["--later not now"], ["-5"], ["-x"], ["use -f"], ["use --json"]]
            ]
                `shouldBe` map
                    (Just . Chose)
                    ["--later not now", "-5", "-x", "use -f", "use --json"]

        it "still tells a plain answer with no words what is missing" $
            map
                (failureWhat . parse)
                [["answer", "0e0e0e0e:1"], ["answer", "0e0e0e0e:1", "--park"], ["answer"]]
                `shouldBe` [ Just "Missing: <answer>"
                           , Just "Missing: <answer>"
                           , Just "Missing: <qid> <answer>"
                           ]

        it "shows the relayed form in the answer's help" $
            helpOf ["answer", "--help"]
                `shouldSatisfy` Text.isInfixOf "state answer \"K52 A, N7 3\" --said" . Text.unwords . Text.words

        it "takes a stop's reason and the rest as why" $
            case parse ["stop", "blocked", "no", "access"] of
                Right (OnRun (StopRun stop)) -> stop `shouldBe` Stop Blocked "no access"
                _ -> expectationFailure "not a stop"

        it "refuses chief's close as a stop's reason, which no agent gives" $
            case parse ["stop", "closed", "no", "session"] of
                Left refused -> refused `shouldBe` "no stop reason closed"
                Right _ -> expectationFailure "a stop took closed"

        it "takes a void's seq and the rest as why" $
            case (parse ["void", "4", "spawned", "-in", "error"], parse ["void", "four", "why"]) of
                (Right (OnRun (Void n why)), Left refused) -> (n, why, refused) `shouldBe` (4, "spawned -in error", "seq four")
                _ -> expectationFailure "not a void"

        it "takes a move's worktree" $
            case parse ["move", "/work/other"] of
                Right (Move target) -> target `shouldBe` "/work/other"
                _ -> expectationFailure "not a move"

        it "keeps free words that start with a dash, an option it takes aside" $
            case ( parse ["stop", "blocked", "-x", "--force", "failed"]
                 , parse ["ask", "--kind", "Scope", "-v", "or", "--verbose?"]
                 , parse ["answer", "r1:1", "use", "-f", "--by", "user"]
                 ) of
                ( Right (OnRun (StopRun stop))
                    , Right (OnRun (AskOwn _ _ question _))
                    , Right (OnRun (Answer _ answer by))
                    ) ->
                        (stop.why, oneLineText question, answer, by)
                            `shouldBe` ("-x --force failed", "-v or --verbose?", Chose "use -f", Just TheUser)
                _ -> expectationFailure "not a stop, a question and an answer"

        it "takes a question's kind in any case" $
            [ kind
            | typed <- ["design", "DESIGN", "Design"]
            , Right (OnRun (AskOwn kind _ _ _)) <- [parse ["ask", "--kind", typed, "q?"]]
            ]
                `shouldBe` [Design, Design, Design]

        it "refuses an unknown kind, listing the kinds" $
            whatAndWhy
                <$> refusal ["ask", "--kind", "idea", "q?"]
                `shouldBe` Right
                    ("no kind idea", "one of Fact|Pick|Design|Scope|Confirm|Security|Stuck")

        it "takes a ruling's quoted words as one answer, why and cost" $
            case parse
                [ "rule"
                , "r1:1"
                , "--answer"
                , "use Y"
                , "--why"
                , "it is simpler"
                , "--cost"
                , "none"
                ] of
                Right (OnRun (RuleOn qid _ proposal)) ->
                    (qid, oneLineText proposal.answer, oneLineText proposal.why)
                        `shouldBe` ("r1:1", "use Y", "it is simpler")
                _ -> expectationFailure "not a ruling"

        it "refuses a ruling's unquoted words, its fix quoting them" $
            whatAndFixes
                <$> refusal
                    [ "rule"
                    , "r1:1"
                    , "--answer"
                    , "use"
                    , "Y"
                    , "--why"
                    , "it"
                    , "is"
                    , "simpler"
                    , "--cost"
                    , "none"
                    ]
                `shouldBe` Right
                    ( "--answer, --why and --cost"
                    , pure "state rule r1:1 --answer \"<a>\" --why \"<w>\" --cost \"<c>\""
                    )

        it "needs the free words" $
            failureWhat (parse ["override", "review"]) `shouldBe` Just "Missing: <why>"

        it "takes a child's parent run and task" $
            case parse ["init", "--notes", "/n", "--parent", "r1", "--task", "t1"] of
                Right (Init args) ->
                    args.origin
                        `shouldBe` FromParent (Parent (runId "r1") (InFan (Tasked (TaskId "t1"))))
                _ -> expectationFailure "not an init"

        it "takes a run over, reopened only when --reopen says why" $
            [ case parse args of
                Right (InitResume run reopen) -> Just (run, reopen)
                _ -> Nothing
            | args <-
                [ ["init", "--resume", "r1"]
                , ["init", "--resume", "r1", "--reopen", "the plan holds"]
                ]
            ]
                `shouldBe` [Just (runId "r1", Nothing), Just (runId "r1", Just "the plan holds")]

        it "refuses --reopen without --resume" $
            failureWhat (parse ["init", "--reopen", "why"])
                `shouldBe` Just "Missing: --resume <run>"

        it "takes a direct child's parent run, with no task" $
            case parse ["init", "--notes", "/n", "--parent", "r1"] of
                Right (Init args) -> args.origin `shouldBe` FromParent (Parent (runId "r1") Direct)
                _ -> expectationFailure "not an init"

        it "refuses --parent-log: a child names its parent by run id alone" $
            (failureWhat . parse)
                [ "init"
                , "--notes"
                , "/n"
                , "--parent"
                , "r1"
                , "--parent-log"
                , "/p/events.jsonl"
                , "--task"
                , "t1"
                ]
                `shouldBe` Just "Invalid option `--parent-log'"

        it "takes dump with a run id, refusing an event id" $
            (fmap dumped . parse <$> [["dump", "r1"], ["dump", "r1:2"]])
                `shouldBe` [Right (Just (runId "r1")), Left "no run id r1:2"]

        it "takes resume with an optional run id and a --page <n>@<seq>, both from 1" $
            map
                (fmap resumed . parse)
                [ ["resume"]
                , ["resume", "r1", "--page", "2@3"]
                , ["resume", "--page", "0@3"]
                , ["resume", "--page", "2"]
                ]
                `shouldBe` [ Right (Just (Nothing, Nothing))
                           , Right (Just (Just (runId "r1"), Just "2@3"))
                           , Left "--page 0@3"
                           , Left "--page 2"
                           ]

        it
            "takes gap proposed, fixed, wontfix and source to their changes on the gap named"
            $ map
                (fmap changed . parse)
                [ ["gap", "proposed", "r1:4", "--pr", "https://github.com/o/r/pull/8"]
                , ["gap", "fixed", "r1:4", "--pr", "https://github.com/o/r/pull/8"]
                , ["gap", "wontfix", "r1:4", "out", "of", "scope"]
                , ["gap", "source", "r1:4", "code"]
                ]
                `shouldBe` map
                    (Right . Just . (EventRef (runId "r1") 4,))
                    [ Gap.Moves (Gap.Propose (uri "https://github.com/o/r/pull/8"))
                    , Gap.Moves (Gap.Close (Gap.Fixed (uri "https://github.com/o/r/pull/8")))
                    , Gap.Moves (Gap.Close (Gap.WontFix (oneLine "out of scope")))
                    , Gap.Sources Gap.Code
                    ]

        it "refuses a gap source it does not know, naming the ones it takes" $
            failureWhat (parse ["gap", "source", "r1:4", "project"])
                `shouldBe` Just "gap source project"

        it "refuses a notes dir that is relative or holds what a shell reads" $
            map
                (failureWhat . parse . (["init", "--notes"] <>) . pure)
                ["rel/dir", ".", "/a b", "/a;b", "/a$(b)"]
                `shouldBe` [ Just "--notes rel/dir"
                           , Just "--notes ."
                           , Just "--notes /a b"
                           , Just "--notes /a;b"
                           , Just "--notes /a$(b)"
                           ]

        it "keeps a notes dir in one spelling, with no trailing separator" $
            map
                (fmap notesOf . parse . (["init", "--notes"] <>) . pure)
                ["/n/", "/n", "/./n//"]
                `shouldBe` replicate 3 (Right (Just "/n"))

        it "refuses a task with no parent run" $
            failureWhat (initWith ["--task", "t1"])
                `shouldBe` Just "--task without --parent"

        it "takes --pr as a user's round on that PR" $
            map
                (fmap originOf . initWith)
                [[], ["--pr", "https://github.com/o-1/r.x/pull/12"]]
                `shouldBe` [ Right (Just (FromUser OwnPr))
                           , Right (Just (FromUser (RoundOn (Url "https://github.com/o-1/r.x/pull/12"))))
                           ]

        it "takes --child as a caller's run, on its own PR or a round on --pr's" $
            map
                (fmap originOf . initWith . ("--child" :))
                [[], ["--pr", "https://github.com/o/r/pull/3"]]
                `shouldBe` [ Right (Just (FromCaller OwnPr))
                           , Right (Just (FromCaller (RoundOn (Url "https://github.com/o/r/pull/3"))))
                           ]

        it "refuses --child with --parent, its task or both" $
            map
                (failureWhat . initWith . ("--child" :))
                [["--parent", "r1", "--task", "t1"], ["--task", "t1"], ["--parent", "r1"]]
                `shouldBe` replicate 3 (Just "--child with --parent")

        it "refuses a --pr that is no GitHub PR URL, its fix the URL's form" $ do
            let bad =
                    [ "github.com/o/r/pull/1"
                    , "http://github.com/o/r/pull/1"
                    , "https://gitlab.com/o/r/pull/1"
                    , "https://github.com/o/r/issues/1"
                    , "https://github.com/o/r/pull/1/files"
                    , "https://github.com/o/r/pull/"
                    , "https://github.com/o/r/pull/0"
                    , "https://github.com/o/r/pull/01"
                    , "https://github.com/o/r/pull/1x"
                    , "https://github.com/o/r/pull/1?x=1"
                    , "https://github.com/o r/r/pull/1"
                    , "https://github.com//r/pull/1"
                    ]
            map (failureWhat . initWith . ("--pr" :) . pure) bad
                `shouldBe` map (Just . ("--pr " <>)) bad
            (.fixes)
                <$> refusal ["init", "--notes", "/n", "--pr", "https://github.com/o/r/pull/0"]
                `shouldBe` Right
                    (pure "state init --notes <dir> --pr https://github.com/<owner>/<repo>/pull/<n>")

        it "refuses --pr with --parent or its task: a child's PR is its task's" $
            map
                (failureWhat . initWith . (["--pr", "https://github.com/o/r/pull/1"] <>))
                [["--parent", "r1", "--task", "t1"], ["--parent", "r1"], ["--task", "t1"]]
                `shouldBe` replicate 3 (Just "--pr with --parent")

        it "takes a review run's target: a PR by its URL, or a base ref" $
            map
                (fmap flowOf . initWith . (["--flow", "review"] <>))
                [["--pr", "https://github.com/o/r/pull/5"], ["--base", "main"]]
                `shouldBe` [ Right
                                (Just (Just (Reviews Review (ReviewsPr (Url "https://github.com/o/r/pull/5")))))
                           , Right (Just (Just (Reviews Review (ReviewsFrom (Branch "main")))))
                           ]

        it "keeps a review run's PR as its target, not a round on it" $
            originOf
                <$> initWith ["--flow", "review", "--pr", "https://github.com/o/r/pull/5"]
                `shouldBe` Right (Just (FromUser OwnPr))

        it "refuses a review run with no target, or with both" $
            map
                (failureWhat . initWith . (["--flow", "review"] <>))
                [[], ["--pr", "https://github.com/o/r/pull/5", "--base", "main"]]
                `shouldBe` [Just "--flow review", Just "--pr with --base"]

        it "refuses a base on any flow but review" $
            map
                (failureWhat . initWith . (["--base", "main"] <>))
                [[], ["--flow", "10x"], ["--flow", "engineer"]]
                `shouldBe` replicate 3 (Just "--base")

        it "reads --pr on any flow but review as a round, with no review target" $
            flowOf
                <$> initWith ["--flow", "10x", "--pr", "https://github.com/o/r/pull/5"]
                `shouldBe` Right (Just (Just (Leads TenX)))

    describe "argv" $ do
        it "decodes each argument as UTF-8" $
            argvText
                ["record", "gap", "\xc3\xa9t\xc3\xa9 \xe2\x9c\x93 \xe6\x97\xa5\xe6\x9c\xac"]
                `shouldBe` Right ["record", "gap", "été ✓ 日本"]

        it
            "refuses the first argument that is not UTF-8 by its position from 1, not its bytes"
            $ argvText ["record", "a\xff\&b", "\xc3"]
                `shouldBe` Left
                    (Failure BadInput "argument 2" "not UTF-8" (pure "pass each argument as UTF-8"))

        it "decodes any text's UTF-8 bytes back to that text" $ hedgehog $ do
            argv <-
                forAll (Gen.list (Range.linear 0 5) (Gen.text (Range.linear 0 12) Gen.unicode))
            argvText (map encodeUtf8 argv) === Right argv

    describe "a slice's brief" $
        it "is any text with a character that is no space and no line break" $
            hedgehog $ do
                raw <- forAll genWildText
                let shows' = Text.any (\c -> not (isSpace c || breaksLine c)) raw
                cover 20 "a line break in a text that shows" (shows' && Text.any breaksLine raw)
                isRight (parse ["slice", "add", "s1", "--", raw]) === shows'

    describe "failures" $ do
        it "prints what, why and the fix as the analyzer parses them" $
            failureText "record" (Failure BadInput "fuel" "set once" (pure "state show"))
                `shouldBe` "state record: fuel - set once\nfix: state show\n"

        it
            "explains a void that breaks the replay by what breaks, fixing it by voiding the later line first"
            $ whyAndFixes (explainedAt fueled (VoidBreaks 5 StartedTwice (pure 6)))
                `shouldBe` ( "the log without it does not replay: line 6 refuses, started - the run has started already"
                           , pure
                                "state void 6 \"<why>\" && state void 5 \"<why>\"  # the later line that needs it first"
                           )

        it "refuses a void of the started line for good, the run going on" $
            whyAndFixes (explainedAt fueled (StartVoided 0))
                `shouldBe` ( "it is the run's started line: the log without it has no run"
                           , pure "state next  # the run keeps its started line"
                           )

        it
            "fixes a question past the gather's questions by extending, or going back to the gather's pick"
            $ (explainedAt interviewing (OutOfBudget (capOf "Interview questions") 30)).fixes
                `shouldBe` ("state record extend \"<why>\"" :| ["state record interview.asked"])

        it "fixes a researcher past the cap at the research state by extending" $
            (explainedAt researching (OutOfBudget (capOf "Researchers") 5)).fixes
                `shouldBe` ("state record extend \"<why>\"" :| ["state record gather/research.spawned"])

        it "fixes a plan round past the cap by stopping" $
            ( explainedAt
                (planned <> [stepTook ConfirmAdjusted])
                (OutOfBudget (capOf "Plan rounds") 5)
            ).fixes
                `shouldBe` pure "state stop rounds \"<why>\""

        it "fixes a question past the cap by extending, confirming or adjusting" $
            (explainedAt planned (OutOfBudget (capOf "Questions") 10)).fixes
                `shouldBe` ( "state record extend \"<why>\""
                                :| ["state record confirm.adjusted", "state record confirm.confirmed"]
                           )

        it "fixes a re-review past the cap by the loop's exit alone" $
            (explainedAt picking (OutOfBudget (capOf "Re-reviews") 3)).fixes
                `shouldBe` pure
                    "state record pick.final  # with --row, --verdict as it needs"

        it
            "fixes a breakdown refused while agents work by the in-place edit at its own fan-out"
            $ ( explain
                    g
                    Lenient
                    Balanced
                    (At (Place [] (scopePath "a/b") (StateName "breakdown")))
                    (FanRefused (Task.WorkRefused (Work.Busy (TaskId "t1" :| []))))
              ).fixes
                `shouldBe` pure
                    "state override a/b/engineers \"<why>\"  # then edit the breakdown in place: add, change, drop or park a task"

        it "explains an extend where no budget asks the user to go on" $
            (explainedAt fueled NothingToExtend).fixes `shouldBe` pure "state next"

        it "fixes an event with no arrow by the events out of the step the Fuel takes" $
            [ (explain g Lenient fuel (runAt skipping).at (noArrowAt skipping)).fixes
            | fuel <- [Max, Balanced]
            ]
                `shouldBe` [ pure "state record skip_refactor.run"
                           , "state record skip_refactor.run" :| ["state record skip_refactor.skip"]
                           ]

        it
            "fixes an event with no arrow at the gather's pick by its picks, a researcher open or not: a hand-back is no pick"
            $ [ (explainedAt events (noArrowAt events)).fixes
              | events <- [fueled, researched]
              ]
                `shouldBe` replicate
                    2
                    ( "state record gather.enough"
                        :| ["state record gather.interview", "state record gather.research"]
                    )

    describe "input the run refuses" $ do
        it
            "lists the events a gather's pick takes for an unknown one, fixing it by state next among its picks"
            $ (\failure -> (failure.what, failure.why, failure.fixes))
                (unknownEvent g (runAt fueled) "gather.bogus")
                `shouldBe` ( "no event gather.bogus"
                           , "at gather the run takes gather.enough, gather.interview, gather.research, extend"
                           , pure "state next"
                           )

        it "fixes an unknown event by the one event of the step it names" $
            (unknownEvent g (runAt interviewing) "interview.bogus").fixes
                `shouldBe` pure "state record interview.asked"

        it "fixes an unknown event by the only one the run takes" $
            (unknownEvent g (runAt simplifying) "nope").fixes
                `shouldBe` pure "state record simplify_plan.done"

        it "fixes an unknown event matching no step by state next" $
            (unknownEvent g (runAt fueled) "nope").fixes `shouldBe` pure "state next"

        it
            "refuses await_ci.deferred by hand, naming green and red alone, fixed by state next"
            $ (\failure -> (failure.why, failure.fixes))
                (unknownEvent g (runAt awaitingCi) "await_ci.deferred")
                `shouldBe` ( "at await_ci the run takes await_ci.green, await_ci.red"
                           , pure "state next"
                           )

        it "fixes an event with no arrow at await_ci by its green and red alone" $
            (explainedAt awaitingCi (noArrowAt awaitingCi)).fixes
                `shouldBe` "state record await_ci.green"
                    :| ["state record await_ci.red \"<check>\""]

        it "parses no await_ci.deferred: no one records it by hand" $
            recorded ["await_ci.deferred"] `shouldBe` Left "not a record"

        it "lists every event with no run, fixed by the help" $
            ( \failure ->
                ( Text.isPrefixOf
                    "the events are gap, instructed, decision, fact, user_needed, title, research.spawned, "
                    failure.why
                , failure.fixes
                )
            )
                (anyEvent "nope")
                `shouldBe` (True, pure "state help")

        it "refuses a question id that is not open, malformed or not" $
            [ (failure.what, failure.why, failure.fixes)
            | raw <- ["q1", "r1:99"]
            , Left failure <- [openQid (runAt fueled) raw]
            ]
                `shouldBe` [ (what, "no question is open", pure "state pending")
                           | what <- ["question q1", "question r1:99"]
                           ]

    describe "report usage" $ do
        -- The range, run and groups a usage report parses to.
        let reportedUsage argv =
                parse ("report" : "usage" : argv) >>= \case
                    ReportUsage range run groups -> Right (range, run, groups)
                    _ -> Left "not a usage report"
            -- A full time, which reads the same at either end.
            time = parseSince
        it "takes --since and --until, each alone or none, as a range between them" $
            map
                reportedUsage
                [ []
                , ["--since", "2026-12-01T00:00:00Z"]
                , ["--until", "2026-12-02T00:00:00Z"]
                , ["--since", "2026-12-01T00:00:00Z", "--until", "2026-12-02T00:00:00Z"]
                ]
                `shouldBe` map
                    (\range -> Right (range, Nothing, []))
                    [ Between Nothing Nothing
                    , Between (time "2026-12-01T00:00:00Z") Nothing
                    , Between Nothing (time "2026-12-02T00:00:00Z")
                    , Between (time "2026-12-01T00:00:00Z") (time "2026-12-02T00:00:00Z")
                    ]
        it
            "takes a date as that whole UTC day: --since at its start, --until at the next day's"
            $ reportedUsage ["--since", "2026-12-01", "--until", "2026-12-01"]
                `shouldBe` Right
                    ( Between (time "2026-12-01T00:00:00Z") (time "2026-12-02T00:00:00Z")
                    , Nothing
                    , []
                    )
        it "takes a trailing --window of 5h or week" $
            map (\window -> reportedUsage ["--window", window]) ["5h", "week", "day"]
                `shouldBe` [ Right (Trailing FiveHours, Nothing, [])
                           , Right (Trailing Week, Nothing, [])
                           , Left "--window day"
                           ]
        it "refuses --window with --since or --until" $
            map
                (failureWhat . reportedUsage . (["--window", "week"] <>))
                [["--since", "2026-12-01T00:00:00Z"], ["--until", "2026-12-02T00:00:00Z"]]
                `shouldBe` replicate 2 (Just "--window with --since or --until")
        it
            "refuses a time that is neither a date nor an RFC 3339 date-time, saying what is"
            $ map
                (\option -> whatAndWhy <$> refusal ["report", "usage", option, "yesterday"])
                ["--since", "--until"]
                `shouldBe` [ Right
                                ( option <> " yesterday"
                                , "a time is a date, such as 2026-11-27, or an RFC 3339 date-time, such as 2026-11-27T09:00:00Z"
                                )
                           | option <- ["--since", "--until"]
                           ]
        it "groups by --by's comma list in its order, and refuses an unknown group" $
            map
                (\by -> reportedUsage ["--by", by])
                ["effort,model,role,step", "model", "model,run"]
                `shouldBe` [ Right (Between Nothing Nothing, Nothing, [ByEffort, ByModel, ByRole, ByStep])
                           , Right (Between Nothing Nothing, Nothing, [ByModel])
                           , Left "--by model,run"
                           ]
        it "refuses a group named twice, which would be two equal columns" $
            fmap
                whatAndWhy
                (refusal ["report", "usage", "--by", "role,model,role"])
                `shouldBe` Right
                    ( "--by role,model,role"
                    , "role is named twice: each group is one column, named once"
                    )

    describe "report friction" $ do
        let since argv =
                parse ("report" : "friction" : argv) >>= \case
                    ReportFriction from -> Right from
                    _ -> Left "not the friction report"
        it "takes --since, or none for the default window" $
            map since [[], ["--since", "2026-12-01T00:00:00Z"]]
                `shouldBe` [Right Nothing, Right (parseSince "2026-12-01T00:00:00Z")]
        it "refuses a --since that is no RFC 3339 date-time" $
            failureWhat (since ["--since", "3 days"]) `shouldBe` Just "--since 3 days"

    describe "report decisions" $ do
        let form argv =
                parse ("report" : "decisions" : argv) >>= \case
                    ReportDecisions asked -> Right asked
                    _ -> Left "not the decisions report"
            at = "2026-12-01T00:00:00Z"
        it "is the table of a window, or with --run and --pr the block of that run" $
            map
                form
                [[], ["--since", at, "--run", "r7f2"], ["--run", "r7f2", "--pr"]]
                `shouldBe` [ Right (DecisionsTable (Window Nothing Nothing))
                           , Right (DecisionsTable (Window (parseSince at) (Just (runId "r7f2"))))
                           , Right (DecisionsBlock (runId "r7f2"))
                           ]
        it "refuses --pr without --run or with --since, and names the call that works" $
            map
                ( fmap (\failure -> (failure.what, failure.fixes))
                    . refusal
                    . (["report", "decisions"] <>)
                )
                [["--pr"], ["--pr", "--since", at], ["--pr", "--since", at, "--run", "r7f2"]]
                `shouldBe` [ Right (what, pure "state report decisions --run <run> --pr")
                           | what <- ["--pr without --run", "--pr with --since", "--pr with --since"]
                           ]

    describe "a report's --since" $
        it "takes a date as the start of that UTC day" $ do
            let sinceOf argv =
                    parse ("report" : argv) >>= \case
                        Report RunsReport window -> Right window.since
                        ReportGaps window _ _ -> Right window.since
                        _ -> Left "not a report of rows"
            map (\report -> sinceOf [report, "--since", "2026-12-01"]) ["runs", "gaps"]
                `shouldBe` replicate 2 (Right (parseSince "2026-12-01T00:00:00Z"))

    describe "a report's help" $ do
        let says words' report = helpSays ["report", report, "--help"] words'
        it "says a --since date is from the start of that UTC day, on every report" $
            filter
                (not . says "or a date, from the start of that UTC day")
                ["runs", "steps", "signals", "gaps", "feedback", "waits", "usage"]
                `shouldBe` []
        it "says an --until date is that whole UTC day" $
            "usage"
                `shouldSatisfy` says "or a date for that whole UTC day, the end included"

    describe "show <run:seq>" $ do
        it "names the line to show by its run and seq" $
            ( case parse ["show", "r1:4"] of
                Right (ShowStored (LineOf ref Nothing)) -> Right (ref.run, ref.seq)
                Right _ -> Left "not a show"
                Left why -> Left why
            , failureWhat (parse ["show", "r1:"])
            )
                `shouldBe` (Right (runId "r1", 4), Just "line r1:")
        it "refuses a search's options beside it, with the show that runs" $
            [ (\failure -> (failure.exit, failure.fixes))
                <$> refusal ["show", "r1:4", option, "2026-12-01"]
            | option <- ["--find", "--since", "--until"]
            ]
                `shouldBe` replicate 3 (Right (BadInput, pure "state show r1:4"))
        it "refuses a search beside a bad part with the show of its run" $
            ((.fixes) <$> refusal ["show", "r1", "note", "--find", "x"])
                `shouldBe` Right (pure "state show r1")

    describe "show --page" $
        it "is refused where nothing prints in pages, with a show that runs" $
            map
                (\argv -> (.fixes) <$> refusal ("show" : argv <> ["--page", "1@2"]))
                [[], ["--find", "issues"], ["r1"]]
                `shouldBe` map
                    (Right . pure)
                    ["state show", "state show --find \"issues roadmap\"", "state show r1"]

    describe "show --find" $ do
        let searchOf argv =
                parse ("show" : argv) >>= \case
                    Search words' window -> Right (words', window)
                    _ -> Left "not a search"
            refused argv =
                (\failure -> (failure.exit, failure.what, failure.fixes))
                    <$> refusal ("show" : argv)
        it "shows this run without it, as before" $
            (parse ["show"] >>= \case OnRun ShowRun -> Right (); _ -> Left "not this run")
                `shouldBe` Right ()
        it "searches for the words, in the window whose ends are given" $
            [ (NonEmpty.toList (fmap Search.wordText words'), window.since, window.until)
            | argv <-
                [ ["--find", " issues\troadmap "]
                , ["--find", "issues", "--since", "2026-12-01", "--until", "2026-12-01"]
                ]
            , Right (words', window) <- [searchOf argv]
            ]
                `shouldBe` [ (["issues", "roadmap"], Nothing, Nothing)
                           ,
                               ( ["issues"]
                               , parseSince "2026-12-01T00:00:00Z"
                               , parseSince "2026-12-02T00:00:00Z"
                               )
                           ]
        it "refuses --since or --until without it, with a search that runs" $
            map (\option -> refused [option, "2026-12-01"]) ["--since", "--until"]
                `shouldBe` [ Right
                                ( BadInput
                                , option <> " without --find"
                                , pure ("state show --find \"issues roadmap\" " <> option <> " 2026-11-27")
                                )
                           | option <- ["--since", "--until"]
                           ]
        it "refuses a search with no word, exit 2" $
            map (\words' -> refused ["--find", words']) ["", " \t\n", "\NUL"]
                `shouldBe` replicate
                    3
                    ( Right
                        ( BadInput
                        , "--find with no word"
                        , pure "state show --find \"issues roadmap\""
                        )
                    )
        it "refuses a time that does not read, with a search that runs" $
            refused ["--find", "issues", "--until", "yesterday"]
                `shouldBe` Right
                    ( BadInput
                    , "--until yesterday"
                    , pure "state show --find \"issues roadmap\" --until 2026-11-27T09:00:00Z"
                    )
        it "says in its help which part of a date's day each end takes" $
            filter
                (not . helpSays ["show", "--help"])
                [ "or a date, from the start of that UTC day"
                , "or a date for that whole UTC day, the end included"
                ]
                `shouldBe` []

    describe "help" $ do
        it "record's help lists every event the flow's arrows take from a lead" $
            -- An await's edges take no event, nor a fork of child runs', whose child's
            -- init records its spawn; a scoped event is recorded by its step's bare name.
            [ event
            | ((from, event), _) <- Map.toList g.edges
            , leadRecords from.name event
            , isNothing (unrecorded g from)
            , isNothing (childFlowAt g from)
            , not
                (snd (unqualify (eventText event)) `Text.isInfixOf` helpOf ["record", "--help"])
            ]
                `shouldBe` []

        it "is what --help prints" $
            helpOf ["--help"] `shouldBe` help steps

        it "names the run's kinds" $
            help steps `shouldSatisfy` Text.isInfixOf "kinds: Fact|"

        it "of a surplus argument, is the usage of the command it follows" $
            map
                (take 3 . Text.lines . usageError "state" . parseCommand steps)
                [["record", "gather.enough", "nope"], ["show", "r1", "notes", "nope"]]
                `shouldBe` [ ["Invalid argument `nope'", "", "Usage: state record gather.enough"]
                           ,
                               [ "Invalid argument `nope'"
                               , ""
                               , "Usage: state show [<run>|<run:seq> [<decisions|notes|files|agents|events>]]"
                               ]
                           ]

        -- The text a reader sees, pinned whole.
        it "of state" $ golden "usage/state.txt" (help steps)
        it "of an unknown command" $
            golden "usage/state-nope.txt" (usageError "state" (parseCommand steps ["nope"]))
        for_ helpGoldens $ \path ->
            it ("of " <> Text.unpack (Text.unwords ("state" : path))) $
                golden
                    ("usage/" <> Text.unpack (Text.intercalate "-" ("state" : path)) <> "-help.txt")
                    (helpOf (path <> ["--help"]))
        -- @chief@ is hidden from the help above it, so it is named here.
        it "of every other command, at every depth" $
            golden "usage/state-every-help.txt" . foldMap (helpBelow helpOf) $
                [[], ["chief"]]
        it "of an unknown hook" $
            golden "usage/state-hook-bad.txt" (usageError "state-hook" (parseHook ["bad"]))
  where
    -- At the gather, past the root's Fuel; then with a researcher open, at simplify_plan, at confirm, at the refactor's skip and at the fix loop's pick, past the happy path's first steps.
    fueled = [fuelSet Balanced]
    researched = fueled <> take 2 happyPath
    researching = fueled <> [Took mempty (pickOf "gather" "research")]
    interviewing = fueled <> [Took mempty (pickOf "gather" "interview")]
    skipping = fueled <> take 21 happyPath
    simplifying = fueled <> take 9 happyPath
    awaitingCi = fueled <> take 27 happyPath
    planned = fueled <> take 14 happyPath
    picking = fueled <> take 23 happyPath <> [stepTook (ReviewRows sha)]
    -- Why the run of these events refuses, in the engineer's flow at Balanced Fuel.
    explainedAt :: [Event] -> Refusal -> Failure
    explainedAt events = explain g Lenient Balanced (runAt events).at
    -- A clean review recorded where the run of these events takes none.
    noArrowAt :: [Event] -> Refusal
    noArrowAt events = NoEdge (runAt events).at . outcomeEvent . outcome $ ReviewClean sha
    ownOnly :: Text
    ownOnly =
        "--to places only the run's own question; a worker's or a child's is triaged here"
    whatAndWhy :: Failure -> (Text, Text)
    whatAndWhy failure = (failure.what, failure.why)
    whatAndFixes :: Failure -> (Text, NonEmpty Text)
    whatAndFixes failure = (failure.what, failure.fixes)
    whyAndFixes :: Failure -> (Text, NonEmpty Text)
    whyAndFixes failure = (failure.why, failure.fixes)
    -- The engineer's cap of this meter.
    capOf :: Text -> Cap
    capOf meter = case [cap | cap <- Map.elems g.caps, someMeterName cap.meter == meter] of
        [cap] -> cap
        caps -> error ("no single cap of " <> show meter <> ": " <> show caps)
    -- The commands whose help has its own golden.
    helpGoldens :: [[Text]]
    helpGoldens =
        [ ["record"]
        , ["rule"]
        , ["report"]
        , ["handover"]
        , ["retier"]
        , ["report", "usage"]
        , ["report", "friction"]
        , ["report", "decisions"]
        , ["brief"]
        , ["task"]
        , ["task", "add"]
        , ["task", "change"]
        , ["roadmap"]
        , ["roadmap", "add"]
        , ["roadmap", "change"]
        , ["roadmap", "take"]
        , ["chief", "roadmap"]
        , ["chief", "roadmap", "draft"]
        , ["chief", "roadmap", "park"]
        , ["chief", "roadmap", "retry"]
        , ["chief", "roadmap", "leave-open"]
        , ["chief", "roadmap", "deploy"]
        , ["chief", "start"]
        , ["chief", "start", "item"]
        , ["slice"]
        , ["slice", "add"]
        , ["slice", "change"]
        , ["requirement"]
        , ["requirement", "add"]
        , ["reviewers"]
        ]
    -- The help of this command, then of each one below it, each under the line that asks for it. One with its own golden is left out.
    helpBelow :: ([Text] -> Text) -> [Text] -> Text
    helpBelow helpOf path =
        own
            <> foldMap (helpBelow helpOf . (path <>) . pure) (commandsIn text)
      where
        own
            | path `elem` [] : helpGoldens = ""
            | otherwise = "$ " <> Text.unwords ("state" : asked) <> "\n" <> text <> "\n"
        asked = path <> ["--help"]
        text = helpOf asked
    -- The names under a help's @Available commands:@: indented by two, a wrapped description further.
    commandsIn :: Text -> [Text]
    commandsIn help' =
        [ name
        | line <-
            takeWhile (/= "") . drop 1 . dropWhile (/= "Available commands:") . Text.lines $
                help'
        , Just rest <- [Text.stripPrefix "  " line]
        , not (" " `Text.isPrefixOf` rest)
        , name <- take 1 (Text.words rest)
        ]
    -- optparse's text: help asked for on the right, a usage error on the left.
    usage :: String -> Usage -> Either Text Text
    usage program (Usage failure) = case Optparse.renderFailure failure program of
        (text, ExitSuccess) -> Right (optparseText text)
        (text, ExitFailure _) -> Left (optparseText text)
    usageError :: String -> Either Usage a -> Text
    usageError program = \case
        Left said -> fromLeft "no usage error" (usage program said)
        Right _ -> "no usage error"
    -- A command's tier, and a note's text.
    tieredText :: Command -> (Maybe Item.Tier, Maybe Text)
    tieredText = \case
        OnRun (NoteOn _ text _ tier) -> (Just tier, Just text)
        Register _ _ _ _ tier -> (Just tier, Nothing)
        OnRun (Record (Plain (OfNote (Retiered 7 (Ranked tier BySorting))))) -> (Just tier, Nothing)
        _ -> (Nothing, Nothing)
    -- A fix line's argv: its words past @state@, its comment cut. Holds for
    -- words printed bare, as these tests' are.
    fixArgv :: Text -> [Text]
    fixArgv = drop 1 . Text.words . fst . Text.breakOn "  #"
    failureWhat :: Either Text a -> Maybe Text
    failureWhat = either Just (const Nothing)
    originOf :: Command -> Maybe Origin
    originOf = fmap (.origin) . initArgs
    dumped :: Command -> Maybe RunId
    dumped = \case
        Dump run -> Just run
        _ -> Nothing
    changed :: Command -> Maybe (EventRef, Gap.GapChange)
    changed = \case
        ChangeGap ref change -> Just (ref, change)
        _ -> Nothing
    resumed :: Command -> Maybe (Maybe RunId, Maybe Text)
    resumed = \case
        Resume run cursor -> Just (run, cursorText <$> cursor)
        _ -> Nothing
    goalOf :: Command -> Maybe Text
    goalOf = initArgs >=> fmap verbatimText . (.goal)
    labelled :: Either Text Command -> Either Text (Set RunLabel)
    labelled parsed =
        parsed >>= \case
            OnRun (NoteOn _ _ labels _) -> Right labels
            OnRun (AskOwn _ _ _ labels) -> Right labels
            OnRun (AskFrom _ _ _ labels) -> Right labels
            Register _ _ _ labels _ -> Right labels
            _ -> Left "not a labelled command"
    registered ::
        Either Text Command -> Either Text (Location FilePath, Maybe Natural)
    registered parsed =
        parsed >>= \case
            Register location from _ _ _ -> Right (location, from)
            _ -> Left "not a register"
    handedOver :: Either Text Command -> Either Text Handover
    handedOver = fmap fst . handover
    reviewOf :: Either Text Command -> Either Text Review
    reviewOf = fmap snd . handover
    handover :: Either Text Command -> Either Text (Handover, Review)
    handover parsed =
        parsed >>= \case
            HandOver given review -> Right (given, review)
            _ -> Left "not a handover"
    flowOf :: Command -> Maybe (Maybe RunFlow)
    flowOf = fmap (.flow) . initArgs
    notesOf :: Command -> Maybe FilePath
    notesOf = fmap (shellPathText . (.notes)) . initArgs
    initArgs :: Command -> Maybe InitArgs
    initArgs = \case
        Init args -> Just args
        _ -> Nothing

-- | The finding 1.G1.1 kept as major, in this category.
keptMajor :: Review.Category -> (Review.FindingId, Review.Decision)
keptMajor = (Review.findingId "1.G1.1",) . Review.Kept Review.Major

-- | A discard of this round's finding, with no note.
discarded :: Review.DiscardReason -> Review.Decision
discarded = Review.Dropped . discardedFor

-- | A drop for a discard reason, with no note.
discardedFor :: Review.DiscardReason -> Review.DropReason
discardedFor reason = Review.Discarded (Review.Discard reason Nothing)

-- | Each category's form after a keep's severity, and the category it reads as.
categories :: [(Text, Review.Category)]
categories =
    [ ("bug:confirmed", Review.Bug Review.Confirmed)
    , ("bug:potential", Review.Bug Review.Potential)
    , ("security:potential", Review.Security Review.Potential Nothing)
    ,
        ( "security:confirmed:CWE-79"
        , Review.Security Review.Confirmed (Review.cweIdFrom 79)
        )
    , ("data_integrity:potential", Review.DataIntegrity Review.Potential)
    , ("requirement:R2", Review.Requirement (requirementId 2))
    , ("performance", Review.Performance)
    , ("design", Review.Design)
    , ("rule:docs/rules.md", Review.Rule (Review.path "docs/rules.md"))
    , ("tests", Review.TestGap)
    , ("other", Review.Other)
    ]

-- | Each drop reason's form after @dropped:@, and the reason it reads as.
reasons :: [(Text, Review.DropReason)]
reasons =
    [
        ( "duplicate:2.blockers.1"
        , discardedFor (Review.Duplicate (Review.findingId "2.blockers.1"))
        )
    ,
        ( "false_positive:src/Api.hs:12"
        , discardedFor (Review.FalsePositive (Review.path "src/Api.hs") (Review.line 12))
        )
    , ("outside_diff", discardedFor Review.OutsideDiff)
    ,
        ( "disputed:a style call: no harm"
        , discardedFor (Review.Disputed (knownNonBlank "a style call: no harm"))
        )
    , ("fixed", Review.Fixed)
    , ("refuted", Review.Refuted)
    ]

-- | Decisions after the @=@ that read as none.
malformed :: [Text]
malformed =
    [ "gone"
    , "kept:huge:other"
    , "kept:minor"
    , "kept:minor:"
    , "kept:minor:bug"
    , "kept:minor:bug:sure"
    , "kept:minor:design:clean"
    , "kept:minor:security:confirmed:79"
    , "kept:minor:requirement:2"
    , "kept:minor:rule:"
    , "dropped:stale"
    , "dropped:duplicate"
    , "dropped:duplicate:F1"
    , "dropped:false_positive:src/Api.hs"
    , "dropped:false_positive:src/Api.hs:0"
    , "dropped:disputed:"
    , "dropped:disputed: "
    , "dropped:outside_diff:far"
    , "dropped:fixed:since"
    ]
