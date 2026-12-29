module Processes.Handbacks.Logic.TypingSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Engine.Graph.Flow (scopePath)
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Event qualified as Event (EngineEvent (..))
import Engine.Run.Stored.Span qualified as Event (
    Checkout (..),
    Harness (..),
    SpanEnding (..),
    SpanOrigin (..),
    SpanStart (..),
    TokenWord (..),
    Told (..),
 )
import Facts.Delivery.Api (Outcome (..))
import Facts.Gaps.Api (Gap (..), GapArea (..), GapEvent (Gapped))
import Facts.Gaps.Testlib.GapGen (gapText)
import Facts.Planning.Api (Outcome (..))
import Facts.Questions.Api (
    Asker (..),
    Asking (..),
    Kind (..),
    Question (..),
    QuestionEvent (Asked),
 )
import Facts.Review.Api (Outcome (..))
import Facts.Workgraph.Api (
    Outcome (..),
    Slice (..),
    SliceEnding (..),
    SliceMove (..),
    WorkgraphEvent (SliceAdded, SliceChanged, SliceMoved),
 )
import Facts.Workgraph.Api qualified as Slice (SliceJob (..))
import Facts.Workgraph.Testlib.SliceGen (sliceOf)
import Processes.Handbacks.Data.Derived.Handback (Typed (..))
import Processes.Handbacks.Data.Stored.Refusal (Refusal (..))
import Processes.Handbacks.Logic.Refusal (refusalText)
import Processes.Handbacks.Logic.TokenLine (handbackEnding)
import Processes.Handbacks.Logic.Typing (typeHandback)
import Processes.Handbacks.Testlib.Fixtures (next, parsed, typedFrom)
import Run.Catalog (outcome)
import Run.Event (
    Event (OfEngine, OfGap, OfQuestion, OfWorkgraph, Took),
    stepTook,
    tookIn,
 )
import Run.Testlib.LogLines (fuelSet)
import Run.Testlib.RunGen (g, happyPath, loadSteps, loadStepsWith, runAt)
import Shared.Stored.Fuel (Area (..), Fuel (Balanced))
import Shared.Stored.Id (AgentId (..))
import Shared.Stored.Problem qualified as Problem
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (
    Commit (..),
    Label (..),
    Picks (..),
    Sha (..),
 )
import Shared.Testlib.Spelled (oneLine, run, runId, sliceId, titled)
import Shared.Testlib.TaskFixtures (sha)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Processes.Handbacks.Logic.Typing" . describe "typeHandback" $ do
    steps <- runIO loadSteps
    let typedOn = typedFrom Nothing steps
        typed = typedOn (Just s1)

    it
        "types an implementer's READY as its slice's version done, not implement.done"
        $ typed atImplement "implementer" "READY built\nBrief: v1"
            `shouldBe` Right (Typed [slicesEnd 1 BriefDone] Nothing)

    it
        "reads a hand-back with no Brief: line as for the version its worker was briefed at"
        $ typed atImplementV2 "implementer" "READY built"
            `shouldBe` Right (Typed [slicesEnd 1 BriefDone] Nothing)

    it
        "reads a hand-back for an older version as that version's, not the live one's"
        $ typed atImplementV2 "implementer" "READY built\nBrief: v1"
            `shouldBe` Right (Typed [slicesEnd 1 BriefDone] Nothing)

    it
        "reads a Remaining: line, or a question, as handed over unfinished, whatever line 1 says"
        $ map
            (fmap (.events) . typed atImplement "implementer")
            ["READY half of it\nRemaining: the parser", "AWAIT ci https://pr/1"]
            `shouldBe` replicate 2 (Right [slicesEnd 1 BriefHandedOver])

    it "reads a READY whose Remaining: line says none as the version done" $
        map
            (fmap (.events) . typed atImplement "implementer")
            ["READY done\nRemaining: none.", "READY done\nRemaining: Nothing; all built"]
            `shouldBe` replicate 2 (Right [slicesEnd 1 BriefDone])

    it "reads an empty Remaining: line with a list below as handed over unfinished" $
        (.events)
            <$> typed
                atImplement
                "implementer"
                "READY half\nRemaining:\n- the parser\n- its test"
            `shouldBe` Right [slicesEnd 1 BriefHandedOver]

    it "reads FAILED as the version failed" $
        (.events) <$> typed atImplement "implementer" "FAILED tests red"
            `shouldBe` Right
                [ OfEngine
                    (Event.WorkerHandedBack (AgentRole "implementer") (oneLine "FAILED tests red"))
                , slicesEnd 1 BriefFailed
                ]

    it "ends its slice on a READY by a role in the implementer's family" $ do
        builders <- loadStepsWith (Map.singleton "builder" "implementer")
        typedFrom
            Nothing
            builders
            (Just s1)
            atImplement
            "builder"
            "READY built\nBrief: v1"
            `shouldBe` Right (Typed [slicesEnd 1 BriefDone] Nothing)

    it "refuses an implementer's hand-back that names no slice" $
        typedOn Nothing atImplement "implementer" "READY built" `shouldSatisfy` isLeft

    it
        "records no implement.done on an implementer's READY while another's slice is still at work (gap 194)"
        $ (\result -> implementDone `elem` result.events)
            <$> typed twoImplementing "implementer" "READY built\nBrief: v1"
            `shouldBe` Right False

    it
        "takes a fixer's hand-back that names no slice at the fixers' await, ending none"
        $ typedOn Nothing atFixSliced "fixer" "READY fixed"
            `shouldBe` Right (Typed [] Nothing)

    it "refuses a fixer's hand-back at the fix, a join the lead records" $
        typedOn Nothing atFix "fixer" "READY fixed"
            `shouldBe` Left (Why "fix runs inline, not by fixer")

    it
        "ends a fix slice's worker on its fixer's hand-back, keeping its Touches line"
        $ map
            (fmap (.events) . typedOn (Just s2) atFixSliced "fixer")
            ["READY fixed\nTouches: auth", "READY fixed"]
            `shouldBe` [ Right
                            [OfWorkgraph (SliceMoved s2 (WorkerEnded 1 BriefDone (Set.singleton Auth)))]
                       , Right [OfWorkgraph (SliceMoved s2 (WorkerEnded 1 BriefDone Set.empty))]
                       ]

    it "refuses a slice's hand-back by a role its job does not take" $
        ( typed atFixSliced "fixer" "READY fixed"
        , typedOn (Just s1) atImplementFix "implementer" "READY built"
        )
            `shouldBe` ( Left
                            ( Why
                                "slice s1 is worked by its implementer: state handback implementer --slice s1"
                            )
                       , Left (Why "slice s1 is worked by its fixer: state handback fixer --slice s1")
                       )

    it
        "ends no span for a hand-back by a known agent, whose span ends through its link"
        $ (\result -> [ended | ended@(OfEngine Event.SpanEnded {}) <- result.events])
            <$> typedFrom (Just (AgentId "a1")) steps Nothing fixing "fixer" "READY fixed"
            `shouldBe` Right []

    it
        "ends the oldest open span of the role by the hand-back's token, with the hand-back in full"
        $ do
            let ending message =
                    (\result -> [end | OfEngine (Event.SpanEnded _ end _ _) <- result.events])
                        <$> typedOn Nothing fixing "fixer" message
            map ending ["READY fixed", "BLOCKED no access\nmore"]
                `shouldBe` [ Right [Event.WithHandback (Event.Told Event.ReadyWord) "READY fixed"]
                           , Right
                                [Event.WithHandback (Event.Told Event.BlockedWord) "BLOCKED no access\nmore"]
                           ]

    it "ends a span by a tokenless report, a review-lead's table, as ready" $
        handbackEnding Nothing "| # | Severity |"
            `shouldBe` Event.WithHandback (Event.Told Event.ReadyWord) "| # | Severity |"

    it "refuses a READY from a role that does not run the step" $
        typed atImplement "fixer" "READY fixed" `shouldSatisfy` isLeft

    it "types a review-lead's report as re_review.rows at its reviewed head" $
        typed
            atReReview
            "review-lead"
            "| # | Severity | What |\n\nReviewed head: 9f8e7d6"
            `shouldBe` Right (Typed [stepTook (ReReviewRows (Sha "9f8e7d6"))] Nothing)

    it "refuses a review-lead's report with no reviewed head" $
        typed atReReview "review-lead" "| # | Severity | What |" `shouldSatisfy` isLeft

    it "refuses a line 1 with no token from any other role" $
        typed atImplement "implementer" "built it" `shouldBe` Left NoToken

    it "records a pr-simplifier's tokenless hand-back done on its Simplified: line" $
        map
            (typed atSimplifyPr "pr-simplifier")
            ["Simplified: 9f8e7d6", "Cut the body to the facts.\nSimplified: 9f8e7d6"]
            `shouldBe` replicate 2 (Right (Typed [stepTook (SimplifyPrDone (Sha "9f8e7d6"))] Nothing))

    it "refuses a pr-simplifier's tokenless hand-back with no Simplified: line" $
        typed atSimplifyPr "pr-simplifier" "Cut the body to the facts."
            `shouldBe` Left NoToken

    it
        "closes a researcher's child at the gather on its report, which opens with no token"
        $ typed atGather "researcher" "The Index, ranked\n1. src/State.hs:12"
            `shouldBe` Right (Typed [tookIn (scopePath "gather") ResearchHandedBack] Nothing)

    it
        "records each refine pass done on its runner's findings, which open with no token"
        $ [ typed (atEvent n) role findings
          | (n, role) <-
                [ (9, "simplify-plan")
                , (10, "generalizer")
                , (11, "standards-plan")
                , (12, "align-plan")
                ]
          ]
            `shouldBe` [ Right (Typed [stepTook SimplifyPlanDone] Nothing)
                       , Right (Typed [stepTook GeneralizePlanDone] Nothing)
                       , Right (Typed [stepTook StandardsPlanDone] Nothing)
                       , Right (Typed [stepTook AlignPlanDone] Nothing)
                       ]

    it "records a refine pass done on a NEEDS_DECISION, then triages its decision" $
        typed (atEvent 11) "standards-plan" "NEEDS_DECISION keep both?"
            `shouldBe` Right
                ( Typed
                    [ stepTook StandardsPlanDone
                    , saysOf "standards-plan" "NEEDS_DECISION keep both?"
                    ]
                    (Just (oneLine "NEEDS_DECISION keep both?"))
                )

    it "leaves a review-lead's NEEDS_DECISION with no reviewed head to triage alone" $
        typed atReReview "review-lead" "NEEDS_DECISION which rows?"
            `shouldBe` Right
                ( Typed
                    [saysOf "review-lead" "NEEDS_DECISION which rows?"]
                    (Just (oneLine "NEEDS_DECISION which rows?"))
                )

    it "leaves a refine pass's BLOCKED to triage alone" $
        typed (atEvent 11) "standards-plan" "BLOCKED no access"
            `shouldBe` Right
                ( Typed
                    [saysOf "standards-plan" "BLOCKED no access"]
                    (Just (oneLine "BLOCKED no access"))
                )

    it "refuses a refine pass's findings from a role that does not run it" $
        typed (atEvent 12) "researcher" findings `shouldSatisfy` isLeft

    it "asks a stuck question under the id of the line that asks it" $
        typed atImplement "implementer" "NEEDS_DECISION stuck: the same test fails"
            `shouldBe` Right
                ( Typed
                    [stuckAsked "the same test fails", slicesEnd 1 BriefHandedOver]
                    Nothing
                )

    it
        "asks a forked worker's stuck question under its line's id, after the line closing its child"
        $ fmap
            (\typed' -> [asking.question.qid | OfQuestion (Asked asking _) <- typed'.events])
            (typed atGather "researcher" "NEEDS_DECISION stuck: two sources disagree")
            `shouldBe` Right [QId run 8]

    it "asks a typed question as the child run that sent it" $
        typed atImplement "engineer" "NEEDS_DECISION Design c1:2: which store?\nRun: c1"
            `shouldBe` Right
                ( Typed
                    [ OfQuestion
                        ( Asked
                            ( Asking
                                (Question (QId (runId "c1") 2) Design (oneLine "which store?"))
                                slicesAwait
                                (ChildRun (runId "c1"))
                            )
                            mempty
                        )
                    ]
                    Nothing
                )

    it "leaves BLOCKED to the run to triage, recording it as the worker's" $
        typed atImplement "implementer" "BLOCKED no access"
            `shouldBe` Right
                ( Typed
                    [saysOf "implementer" "BLOCKED no access", slicesEnd 1 BriefFailed]
                    (Just (oneLine "BLOCKED no access"))
                )

    it "records a stuck question as asked by the worker, where it is" $
        typed atImplement "implementer" "NEEDS_DECISION stuck: two stores"
            `shouldBe` Right
                (Typed [stuckAsked "two stores", slicesEnd 1 BriefHandedOver] Nothing)

    it
        "keeps a question's qid when its hand-back names gaps, each well-formed one met at the step it closes"
        $ fmap
            ( \typed' ->
                ( [asking.question.qid | OfQuestion (Asked asking _) <- typed'.events]
                , [(gap.text, gap.area) | OfGap (Gapped gap) <- typed'.events]
                )
            )
            ( typed
                atImplement
                "implementer"
                "NEEDS_DECISION stuck: two stores\nGap: harness tool papercut slow grep\nGap: setup ci slowdown flaky runner"
            )
            `shouldBe` Right
                ( [QId run 7]
                ,
                    [ (gapText "slow grep", GapArea (oneLine "implement_slice"))
                    , (gapText "flaky runner", GapArea (oneLine "implement_slice"))
                    ]
                )

    it
        "accepts a hand-back with a malformed or sourceless Gap: line, logging no gap for it"
        $ fmap
            (\typed' -> [gap.text | OfGap (Gapped gap) <- typed'.events])
            ( typed
                atImplement
                "implementer"
                "NEEDS_DECISION stuck: two stores\nGap: harness tool papercut slow grep\nGap: tool papercut no source\nGap: odd words"
            )
            `shouldBe` Right [gapText "slow grep"]

    it "leaves a plan found wrong to the run to triage" $
        typedOn Nothing atFix "fixer" "NEEDS_DECISION plan wrong: no such table"
            `shouldBe` Right
                ( Typed
                    [saysOf "fixer" "NEEDS_DECISION plan wrong: no such table"]
                    (Just (oneLine "NEEDS_DECISION plan wrong: no such table"))
                )

    it "refuses a worker's AWAIT of a handover" $
        typedOn Nothing atFix "fixer" "AWAIT handover crash"
            `shouldBe` Left (NotAwaitable "handover" Nothing)

    it "refuses a role that runs no step, at each step of a run, naming who runs it" $
        nubOrd
            [ either refusalText (const "taken") (typedOn Nothing at "nobody" "READY")
            | at <- alongTheRun
            ]
            `shouldBe` [ "fuel runs inline, not by nobody"
                       , "gather runs inline, not by nobody"
                       , "research is run by researcher, not nobody"
                       , "notes runs inline, not by nobody"
                       , "the run is at no step a subagent runs"
                       , "plan runs inline, not by nobody"
                       , "simplify_plan is run by simplify-plan, not nobody"
                       , "generalize_plan is run by generalizer, not nobody"
                       , "standards_plan is run by standards-plan, not nobody"
                       , "align_plan is run by align-plan, not nobody"
                       , "present runs inline, not by nobody"
                       , "confirm runs inline, not by nobody"
                       , "draft runs inline, not by nobody"
                       , "slice runs inline, not by nobody"
                       , "implement_slice is run by implementer, not nobody"
                       , "refactor is run by refactorer, not nobody"
                       , "describe is run by pr-describer, not nobody"
                       , "simplify_pr is run by pr-simplifier, not nobody"
                       , "await_ci runs inline, not by nobody"
                       , "ready runs inline, not by nobody"
                       , "gaps runs inline, not by nobody"
                       ]

    it "records a worker's question alone at every step of a run it does not run" $
        [ typedOn Nothing at "nobody" "NEEDS_DECISION Design c1:2: which store?"
        | at <- alongTheRun
        ]
            `shouldBe` [ Right
                            ( Typed
                                [ OfQuestion
                                    ( Asked
                                        ( Asking
                                            (Question (QId (runId "c1") 2) Design (oneLine "which store?"))
                                            (StateName at)
                                            (Subagent (AgentRole "nobody"))
                                        )
                                        mempty
                                    )
                                ]
                                Nothing
                            )
                       | at <-
                            [ "fuel"
                            , "gather"
                            , "gather/research"
                            , "gather"
                            , "gather"
                            , "gather/notes"
                            , "skip_derisk"
                            , "derisk/notes"
                            , "plan"
                            , "skip_refine"
                            , "simplify_plan"
                            , "generalize_plan"
                            , "standards_plan"
                            , "align_plan"
                            , "present"
                            , "confirm"
                            , "draft"
                            , "slice"
                            , "slice"
                            , "implementers"
                            , "implementers"
                            , "implementers"
                            , "skip_refactor"
                            , "refactor"
                            , "spawn_review"
                            , "describe"
                            , "skip_polish"
                            , "simplify_pr"
                            , "await_ci"
                            , "ready"
                            , "gaps"
                            , "out"
                            ]
                       ]

    it
        "records the steps a worker ends at the worktree's HEAD, and refuses them with none"
        $ [ typeHandback
                steps
                g
                (before done)
                worktreeHead
                next
                (AgentRole role)
                Nothing
                Nothing
                "READY"
                (parsed "READY")
          | (role, done) <- atHead
          , worktreeHead <- [Just sha, Nothing]
          ]
            `shouldBe` concat
                [ [Right (Typed [done] Nothing), Left (Why "no HEAD (run it in the worktree)")]
                | (_, done) <- atHead
                ]
  where
    -- A run at its Fuel, at each step of the happy path, then at its end.
    alongTheRun = runAt [] : map atEvent [0 .. length happyPath]
    -- The run at its Fuel after these events.
    fuelled events = runAt (fuelSet Balanced : events)
    -- The happy path's first events, then these.
    after n events = fuelled (take n happyPath <> events)
    atEvent n = after n []
    -- The happy path up to this event.
    before done = fuelled (takeWhile (/= done) happyPath)
    atHead =
        [ ("refactorer", stepTook (RefactorDone sha))
        , ("pr-describer", stepTook (DescribeDone sha))
        ]
    atGather = atEvent 2
    findings = "| Concern | Finding | Change | Source | Confidence |"
    -- At the slices' await, slice s1's implementer at work.
    atImplement = atEvent 19
    -- At the slices' await, s1's brief changed while its implementer works on version 1.
    atImplementV2 =
        after
            19
            [OfWorkgraph (SliceChanged (Slice s1 [] (titled "a new brief") Slice.Builds))]
    -- At the slices' await, two implementers at work, one per slice of the plan.
    twoImplementing =
        after
            16
            [ OfWorkgraph (SliceAdded (sliceOf "s1" []))
            , OfWorkgraph (SliceAdded (sliceOf "s2" []))
            , stepTook SliceDone
            , OfWorkgraph (SliceMoved s1 (WorkerSent 1))
            , OfWorkgraph (SliceMoved s2 (WorkerSent 1))
            ]
    -- At the slices' await, slice s1 a fix slice with its worker sent.
    atImplementFix =
        after
            16
            [ OfWorkgraph (SliceAdded (fixSlice s1))
            , stepTook SliceDone
            , OfWorkgraph (SliceMoved s1 (WorkerSent 1))
            ]
    -- This role's worker handed back this line 1.
    saysOf role = (OfEngine . Event.WorkerHandedBack (AgentRole role)) . oneLine
    -- The implementer's stuck question, under the id of the run's next line.
    stuckAsked text =
        OfQuestion
            ( Asked
                ( Asking
                    (Question (QId run 7) Stuck (oneLine text))
                    slicesAwait
                    (Subagent (AgentRole "implementer"))
                )
                mempty
            )
    -- At the fixers' await: the pick drew fix slice s2, its worker sent.
    atFixSliced = runAt fixSliced
    fixSliced =
        picked [OfWorkgraph (SliceAdded (fixSlice s2))]
            <> [OfWorkgraph (SliceMoved s2 (WorkerSent 1))]
    fixSlice slice = Slice slice [] (titled "fix A") (Slice.Fixes (Problem.Row (Label "A") :| []))
    s1 = sliceId "s1"
    s2 = sliceId "s2"
    slicesEnd version ending = OfWorkgraph (SliceMoved s1 (WorkerEnded version ending Set.empty))
    implementDone =
        stepTook (ImplementDone (Commit sha (Set.fromList [minBound .. maxBound])))
    atReReview = runAt (fixEvents <> [stepTook (FixDone (Commit sha Set.empty))])
    atSimplifyPr = before (stepTook (SimplifyPrDone sha))
    -- At the fix: a pick that drew no fix slice passes the fixers' await at once.
    atFix = runAt fixEvents
    -- At the fixers' await, a fixer at work: its span open.
    fixing =
        runAt
            ( fixSliced
                <> [ OfEngine
                        ( Event.SpanStarted
                            ( Event.SpanStart
                                (AgentRole "fixer")
                                (AgentRole "fixer")
                                (Event.Harness "claude-code")
                                "fix_slice"
                                Nothing
                                Nothing
                                Nothing
                                Event.NoRepo
                                Event.Fresh
                            )
                        )
                   ]
            )
    fixEvents = picked []
    -- A review with rows, the fix slices the pick draws, then the pick.
    picked drawn =
        fuelSet Balanced
            : take 23 happyPath
                <> [Took mempty (outcome (ReviewRows sha))]
                <> drawn
                <> [Took mempty (outcome (PickLoop (Picks Set.empty Map.empty)))]
    slicesAwait = StateName "implementers"
