{- | In-flight logs, as rows a kernel stored, replay to the same run: what
@state show@, @state next@ and @state resume@ print of each is pinned. The
rows are fixed text written once (@state dump@'s JSON Lines), so the test
reads old bytes through the store's decode path, never a re-encode by this
kernel.
-}
module App.ReplaySpec (spec) where

import App.Next (advise, nothingRead)
import App.Projections qualified as Registry
import App.Resume qualified as Resume
import App.ReviewReport qualified as Report
import App.Show (showRun)
import App.Store.Context qualified as Context
import App.Store.Log (Logged (..), loggedUntil)
import App.Store.Runs qualified as Runs
import App.Testlib.AdviceLint (lint)
import App.Testlib.Printed (printed)
import App.Testlib.ReviewReport.Fixtures (reviewFacts)
import App.Testlib.World qualified as World
import Control.Monad ((<=<))
import Data.Aeson (Value, eitherDecodeStrictText, encode, withObject, (.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor qualified as Bifunctor
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as Text
import Engine.Graph.Graph (Node (Out), OpenGraph)
import Engine.Graph.Step (StateName (..), eventText)
import Engine.Plan.Work qualified as Work
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Projection (Projection (..))
import Engine.Store.Table (Table (..))
import Engine.Store.Table qualified as Table
import Engine.Store.Upcast (shipped)
import Facts.Delivery.Data.Stored.Step.Ship (Outcome (GapsDone))
import Facts.Review.Api (ReviewEvent (FindingVerified))
import Facts.Review.Api qualified as Post
import Facts.Review.Data.Stored.Finding qualified as Finding
import Facts.Review.Data.Stored.Reviewer (Lane (ScreamLane), ReviewerId (..))
import Facts.Review.Data.Stored.Slot (Placed (..), Slot (..))
import Facts.Review.Data.Stored.Step.Review (Outcome (PickFinal))
import Facts.Review.Data.Stored.Verification qualified as Verification (
    Evidence (..),
    FixVerdict (..),
    Verification (..),
 )
import Facts.Review.Logic.Evolve qualified as Reviewer
import Facts.Review.Logic.Log qualified as Log
import Facts.Review.Testlib.Fixtures (findingId, prUrl, text)
import Facts.Review.Testlib.Fixtures qualified as Fixtures
import Facts.Roadmap.Api (emptyRoadmap)
import Facts.Workgraph.View.Table qualified as Tasks
import Processes.Handover.Api (utf8Bytes)
import Run.Event (Envelope (..), Event (OfReview), eventType, stepTook)
import Run.Fold (replay, replayLenient)
import Run.Lifecycle (Standing (RunActive, RunFinished))
import Run.State (
    Refusal (NoEdge),
    RunState (..),
    autonomousNow,
    nodeName,
    standingOf,
 )
import Run.Table (Steps)
import Run.Testlib.Projected (inserted)
import Run.Testlib.RunGen (
    architectGraph,
    g,
    loadSteps,
    replayedOn,
    reviewGraph,
    tenXGraph,
 )
import Shared.Show (jsonText)
import Shared.Stored.Fuel (Fuel (Max))
import Shared.Stored.Quote qualified as Verification (Quote (..))
import Shared.Stored.StepArtifact (Picks (..))
import Shared.Testlib.Golden (golden)
import Shared.Testlib.Spelled (shardId)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldNotBe)

spec :: Spec
spec = describe "an in-flight log, as stored" $ do
    steps <- runIO loadSteps
    {- Written by the kernel of the fan-out ("State.Run.Fan"), never since: a
    breakdown of six tasks, a stacked one rebased once its base merged, one
    merged, one in CI with a held wake acted on and one still held, one in
    review, one in a round and respawned, one parked, one added, then a
    restart and a resume.
    -}
    tenXLog <- runIO (stored "10x-inflight")
    it
        "replays a log from before the roadmap to an empty one, the autonomous mode off"
        $ let (_, state) = replayed tenXGraph tenXLog
           in (state.roadmap, autonomousNow state) `shouldBe` (emptyRoadmap, Nothing)
    {- Written before verdicts were keyed by requirement id: an engineer run
    at its second fix, its two picks at version 1, each judging the
    requirements by their text, the same row and one not met in both.
    -}
    midReview <- runIO (stored "engineer-mid-review")
    -- The same run on to its third review and a final pick at version 1 too.
    textVerdicts <- runIO (stored "engineer-text-verdicts")
    {- The same run cut after its slice's merge and the implement.done that
    merge logged, before implement was a pure join past the slices' await,
    then its cleanup.done, a step since retired (#810).
    -}
    implemented <- runIO (stored "engineer-implemented")
    {- A Low run from before Low skipped derisk, refine and the PR's polish,
    written by hand in the dump's shape: it derisked, ran the refine passes,
    then visual and simplify_pr, on to gaps.done.
    -}
    lowBeforeSkips <- runIO (stored "engineer-low-before-skips")
    {- An engineer run's fix round, through the commands over the doubles:
    after a child review kept three rows, two fix slices of one row each and
    a pick.loop on two rows refused for them, the second widened to the
    third row and the pick.loop on all three, then each fixer sent, handed
    back (the first touching an interface) and merged, and the fix's join.
    -}
    fixSlices <- runIO (stored "engineer-fix-slices")
    {- A review run cut after its reviewers handed back and the
    await_reviewers.done the lead recorded, before the reviewers were a fork
    whose await goes on by itself.
    -}
    awaited <- runIO (stored "review-awaited")
    {- The same run on to its judge.done and handback.done, written by hand in
    the dump's shape: a review run of the tier, group and judge steps that
    finished.
    -}
    judged <- runIO (stored "review-judged")
    oldReviewSpec awaited judged
    retiredLaneSpec awaited
    {- An architect run that parked a forwarded question, reached out, then
    logged its answer, a note and a report: the rows the live store holds
    after out.
    -}
    afterOut <- runIO (stored "architect-logged-after-out")
    {- An engineer run that stopped at gather with a question to triage, one
    forwarded and one parked, then logged its gaps' moves and was reopened.
    -}
    reopened <- runIO (stored "engineer-stopped-reopened")
    {- A 10x lead and its child, as the binary logged them: the lead's session
    restarted, the child stopped to re-plan, the lead stopped and reopened,
    then reopened the child under its id; the child's reopened keyed by the
    lead's hook.
    -}
    childReopenedLead <- runIO (stored "10x-child-reopened")
    childReopened <- runIO (stored "engineer-child-reopened")
    {- The text-verdicts run above, as the flow before derisk,
    generalize_plan, cleanup and gaps logged it, with no row of theirs, on
    through describe, CI and ready.done: a run that finished. The tail is
    written by hand in the dump's shape.
    -}
    beforeDerisk <- runIO (stored "engineer-finished-before-derisk")
    oldFlowSpec beforeDerisk textVerdicts
    {- The same run with three gaps logged by hand in the dump's shape: at
    seq 9, before plan.done, and at 23 and 27, past it; the last of source
    code, the others harness.
    -}
    beforeDeriskGaps <- runIO (stored "engineer-finished-before-derisk-gaps")
    oldFlowGapsSpec beforeDeriskGaps
    {- An architect run from before finalize, written by hand in the dump's
    shape: its talk picked issue itself, wrote the ticket, noted it and
    ended on enough.
    -}
    oldIssue <- runIO (stored "architect-old-issue")
    oldArchitectSpec oldIssue
    {- A review run from before its gather lost the context loop, written by
    hand in the dump's shape: past gather, it took the context loop's
    enough and notes.
    -}
    oldContext <- runIO (stored "review-old-context")
    oldContextSpec oldContext
    {- A review run as #805's run C logged it, through the commands and hooks
    over the doubles: an override past review_plan before any plan, its
    shards dropped, two reviewers whose briefs name no slot handing back READY
    with a Blocker, then triage and the hand-back with no finding logged.
    -}
    runC <- runIO (stored "review-run-c")
    it "reports run C's review incomplete, never mergeable: no plan, no file read" $
        ( reviewFacts
            <$> Bifunctor.first
                show
                ( uncurry
                    (Report.reviewReport prUrl Map.empty)
                    (replayed reviewGraph runC)
                )
        )
            `shouldBe` Right
                ( Just
                    ( Aeson.object
                        [ "verdict" Aeson..= ("incomplete" :: Text)
                        , "shortfalls"
                            Aeson..= [ Aeson.object ["kind" Aeson..= ("no_plan" :: Text)]
                                     , Aeson.object ["kind" Aeson..= ("low_coverage" :: Text)]
                                     ]
                        ]
                    )
                )
    {- A review run at Max under the caps before a reviewer's 4 workers in
    all: 5 workers on its group's slot, 3 handed over and 2 failed, written
    by hand in the dump's shape.
    -}
    fiveSpans <- runIO (stored "review-five-spans")
    it
        "replays a slot's 5th worker past today's cap: the slot failed at 4, sent no more"
        $ (\state -> (slotAttempts state, Reviewer.sendable Max state.reviewers))
            <$> replay reviewGraph (logOf fiveSpans)
            `shouldBe` Right ([(4, Reviewer.Failed)], [])
    -- The same run's first 4 workers, its 5th recorded by the lead as a hook missed it.
    fiveSent <- runIO (stored "review-five-sent")
    it
        "replays a slot's 5th worker the lead recorded past today's cap: the slot failed at 4"
        $ slotAttempts
            <$> replay reviewGraph (logOf fiveSent)
            `shouldBe` Right [(4, Reviewer.Failed)]
    {- A review run from before the shards' second wave was retired (#838),
    written by hand at version 1: ui after api, seams after both, and the
    tests lane's slot on each, waiting on those of the shards before it.
    -}
    oldWave <- runIO (stored "review-old-wave")
    it
        "replays a version 1 log of shards waiting on shards, every slot sent at once"
        $ ( \state ->
                ( Map.keys state.review.plan
                , map (.shard) (Reviewer.sendable Max state.reviewers)
                )
          )
            <$> replay reviewGraph (logOf oldWave)
            `shouldBe` Right
                ( map shardId ["api", "seams", "ui"]
                , map (Log.Planned . shardId) ["api", "ui", "seams"]
                )
    {- A review run at Low under the retired trivial tier, written by hand:
    its plan, a version 1 row, called the code diff trivial and drew no
    group for its live requirement, as that tier asked.
    -}
    lowTrivial <- runIO (stored "review-low-trivial")
    it "replays an old Low review plan that took no group on a trivial diff" $
        stateAt reviewGraph lowTrivial
            `shouldBe` StateName "review_agents"
    {- Run C with five findings and their triage written by hand at
    version 1, the shape before #805's categories and closed discard
    reasons: one kept, one dropped for each reason a new finding had.
    -}
    oldTriage <- runIO (stored "review-old-triage")
    it "replays a review's version 1 triage as the decisions it upcasts to" $
        let dropped reason =
                Log.Triaged
                    (Finding.Dropped (Finding.Discarded (Finding.Discard reason Nothing)))
         in [ (fid, logged.triage)
            | (fid, logged) <- Map.toList (snd (replayed reviewGraph oldTriage)).review.found
            ]
                `shouldBe` [
                               ( findingId "1.blockers.1"
                               , Log.Triaged (Finding.Kept Finding.Major Finding.Other)
                               )
                           , (findingId "1.blockers.2", dropped Finding.OutsideDiff)
                           , (findingId "1.blockers.3", dropped (Finding.Disputed (text "no_rule")))
                           , (findingId "1.blockers.4", dropped (Finding.Disputed (text "not_reproduced")))
                           , (findingId "1.blockers.5", dropped (Finding.Disputed (text "duplicate")))
                           ]
    describe "the v3 post plan of a review run killed part way" $ do
        let afterTriage = rowsUpTo 25 oldTriage
            killed = NonEmpty.last (logOf afterTriage)
            verified =
                killed
                    { seq = killed.seq + 1
                    , event =
                        OfReview
                            ( FindingVerified
                                (findingId "1.blockers.1")
                                ( Verification.Proven
                                    Finding.Major
                                    ( Verification.Evidence
                                        (Fixtures.path "src/Api.hs")
                                        (Fixtures.line 3)
                                        (Verification.Quote (text "count <- newIORef 0"))
                                    )
                                    Nothing
                                    Verification.FixKept
                                )
                            )
                    }
        it "posts the findings triage kept, though the run never finished" $
            [ fid
            | part <- toList (planOf (logOf afterTriage)).parts
            , comment <- Post.partInline part
            , Just (Finding.FindingMarker fid _ _) <-
                [Finding.parseMarker (Post.bodyText comment.body)]
            ]
                `shouldBe` [findingId "1.blockers.1"]
        it "plans a run killed before triage: counts alone, incomplete" $
            golden
                "report/review-v3-before-triage.json"
                (plannedJson (logOf (rowsUpTo 19 oldTriage)))
        it "plans a run killed after triage: its findings unverified, incomplete" $
            golden "report/review-v3-after-triage.json" (plannedJson (logOf afterTriage))
        it "plans a run killed after verify: its whole review, incomplete" $
            golden
                "report/review-v3-after-verify.json"
                (plannedJson (logOf afterTriage <> pure verified))
    it "prints for each pinned run an advice no lint rule flags" $
        [ violation
        | (graph, rows) <-
            [ (tenXGraph, childReopenedLead)
            , (g, childReopened)
            , (architectGraph, afterOut)
            , (g, rowsUpTo 14 reopened)
            , (g, reopened)
            , (tenXGraph, tenXLog)
            , (g, midReview)
            , (g, implemented)
            , (g, fixSlices)
            , (g, textVerdicts)
            ]
        , let state = snd (replayed graph rows)
        , let advice = advise steps graph nothingRead state
        , violation <- lint state advice (printed state advice)
        ]
            `shouldBe` []
    it
        "replays a lead that reopened its stopped child: the child runs again, waiting on the lead to rejoin it"
        ( golden
            "replay/10x-child-reopened.txt"
            (views steps tenXGraph childReopenedLead)
        )
    it
        "replays a child its lead reopened to the live run where it stopped"
        ( golden
            "replay/engineer-child-reopened.txt"
            (views steps g childReopened)
        )
    it
        "replays a finished run's answer, note and artifact logged after out, still at out"
        ( golden
            "replay/architect-logged-after-out.txt"
            (views steps architectGraph afterOut)
        )
    it
        "replays gap moves logged after a stop, the run still stopped where it stopped"
        ( golden
            "replay/engineer-stopped-gaps-moved.txt"
            (views steps g (rowsUpTo 14 reopened))
        )
    it
        "replays a stop then a reopen to the live run at the stopping step, its pending, forwarded and parked questions back"
        ( golden
            "replay/engineer-stopped-reopened.txt"
            (views steps g reopened)
        )
    it
        "replays a 10x to the run it was: its tasks, held wakes, children and the advice at its await"
        ( golden
            "replay/10x-inflight.txt"
            (views steps tenXGraph tenXLog)
        )
    it
        "replays an engineer run mid-review, its verdicts by text read as legacy ones, to the stuck ask they repeat in"
        (golden "replay/engineer-mid-review.txt" (views steps g midReview))
    it
        "replays an old engineer run's implement.done after its last merge as a no-op, and skips its retired cleanup.done, to skip_refactor"
        ( golden
            "replay/engineer-implemented.txt"
            (views steps g implemented)
        )
    it
        "replays a fix round's two fix slices, merged and joined, to re_review with their fixers' Touches"
        ( golden
            "replay/engineer-fix-slices.txt"
            (views steps g fixSlices)
        )
    it
        "replays an engineer run past its review by text verdicts to describe"
        ( golden
            "replay/engineer-text-verdicts.txt"
            (views steps g textVerdicts)
        )
    it
        "replays an old Low run to out, its stored derisk and polish read as the runs Low now skips"
        ( golden
            "replay/engineer-low-before-skips.txt"
            (views steps g lowBeforeSkips)
        )
    it
        "replays the old Low run's derisk.enough at skip_derisk as derisk's run, then its own edge"
        $ [stateAt g (rowsUpTo n lowBeforeSkips) | n <- [4, 5]]
            `shouldBe` [StateName "skip_derisk", StateName "derisk/notes"]
    it
        "replays that run cut before CI answered to await_ci, and cut after its green to ready"
        $ [stateAt g (rowsUpTo n lowBeforeSkips) | n <- [27, 28]]
            `shouldBe` [StateName "await_ci", StateName "ready"]
    it
        "takes a new pick with no verdict at that run's third review: it holds no requirement"
        $ let atPick = Text.unlines (init (Text.lines textVerdicts))
              (logged, _) = replayed g atPick
              lastRow = NonEmpty.last logged
              -- After the last row's seq: the retired cleanup.done row leaves a gap in the logged rows.
              final =
                lastRow
                    { seq = lastRow.seq + 1
                    , event = stepTook (PickFinal (Picks Set.empty Map.empty))
                    }
           in nodeName . (.at) <$> replay g (logged <> (final :| []))
                `shouldBe` Right (StateName "describe")

{- | A log the flow before derisk wrote replays under the current graph up
to @gather/notes.done@, its last line still on both. Past it, @plan.done@ has
no edge at derisk: the log is refused, finished or not, and every command
prints the fix the shell gives a log that does not replay. Such a run holds
no worktree, so it never revives: a finished one stays over.
-}
oldFlowSpec :: Text -> Text -> Spec
oldFlowSpec old current = describe "a log of the flow before derisk" $ do
    it "replays cut at gather/notes.done to skip_derisk, the step after it now" $
        stateAt g (rowsUpTo 7 old) `shouldBe` StateName "skip_derisk"
    it "is refused at plan.done past gather/notes, finished at ready.done or not" $
        [refusedAt g (rowsUpTo n old) | n <- [9, length (Text.lines old)]]
            `shouldBe` [Just "plan.done", Just "plan.done"]
    it
        "with the new steps' rows put in, its ready.done leaves the run live at gaps, and gaps.done ends it"
        $ let (logged, _) = replayed g current
              lastRow = NonEmpty.last logged
              -- describe.done on to ready.done, then gaps.done.
              tail' = map (.event) (drop 31 (toList (logOf old))) <> [stepTook GapsDone]
              renumbered = zipWith (\n event -> lastRow {seq = lastRow.seq + n, event}) [1 ..] tail'
              standings k =
                Bifunctor.bimap show (\state -> (nodeName state.at, standingOf state))
                    . replay g
                    $ logged <> NonEmpty.fromList (take k renumbered)
           in map standings [5, 6]
                `shouldBe` [ Right (StateName "gaps", RunActive)
                           , Right (StateName "out", RunFinished)
                           ]
    it
        "is refused by show and next with the shell's fix, still dumps, and holds no worktree: init starts afresh"
        $ do
            world <- World.newWorld
            run <- World.startedRun world
            World.editLog world (restOf old)
            refusals <- traverse (World.refusal world "" . pure) ["show", "next"]
            refusals `shouldBe` map (unreplayable run "plan.done") ["show", "next"]
            dumped <- World.called world ["dump", run]
            length dumped `shouldBe` length (Text.lines old)
            afresh <- World.startedRun world
            afresh `shouldNotBe` run

{- | A log of the architect before finalize: its talk's @architect.issue@
is a pick no flow draws, which still reads typed ('historicalSteps'). A
strict replay refuses it; a lenient one drops it and the ticket after it,
so what needs no edge, as its note, still reads.
-}
oldArchitectSpec :: Text -> Spec
oldArchitectSpec old = describe "a log of the architect before finalize" $ do
    it "reads every row typed, the old pick under its own name" $
        eventTypes old
            `shouldBe` [ "started"
                       , "fuel.set"
                       , "architect.issue"
                       , "ticket.written"
                       , "note"
                       , "architect.enough"
                       , "architect/notes.done"
                       ]
    it "is refused at the old pick on a strict replay" $
        refusedAt architectGraph old `shouldBe` Just "architect.issue"
    it "replays leniently past the old pick and its ticket, its note kept, to out" $
        (\state -> (state.at, state.ticket, Map.size state.tiers))
            <$> replayLenient architectGraph (logOf old)
            `shouldBe` Right (Out, Nothing, 1)

{- | A log of a review whose gather ran a @context@ loop: its
@context.enough@ is a pick no flow draws, which still reads typed
('historicalSteps'), as does its scoped @notes.done@. A strict replay
refuses it; a lenient one drops both, and stands at the risk loop.
-}
oldContextSpec :: Text -> Spec
oldContextSpec old = describe "a log of a review with a context loop" $ do
    it "reads every row typed, the old pick under its own name" $
        eventTypes old
            `shouldBe` [ "started"
                       , "fuel.set"
                       , "gather.done"
                       , "context.enough"
                       , "context/notes.done"
                       ]
    it "is refused at the old pick on a strict replay" $
        refusedAt reviewGraph old `shouldBe` Just "context.enough"
    it "replays leniently past the old loop, to the risk loop's pick" $
        nodeName . (.at) <$> replayLenient reviewGraph (logOf old)
            `shouldBe` Right (StateName "risk")

{- | A review run of the tier, group and judge steps: their rows are retired
(ADR 0023), so each reads and the fold skips it. Its reviewers' rows then
need no edge, so one cut at its reviewers' await replays to gather. One that
handed back does not replay: every command that folds it refuses with the
start-afresh fix, while @state dump@ still reads it. @state report@ needs
SQLite: the E2E spec runs it over the same rows.
-}
oldReviewSpec :: Text -> Text -> Spec
oldReviewSpec awaited judged = describe "a review run of the tier, group and judge steps" $ do
    it "reads every row, its retired tier, group, await and judge rows skipped" $
        eventTypes judged
            `shouldBe` [ "started"
                       , "fuel.set"
                       , "requirement_added"
                       , "requirement_added"
                       , "reviewer_planted"
                       , "reviewer_planted"
                       , "reviewer_spawned"
                       , "reviewer_spawned"
                       , "reviewer_handed_back"
                       , "reviewer_handed_back"
                       , "handback.done"
                       ]
    it "replays cut at its reviewers' await to gather, the step after fuel now" $
        stateAt reviewGraph awaited `shouldBe` StateName "gather"
    it
        "is refused by show, next and resume at handback.done with the start-afresh fix, while dump reads it"
        $ do
            world <- World.newWorld
            run <- World.startedRun world
            World.editLog world . const $
                [(rowOf row) {runId = run} | row <- Text.lines judged]
            refusals <- traverse (World.refusal world "" . pure) ["show", "next", "resume"]
            refusals
                `shouldBe` map (unreplayable run "handback.done") ["show", "next", "resume"]
            dumped <- World.called world ["dump", run]
            length dumped `shouldBe` length (Text.lines judged)

{- | A review whose blockers lane was the scream lane, retired since: its
rows still read, and the run replays with the scream reviewer in its plan.
-}
retiredLaneSpec :: Text -> Spec
retiredLaneSpec awaited =
    describe "a review run of the retired scream lane" $
        it "reads its scream rows and replays to gather, the scream slot planted" $
            let screamed =
                    Text.replace "\"reviewer\":\"blockers\"" "\"reviewer\":\"scream\""
                        . Text.replace ",\"depth\":\"standard\"" ""
                        $ awaited
                (_, state) = replayed reviewGraph screamed
             in ( nodeName state.at
                , map (.reviewer) (Reviewer.liveSlots state.reviewers)
                )
                    `shouldBe` (StateName "gather", [LaneId ScreamLane, GroupId 1])

{- | A log the graph refuses still tells what needs no edge of it: each gap
it logged is projected, and takes a status or source event. Every other
command still refuses the run ('oldFlowSpec').
-}
oldFlowGapsSpec :: Text -> Spec
oldFlowGapsSpec old = describe "a log of the flow before derisk, with gaps" $ do
    it "projects each gap it logged, and no row of a group that reads its steps" $
        let inserts = Registry.rows (logOf old)
         in ( gapRows inserts
            , [t | (t, _) <- Set.toList (inserted inserts), t `elem` stepTables]
            )
                `shouldBe` (
                               [ gapRow 9 "harness" "open" Table.SqlNull
                               , gapRow 23 "harness" "open" Table.SqlNull
                               , gapRow 27 "code" "open" Table.SqlNull
                               ]
                           , []
                           )
    it "takes a gap's fix and source, each in the gap's row" $ do
        world <- World.newWorld
        run <- World.startedRun world
        World.editLog world (restOf old)
        World.succeeds
            world
            ["gap", "fixed", run <> ":23", "--pr", "https://github.com/o/r/pull/2"]
        World.succeeds world ["gap", "source", run <> ":9", "code"]
        after <- World.logged world
        gapRows (Registry.rows (NonEmpty.fromList after))
            `shouldBe` [ gapRow 9 "code" "open" Table.SqlNull
                       , gapRow 23 "harness" "fixed" (Table.SqlText "https://github.com/o/r/pull/2")
                       , gapRow 27 "code" "open" Table.SqlNull
                       ]
  where
    -- The columns 'gapRows' reads, in its order.
    gapRow seq' source status fixPrUrl =
        [ Table.SqlInteger seq'
        , Table.SqlText source
        , Table.SqlText status
        , fixPrUrl
        ]
    gapRows inserts =
        sort
            [ mapMaybe (`Map.lookup` columns) ["id", "source", "status", "fix_pr_url"]
            | (t, columns) <- Set.toList (inserted inserts)
            , t == "gaps"
            ]
    stepTables =
        [ t.name
        | p <- [Runs.projection, Tasks.projection, Context.projection]
        , t <- toList p.tables
        ]

-- | How a command refuses a run whose log takes this event where no arrow leaves.
unreplayable :: Text -> Text -> Text -> (Text, [Text])
unreplayable run event command =
    ( "state "
        <> command
        <> ": run "
        <> run
        <> " does not replay - "
        <> event
        <> " - no such arrow out of the end"
    ,
        [ "state dump "
            <> run
            <> " prints its events; state init --notes <a new dir> starts afresh"
        ]
    )

-- | The run's own first row, then every event of the fixture past its first.
restOf :: Text -> [EventRow] -> [EventRow]
restOf fixture rows =
    foldl (flip World.appendEvent) (take 1 rows) . map (.event) . NonEmpty.tail $
        logOf fixture

-- | The type of each event of the fixture, in order.
eventTypes :: Text -> [Text]
eventTypes = map (eventType . (.event)) . toList . logOf

-- | The event a strict replay of the fixture finds no edge for, if that is why it refuses.
refusedAt :: OpenGraph -> Text -> Maybe Text
refusedAt graph rows = case replay graph (logOf rows) of
    Left (NoEdge _ event) -> Just (eventText event)
    _ -> Nothing

-- | Each live slot's workers so far, and where the slot stands at Max.
slotAttempts :: RunState -> [(Int, Reviewer.Lifecycle)]
slotAttempts state =
    [ ( length (Work.attemptsOf state.reviewers slot)
      , Reviewer.lifecycle Max state.reviewers slot
      )
    | slot <- Reviewer.liveSlots state.reviewers
    ]

{- | The v3 plan of the review the log replays to, on the head its gather
read, as 'plannedJson' states it.
-}
planOf :: NonEmpty Envelope -> Post.PostPlan
planOf logged = case Report.reviewReport prUrl Map.empty logged (replayedOn reviewGraph logged) of
    Left refusal -> error ("the review does not report: " <> show refusal)
    Right report -> case Report.reportHead report of
        Nothing -> error "the fixture's gather read no head"
        Just sha -> Report.postPlan sha report

-- | The plan as its JSON, which 'Post.decodePostPlan' reads back as the plan.
plannedJson :: NonEmpty Envelope -> Text
plannedJson logged = case Post.decodePostPlan (encodeUtf8 planned) of
    Right decoded | decoded == plan -> planned
    decoded -> error ("the plan does not read back: " <> show decoded)
  where
    plan = planOf logged
    planned = jsonText (Post.postPlanJson plan) <> "\n"

-- | The fixture's rows, as @state dump@ printed them.
stored :: String -> IO Text
stored name = Text.readFile ("golden/replay/" <> name <> ".jsonl")

-- | The fixture's first @n@ rows: the run as it stood at that seq.
rowsUpTo :: Int -> Text -> Text
rowsUpTo n = Text.unlines . take n . Text.lines

-- | The run's log, read from the rows as the store reads them, and the run it replays to.
replayed :: OpenGraph -> Text -> (NonEmpty Envelope, RunState)
replayed graph rows =
    let logged = logOf rows
     in (logged, replayedOn graph logged)

-- | Where the run the fixture replays to stands.
stateAt :: OpenGraph -> Text -> StateName
stateAt graph rows = nodeName (replayedOn graph (logOf rows)).at

-- | The run's log, read from the rows as the store reads them.
logOf :: Text -> NonEmpty Envelope
logOf rows = case loggedUntil shipped Nothing (map rowOf (Text.lines rows)) of
    Left unread -> error ("a stored row does not read: " <> show unread)
    Right Logged {events = []} -> error "the fixture holds no event"
    Right Logged {events = first : rest} -> first :| rest

{- | What @state show@, @state next@ and @state resume@ print of the run its
rows replay to.
-}
views :: Steps -> OpenGraph -> Text -> Text
views steps graph rows =
    Text.unlines
        [ "== state show"
        , showRun steps graph state logged
        , "== state next"
        , printed state (advise steps graph nothingRead state)
        , "== state resume"
        , Resume.packet
            Resume.Input
                { state
                , logged
                , notesDirs = Map.empty
                , bodies = Map.empty
                , logBytes = utf8Bytes rows
                }
        ]
  where
    (logged, state) = replayed graph rows

{- | A row from its @state dump@ line. Its @data@ object is printed again by
aeson, which keeps every key and value: the event decoder reads the JSON, not
its spacing or key order.
-}
rowOf :: Text -> EventRow
rowOf =
    either (error . ("not a dump line: " <>)) id
        . (parseEither parser <=< eitherDecodeStrictText)
  where
    parser :: Value -> Parser EventRow
    parser = withObject "dump line" $ \o -> do
        payload <- o .: "data"
        EventRow
            <$> o .: "run_id"
            <*> o .: "seq"
            <*> o .: "schema_version"
            <*> o .: "type"
            <*> o .: "time"
            <*> o .: "session_id"
            <*> o .: "head_sha"
            <*> o .: "hook_digest"
            <*> pure (decodeUtf8 (LBS.toStrict (encode (payload :: Value))))
