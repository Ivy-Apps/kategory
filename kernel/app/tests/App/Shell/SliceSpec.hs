{- | The engineer's slices end to end over the test doubles: the lead draws
them, @state next@ sends their implementers, and the slices' await ends by
itself only once every slice is merged.
-}
module App.Shell.SliceSpec (spec) where

import App.Testlib.World
import Control.Monad (void)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text qualified as Text
import Engine.Graph.Step (SomeOutcome (..))
import Facts.Review.Api (Outcome (FixDone), Sing (Fix))
import Facts.Workgraph.Api (
    Slice (..),
    SliceJob (..),
    SliceMove (SliceMerged),
    WorkgraphEvent (SliceAdded, SliceChanged, SliceMoved),
 )
import Processes.Hooks.Api (
    FlagName (..),
    InputRepair (..),
    Observation (InputRepaired),
 )
import Run.Catalog (AnyOutcome (..), Layer (ReviewLayer))
import Run.Event (Envelope (..), Event (Observed, OfWorkgraph, Took))
import Shared.Stored.Fuel (Area (..), Fuel (Balanced), fuelName)
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.RequirementId (Version (..))
import Shared.Stored.StepArtifact (
    Commit (touches),
    Label (..),
    VerdictKey (..),
    areaText,
    shaText,
 )
import Shared.Testlib.Spelled (requirementId, sliceId, titled)
import Test.Hspec (
    Spec,
    before,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldContain,
    shouldNotContain,
    shouldNotSatisfy,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "the engineer's slices over the doubles" $ before newWorld $ do
    it
        "leaves the slices' await and joins only once all three are merged, S3 sent only after S1 and S2 merged, with no record by the lead"
        $ \world -> do
            outs <-
                driveOut
                    world
                    ( atSliceStep
                        <> [ Slicing ["add", "S1", "Build", "one"]
                           , Slicing ["add", "S2", "Build", "two"]
                           , Slicing ["add", "S3", "--after", "S1,S2", "Join", "them"]
                           , Record ["slice.done"]
                           , Slicing ["spawned", "S1"]
                           , Slicing ["spawned", "S2"]
                           , SliceHandback "S1" ready
                           , Merged "S1"
                           , SliceHandback "S2" ready
                           , Merged "S2"
                           ]
                        <> sentDoneMerged "S3"
                    )
            -- The first next's output, then one per act: S2's merge is the tenth act past the slice step.
            case splitAt (length atSliceStep + 10) outs of
                (beforeBoth, mergedBoth : _) -> do
                    concat beforeBoth `shouldNotContain` [spawnOf "S3"]
                    mergedBoth `shouldContain` [spawnOf "S3"]
                (_, []) -> expectationFailure "no output after S2's merge"
            recordedPastSliceStep outs
                `shouldBe` [ "slice_added -> slice"
                           , "slice_added -> slice"
                           , "slice_added -> slice"
                           , "slice.done -> implementers"
                           , "slice_spawned -> implementers"
                           , "slice_spawned -> implementers"
                           , "slice_handed_back -> implementers"
                           , "slice_merged -> implementers"
                           , "slice_handed_back -> implementers"
                           , "slice_merged -> implementers"
                           , "slice_spawned -> implementers"
                           , "slice_handed_back -> implementers"
                           , "slice_merged -> skip_refactor"
                           , "skip_refactor.skip -> spawn_review"
                           ]

    it "sends both of two independent slices at once" $ \world -> do
        outs <-
            driveOut
                world
                ( atSliceStep
                    <> [ Slicing ["add", "S1", "Build", "one"]
                       , Slicing ["add", "S2", "Build", "two"]
                       , Record ["slice.done"]
                       ]
                )
        last outs `shouldContain` [spawnOf "S1", spawnOf "S2"]

    describe "a running slice's changed brief" $ do
        it "shows v2, takes a successor after a v1 hand-back, and is done on a v2 READY" $ \world -> do
            _ <-
                drive
                    world
                    ( atSliceStep
                        <> [ Slicing ["add", "S1", "Build", "it"]
                           , Record ["slice.done"]
                           , Slicing ["spawned", "S1"]
                           ]
                    )
            succeeds world ["slice", "change", "S1", "Build it twice"]
            changed <- called world ["next"]
            changed
                `shouldContain` [ "  slice S1: running; its brief changed while running, so its worker must hand back for brief v2"
                                ]

            _ <- handBack world "S1" "READY\nBrief: v1\n"
            stale <- called world ["next"]
            take 1 stale `shouldBe` [spawnOf "S1"]
            stale
                `shouldContain` [ "  slice S1: its brief changed to v2 after its worker took an older one: spawn a successor now, from that worker's commit"
                                ]

            succeeds world ["slice", "spawned", "S1"]
            _ <- handBack world "S1" "READY\nBrief: v2\n"
            done <- called world ["next"]
            take 1 done `shouldBe` ["RUN state slice merged S1 <sha>"]
            done
                `shouldContain` ["  slice S1: done at brief v2; merge its branch into the PR branch"]

    describe "state slice" $ do
        it "adds, changes and drops a slice at a step before implement" $ \world -> do
            _ <- drive world [Record ["fuel.set", "balanced"]]
            ran <-
                traverse
                    (state world)
                    [ ["slice", "add", "S1", "Build", "it"]
                    , ["slice", "change", "S1", "Build", "it", "well"]
                    , ["slice", "drop", "S1"]
                    ]
            map (.code) ran `shouldBe` [0, 0, 0]
            events <- loggedEvents world
            drop (length events - 3) events
                `shouldBe` ["slice_added", "slice_changed", "slice_dropped"]

        for_
            [ ("a line feed", "one\ntwo", "one two")
            , ("blank lines and indents", "one\r\n\r\n  two\n", "one two")
            , ("a line separator", "one\x2028two", "one two")
            , ("a list that opens with a dash", "- one\n- two", "- one - two")
            ]
            $ \(name, typed, stored) ->
                it
                    ("joins a brief with " <> name <> " on add and change, and logs the repair first")
                    $ \world -> do
                        _ <- startedRun world
                        before' <- logged world

                        printed <-
                            traverse
                                (called world)
                                [["slice", "add", "S1", typed], ["slice", "change", "S1", typed]]

                        gained <- map (.event) <$> logged world `gainedSince` before'
                        let repair = InputRepair {flag = FlagName "<brief>", given = typed, readAs = stored}
                            slice = Slice (sliceId "S1") [] (titled stored) Builds
                        gained
                            `shouldBe` [ Observed (InputRepaired repair)
                                       , OfWorkgraph (SliceAdded slice)
                                       , Observed (InputRepaired repair)
                                       , OfWorkgraph (SliceChanged slice)
                                       ]
                        map (filter (stored `Text.isInfixOf`)) printed
                            `shouldBe` replicate 2 ["read <brief> as " <> stored]

        it "keeps a one-line brief as typed, its double spaces too, and logs no repair" $ \world -> do
            _ <- startedRun world
            before' <- logged world

            printed <-
                traverse
                    (called world)
                    [["slice", "add", "S1", "one  two "], ["slice", "change", "S1", " one  three"]]

            gained <- map (.event) <$> logged world `gainedSince` before'
            let slice brief = Slice (sliceId "S1") [] (titled brief) Builds
            gained
                `shouldBe` [ OfWorkgraph (SliceAdded (slice "one  two "))
                           , OfWorkgraph (SliceChanged (slice " one  three"))
                           ]
            foldMap (filter ("read " `Text.isPrefixOf`)) printed `shouldBe` []

        for_ [("blanks and line feeds", " \n "), ("a line separator alone", "\x2028")] $ \(name, typed) ->
            it ("refuses a brief of " <> name <> ", and logs nothing") $ \world -> do
                _ <- startedRun world
                before' <- loggedEvents world

                refused <- state world ["slice", "add", "S1", typed]

                refused.code `shouldBe` 2
                Text.unlines refused.err
                    `shouldSatisfy` ("a brief is not blank" `Text.isInfixOf`)
                loggedEvents world `gainedSince` before' `shouldReturn` []

        it "makes a fix slice of --row and --unmet among the brief's words" $ \world -> do
            _ <- drive world [Record ["fuel.set", "balanced"]]
            addRequirements world
            succeeds
                world
                ["slice", "add", "S1", "Fix", "--row", "A", "it", "--unmet", "R2"]
            succeeds world ["slice", "change", "S1", "--row", "B", "--row", "B"]
            succeeds world ["slice", "change", "S1", "Fix", "it", "well"]
            events <- logged world
            let unmetR2 = Unmet (Keyed (requirementId 2) (Version 1))
            [(slice.brief, slice.job) | slice <- slicesLogged events]
                `shouldBe` [ (titled "Fix it", Fixes (Row (Label "A") :| [unmetR2]))
                           , (titled "Fix it", Fixes (Row (Label "B") :| []))
                           , (titled "Fix it well", Fixes (Row (Label "B") :| []))
                           ]

        it "adds a slice with neither flag as one that builds" $ \world -> do
            _ <- drive world [Record ["fuel.set", "balanced"]]
            succeeds world ["slice", "add", "S1", "Build", "it"]
            events <- logged world
            map (.job) (slicesLogged events) `shouldBe` [Builds]

        it "refuses a fix slice's --unmet requirement the run does not hold" $ \world -> do
            _ <- drive world [Record ["fuel.set", "balanced"]]
            refused <- state world ["slice", "add", "S1", "--unmet", "R9", "Fix", "it"]
            refused.code `shouldBe` 2
            loggedEvents world >>= (`shouldNotContain` ["slice_added"])

        it "refuses a cycle, an unknown slice and a duplicate id, each with a fix line" $ \world -> do
            _ <- drive world [Record ["fuel.set", "balanced"]]
            succeeds world ["slice", "add", "S1", "Build", "one"]
            succeeds world ["slice", "add", "S2", "--after", "S1", "Build", "two"]
            refused <-
                traverse
                    (state world)
                    [ ["slice", "change", "S1", "--after", "S2"]
                    , ["slice", "add", "S3", "--after", "S9", "Build", "three"]
                    , ["slice", "add", "S1", "Build", "again"]
                    ]
            map (.code) refused `shouldBe` [2, 2, 2]
            map (any ("fix: " `Text.isPrefixOf`) . (.err)) refused
                `shouldBe` [True, True, True]

    describe "the hooks and the lead recording one move" $ do
        it "log a spawn once, the hook's first or the lead's" $ \world -> do
            _ <- drive world drawnOnly
            hookSucceeds world "spawn" (spawnedSlice "s1")
            again <- called world ["slice", "spawned", "s1"]
            hookFirst <- count "slice_spawned" world

            again
                `shouldBe` ["slice s1 spawned v1 already: nothing written", "next: state next"]
            hookFirst `shouldBe` 1

        it "log a spawn once, the lead's first" $ \world -> do
            _ <- drive world (drawnOnly <> [Slicing ["spawned", "s1"]])
            hookSucceeds world "spawn" (spawnedSlice "s1")

            (,) <$> count "slice_spawned" world <*> count "span_started" world
                `shouldReturn` (1, 1)

        it "log a READY of a slice sent before the run's slice step" $ \world -> do
            _ <- startedRun world
            succeeds world ["slice", "add", "s1", "Build", "it"]
            succeeds world ["slice", "spawned", "s1"]

            said <- handBack world "s1" "READY\nDone.\n"

            recorded said `shouldBe` ["slice_handed_back -> fuel"]

        it "log a hand-back once, the hook's first" $ \world -> do
            drawnAndSent world
            hookSucceeds world "handback" (handedBack "implementer")
            piped <- handBack world "s1" "READY\nDone.\n"

            piped
                `shouldBe` ["slice s1 handed back v1 done already: nothing written", "next: state next"]
            count "slice_handed_back" world `shouldReturn` 1

        it "log a hand-back once, the lead's first: the hook's is held, no refusal" $ \world -> do
            drawnAndSent world
            _ <- handBack world "s1" "READY\nDone.\n"
            piped <- loggedEvents world
            late <- hook world "handback" (handedBack "implementer")
            held <- loggedEvents world

            (late.code, late.out, late.err, held) `shouldBe` (0, [], [], piped)
            (,) <$> count "slice_handed_back" world <*> count "span_ended" world
                `shouldReturn` (1, 1)

        it
            "refuses a change of a slice's job once its implementer was sent, its fix adding a new fix slice"
            $ \world -> do
                drawnAndSent world
                _ <- handBack world "s1" "READY\nDone.\n"
                before' <- loggedEvents world

                (said, fixes) <- refusal world "" ["slice", "change", "s1", "--row", "A"]

                (said, fixes)
                    `shouldBe` ( "state slice: slice change s1 - a worker was sent to it, and this job takes a fixer: a slice keeps its worker's role once one was sent"
                               ,
                                   [ "state slice drop s1 && state slice add \"<id>\" --row A \"<brief>\"  # a new slice takes the new job"
                                   ]
                               )
                filter (== "slice_changed") <$> loggedEvents world `gainedSince` before'
                    `shouldReturn` []
                traverse_ (ranAsWritten world) fixes
                map (.job) . slicesLogged <$> logged world
                    `shouldReturn` [Builds, Fixes (Row (Label "A") :| [])]

        describe "with two faults at once, a slice's change tells" $ do
            it "the unknown requirement, before the job its worker fixed" $ \world -> do
                drawnAndSent world
                refused <- state world ["slice", "change", "s1", "--unmet", "R9"]

                refused
                    `shouldRefuseSaying` "state slice: R9 - the run has no requirement of this id"

            it "the job its worker fixed, before the run's stop" $ \world -> do
                drawnAndSent world
                stopRun world
                refused <- state world ["slice", "change", "s1", "--row", "A"]

                refused
                    `shouldRefuseSaying` "state slice: slice change s1 - a worker was sent to it, and this job takes a fixer: a slice keeps its worker's role once one was sent"

        it "log a stop once, the hook's first" $ \world -> do
            drawnAndSent world
            hookSucceeds world "stop" (stopCall "a1")
            again <- called world ["slice", "stopped", "s1"]

            again
                `shouldBe` ["slice s1 stopped already: nothing written", "next: state next"]
            (,) <$> count "slice_stopped" world <*> count "span_ended" world
                `shouldReturn` (1, 1)

        it "log a stop once, the lead's first" $ \world -> do
            drawnAndSent world
            succeeds world ["slice", "stopped", "s1"]
            hookSucceeds world "stop" (stopCall "a1")

            (,) <$> count "slice_stopped" world <*> count "span_ended" world
                `shouldReturn` (1, 1)

    describe "a fix slice" $ do
        it "is sent a fixer, whose spawn the hook logs, never an implementer's" $ \world -> do
            outs <- driveOut world fixDrawn
            last outs `shouldContain` ["SPAWN fixer --slice s1 background: yes"]
            hookSucceeds world "spawn" (spawnedSlice "s1")
            byImplementer <- count "slice_spawned" world
            hookSucceeds world "spawn" (spawnedWith "fixer" "a2" (fixBrief "s1"))
            (byImplementer,) <$> count "slice_spawned" world `shouldReturn` (0, 1)

    describe "the lead's records when a hook misses" $ do
        it
            "walks three slices from the spawns past the slices' await and its join, with no hook firing and no override"
            $ \world -> do
                outs <-
                    driveOut
                        world
                        ( atSliceStep
                            <> [ Slicing ["add", "S1", "Build", "one"]
                               , Slicing ["add", "S2", "Build", "two"]
                               , Slicing ["add", "S3", "--after", "S1", "Build", "on", "one"]
                               , Record ["slice.done"]
                               , Slicing ["spawned", "S1"]
                               , Slicing ["spawned", "S2"]
                               , SliceHandback "S1" ready
                               , Merged "S1"
                               , Slicing ["spawned", "S3"]
                               , SliceHandback "S2" ready
                               , Merged "S2"
                               , SliceHandback "S3" ready
                               , Merged "S3"
                               ]
                        )
                events <- loggedEvents world

                recordedPastSliceStep outs
                    `shouldBe` [ "slice_added -> slice"
                               , "slice_added -> slice"
                               , "slice_added -> slice"
                               , "slice.done -> implementers"
                               , "slice_spawned -> implementers"
                               , "slice_spawned -> implementers"
                               , "slice_handed_back -> implementers"
                               , "slice_merged -> implementers"
                               , "slice_spawned -> implementers"
                               , "slice_handed_back -> implementers"
                               , "slice_merged -> implementers"
                               , "slice_handed_back -> implementers"
                               , "slice_merged -> skip_refactor"
                               , "skip_refactor.skip -> spawn_review"
                               ]
                filter (`elem` ["overridden", "implement.done"]) events `shouldBe` []

        it
            "merges a slice whose hand-back was never recorded, leaving the slices' await"
            $ \world -> do
                _ <- drive world (drawnOnly <> [Slicing ["spawned", "s1"]])
                merged <-
                    called world ["slice", "merged", "s1", Text.replicate 40 "a"]
                said <- called world ["next"]

                recorded (merged <> said)
                    `shouldBe` ["slice_merged -> skip_refactor", "skip_refactor.skip -> spawn_review"]
                count "slice_handed_back" world `shouldReturn` 0

    describe "a worker that ended with no hand-back recorded" $ do
        it "is flagged by next until its hand-back is piped in" $ \world -> do
            drawnAndSent world
            hookSucceeds world "stop" (agentStop "implementer" "a1" [])
            flagged <- called world ["next"]
            _ <- handBack world "s1" "READY\nDone.\n"
            piped <- called world ["next"]

            take 1 flagged `shouldBe` ["RUN state handback implementer --slice s1"]
            flagged
                `shouldContain` [ "  slice s1: its worker ended with no hand-back recorded: pipe it in with state handback implementer --slice s1"
                                ]
            take 1 piped `shouldBe` ["RUN state slice merged s1 <sha>"]
            filter ("no hand-back recorded" `Text.isInfixOf`) piped `shouldBe` []

        it "keeps its pipe ahead of the handover while the run drains" $ \world -> do
            drawnAndSent world
            hookSucceeds world "stop" (agentStop "implementer" "a1" [])
            drained world

            flagged <- called world ["next"]

            take 1 flagged `shouldBe` ["RUN state handback implementer --slice s1"]

        it "has its piped hand-back end its own span, never another slice's" $ \world -> do
            _ <-
                drive
                    world
                    ( atSliceStep
                        <> [ Slicing ["add", "s1", "Build", "one"]
                           , Slicing ["add", "s2", "Build", "two"]
                           , Record ["slice.done"]
                           ]
                    )
            hookSucceeds world "spawn" (spawnedSliceBy "s1" "a1")
            hookSucceeds world "bind" (spawnResultOf "implementer" "a1")
            hookSucceeds world "spawn" (spawnedSliceBy "s2" "a2")
            hookSucceeds world "bind" (spawnResultOf "implementer" "a2")
            hookSucceeds world "stop" (agentStop "implementer" "a1" ["a2"])
            _ <- handBack world "s1" "READY\nDone.\n"
            hookSucceeds world "stop" (agentStop "implementer" "a2" [])
            said <- called world ["next"]

            said
                `shouldContain` [ "  slice s2: its worker ended with no hand-back recorded: pipe it in with state handback implementer --slice s2"
                                ]

        it "shows the closing message its worker stopped with, its first line cut short" $ \world -> do
            drawnAndSent world
            let closing = "\n" <> Text.replicate 130 "x" <> "\nmore"
            hookSucceeds world "stop" (agentStopSaying "implementer" "a1" closing)
            flagged <- called world ["next"]

            flagged
                `shouldContain` [ "  slice s1: its worker ended with no hand-back recorded: pipe it in with state handback implementer --slice s1; it closed on: "
                                    <> Text.replicate 120 "x"
                                    <> "...; if it waits there on a task of its own, leave it: it hands back once that ends"
                                ]

        it "is not flagged once its real hand-back follows its closing message" $ \world -> do
            drawnAndSent world
            hookSucceeds world "stop" (agentStopSaying "implementer" "a1" "All done.")
            hookSucceeds world "handback" (handedBackBy "implementer" "a1" "READY\nDone.\n")
            said <- called world ["next"]

            take 1 said `shouldBe` ["RUN state slice merged s1 <sha>"]
            filter ("no hand-back recorded" `Text.isInfixOf`) said `shouldBe` []

        it "is not flagged once its stop is recorded" $ \world -> do
            drawnAndSent world
            hookSucceeds world "stop" (stopCall "a1")
            said <- called world ["next"]

            filter ("no hand-back recorded" `Text.isInfixOf`) said `shouldBe` []

        it "ends a worker's span the lead stops after the run stopped, moving no slice" $ \world -> do
            drawnAndSent world
            succeeds world ["stop", "blocked", "no", "access"]

            hookSucceeds world "stop" (stopCall "a1")

            (,) <$> count "slice_stopped" world <*> count "span_ended" world
                `shouldReturn` (0, 1)

    describe "a slice's merge" $
        it "warns and logs no size when git cannot count the slice's lines" $ \world -> do
            _ <- drive world drawnOnly
            -- Its worker starts past main's commit, the one base the git double counts from.
            modifyIORef' world (\w -> w {commits = 1})
            sentByHook world
            hookSucceeds world "handback" (handedBackBy "implementer" "a1" "READY\nDone.\n")
            let range = shaText (headOf 1) <> "..." <> shaText (headOf 1)

            merged <- called world ["slice", "merged", "s1", shaText (headOf 1)]
            events <- logged world

            take 1 merged
                `shouldBe` [ "changed lines unknown - git diff --numstat -M "
                                <> range
                                <> ": fatal: ambiguous argument '"
                                <> range
                                <> "': unknown revision or path not in the working tree."
                           ]
            [ counted
              | OfWorkgraph (SliceMoved _ (SliceMerged _ counted)) <- map (.event) events
              ]
                `shouldBe` [Nothing]

    describe "a fix round's slices at the pick" $ do
        it
            "refuses a pick.loop leaving a picked row in no fix slice, its fix adding one"
            $ \world -> do
                _ <- drive world (atFirstPick 3 <> [fixSlice "f1" (rowFlags [1, 2])])

                (said, fixes) <- refusal world "" ["record", "pick.loop"]

                (said, fixes)
                    `shouldBe` ( "state record: pick.loop - row 1.blockers.3 sit in no fix slice: each picked problem sits in one"
                               ,
                                   [ "state slice add \"<id>\" --row 1.blockers.3 \"<brief>\"  # or add them to a live fix slice with state slice change"
                                   ]
                               )
                loopedAfter world fixes `shouldReturn` ["pick.loop -> fixers"]

        it
            "refuses a fix slice holding a row the pick does not pick, its fix narrowing it"
            $ \world -> do
                _ <-
                    drive
                        world
                        ( atFirstPick 4
                            <> [fixSlice "f1" (rowFlags [1, 2]), fixSlice "f2" (rowFlags [3, 4])]
                        )

                (said, fixes) <- refusal world "" (pickLoop [1, 2, 3])

                (said, fixes)
                    `shouldBe` ( "state record: pick.loop - the fix slices hold row 1.blockers.4, which the pick does not pick"
                               ,
                                   [ "state slice change f2 --row 1.blockers.3  # so they fix only what the pick picks"
                                   ]
                               )
                traverse_ (ranAsWritten world) fixes
                recorded <$> called world (pickLoop [1, 2, 3])
                    `shouldReturn` ["pick.loop -> fixers"]

        it "refuses a row in two fix slices, its fix keeping it in the first" $ \world -> do
            _ <-
                drive
                    world
                    ( atFirstPick 3
                        <> [fixSlice "f1" (rowFlags [1, 2]), fixSlice "f2" (rowFlags [2, 3])]
                    )

            (said, fixes) <- refusal world "" ["record", "pick.loop"]

            (said, fixes)
                `shouldBe` ( "state record: pick.loop - row 1.blockers.2 sit in more than one fix slice: each sits in exactly one"
                           ,
                               [ "state slice change f2 --row 1.blockers.3  # so each stays in its first fix slice only"
                               ]
                           )
            loopedAfter world fixes `shouldReturn` ["pick.loop -> fixers"]

        describe "with two faults at once, pick.loop tells" $ do
            it "a row the pick does not pick, before a row in two fix slices" $ \world -> do
                atOverlappingSlices world

                ran <- state world (pickLoop [1, 2, 3])

                ran
                    `shouldRefuseSaying` "state record: pick.loop - the fix slices hold row 1.blockers.4, which the pick does not pick"

            it "a row in two fix slices, before picked rows in none" $ \world -> do
                atOverlappingSlices world

                ran <- state world (pickLoop [1, 2, 3, 4])

                ran
                    `shouldRefuseSaying` "state record: pick.loop - row 1.blockers.1 sit in more than one fix slice: each sits in exactly one"

            it "a row in two fix slices, before two slices for two problems" $ \world -> do
                _ <-
                    drive
                        world
                        ( atFirstPick 2
                            <> [fixSlice "f1" (rowFlags [1, 2]), fixSlice "f2" (rowFlags [1])]
                        )

                ran <- state world (pickLoop [1, 2])

                ran
                    `shouldRefuseSaying` "state record: pick.loop - row 1.blockers.1 sit in more than one fix slice: each sits in exactly one"

            it "two fix slices for two problems, before the run's stop" $ \world -> do
                _ <-
                    drive
                        world
                        (atFirstPick 2 <> [fixSlice "f1" (rowFlags [1]), fixSlice "f2" (rowFlags [2])])
                stopRun world

                ran <- state world (pickLoop [1, 2])

                ran
                    `shouldRefuseSaying` "state record: pick.loop - 2 fix slices for row 1.blockers.1, row 1.blockers.2: 2 problems or fewer take one, as a fixer's start costs more than the split saves"

        it "refuses two fix slices for two problems, its fix merging them into one" $ \world -> do
            _ <-
                drive
                    world
                    (atFirstPick 2 <> [fixSlice "f1" (rowFlags [1]), fixSlice "f2" (rowFlags [2])])

            (said, fixes) <- refusal world "" ["record", "pick.loop"]

            (said, fixes)
                `shouldBe` ( "state record: pick.loop - 2 fix slices for row 1.blockers.1, row 1.blockers.2: 2 problems or fewer take one, as a fixer's start costs more than the split saves"
                           ,
                               [ "state slice change f1 --row 1.blockers.1 --row 1.blockers.2 && state slice drop f2  # so one fix slice holds them all"
                               ]
                           )
            loopedAfter world fixes `shouldReturn` ["pick.loop -> fixers"]

        it "refuses a pick.final while a fix slice is live, its fix dropping it" $ \world -> do
            _ <- drive world (atFirstPick 1 <> [fixSlice "f1" (rowFlags [1])])

            (said, fixes) <- refusal world "" ["record", "pick.final"]

            (said, fixes)
                `shouldBe` ( "state record: pick.final - fix slices f1 are live: a final pick fixes nothing"
                           ,
                               [ "state slice drop f1  # a final pick needs no fixer"
                               , "state record pick.loop  # with the same flags: their fixers fix them"
                               ]
                           )
            traverse_ (ranAsWritten world) (take 1 fixes)
            recorded <$> called world ["record", "pick.final"]
                `shouldReturn` ["pick.final -> describe"]

        it "keeps on the fix's join the union of its round's fixers' Touches" $ \world -> do
            _ <- drive world (atFirstPick 3 <> touchedRound "f1" "f2" "auth" "interface")

            joinedTouches world `shouldReturn` [Set.fromList [Interface, Auth]]

        it "keeps an earlier round's Touches off a later fix's join" $ \world -> do
            _ <-
                drive
                    world
                    ( atFirstPick 3
                        <> touchedRound "f1" "f2" "auth" "interface"
                        <> [ Commit
                           , Handback "review-lead" reviewed
                           , fixSlice "f3" ["--row", "A"]
                           , Record ["pick.loop", "--row", "A"]
                           ]
                        <> fixed "f3"
                    )

            joinedTouches world `shouldReturn` [Set.fromList [Interface, Auth], Set.empty]

        for_ [(level, area) | level <- [minBound ..], area <- [minBound ..]] $ \(level, area) ->
            it
                ( "asks the re-review for the fixes alone at "
                    <> Text.unpack (fuelName level)
                    <> " once a fixer touched "
                    <> Text.unpack (areaText area)
                )
                $ \world -> do
                    _ <-
                        drive
                            world
                            (atFirstPickOf level 3 <> touchedRound "f1" "f2" (areaText area) "none")

                    said <- Text.unlines <$> called world ["next"]

                    said `shouldSatisfy` ("Re-review with `--fixes <sha>`" `Text.isInfixOf`)
                    said `shouldNotSatisfy` ("full review" `Text.isInfixOf`)
  where
    -- Slice s1 drawn and the run at the slices' await, no worker sent.
    drawnOnly = atSliceStep <> [Slicing ["add", "s1", "Build", "it"], Record ["slice.done"]]
    fixDrawn =
        atSliceStep
            <> [Slicing ["add", "s1", "--row", "A", "Fix", "it"], Record ["slice.done"]]
    fixBrief slice = "Slice: " <> slice <> "\nBrief: v1\n\nFix it.\n"
    -- The spawn hook sends s1's implementer a1, its spawner's hook binding it.
    sentByHook world = do
        hookSucceeds world "spawn" (spawnedSlice "s1")
        hookSucceeds world "bind" (spawnResult "implementer")
    drawnAndSent world = drive world drawnOnly *> sentByHook world
    -- What each act after the slice step recorded, of 'driveOut' from the start.
    recordedPastSliceStep = recorded . concat . drop (length atSliceStep + 1)
    count kind world = length . filter (== kind) <$> loggedEvents world
    spawnOf slice = "SPAWN implementer --slice " <> slice <> " background: yes"
    sentDoneMerged slice = [Slicing ["spawned", slice], SliceHandback slice ready, Merged slice]
    handBack world slice report =
        succeeded =<< stateIn world report ["handback", "implementer", "--slice", slice]
    -- The first pick, at Balanced or this level, after a child review that kept this many rows ('childFindings').
    atFirstPick = atFirstPickOf Balanced
    atFirstPickOf level kept =
        [ Record ["fuel.set", fuelName level]
        , Override "spawn_review"
        , Commit
        , ChildReview [] kept []
        ]
    -- At the first pick of four rows: row 1 in both fix slices, rows 2 and 3 in none.
    atOverlappingSlices world =
        void . drive world $
            atFirstPick 4
                <> [fixSlice "f1" (rowFlags [1, 4]), fixSlice "f2" (rowFlags [1])]
    -- The @--row@ flags of these of the child's rows, by number.
    rowFlags = foldMap (\k -> ["--row", childRow k])
    childRow k = "1.blockers." <> Text.pack (show (k :: Int))
    pickLoop rows = ["record", "pick.loop"] <> rowFlags rows
    -- The first fix line run as written, then the pick.loop it refused: its recorded lines.
    loopedAfter world fixes = do
        traverse_ (ranAsWritten world) (take 1 fixes)
        recorded <$> called world ["record", "pick.loop"]
    {- The child's three rows fixed by two fix slices, the first holding two,
    each fixer's Touches: line naming these areas, then the fix's join.
    -}
    touchedRound first second firstAreas secondAreas =
        [ fixSlice first (rowFlags [1, 2])
        , fixSlice second (rowFlags [3])
        , Record ["pick.loop"]
        , Slicing ["spawned", first]
        , Slicing ["spawned", second]
        , FixerHandback first (touching firstAreas)
        , FixerHandback second (touching secondAreas)
        , Merged first
        , Merged second
        , FixJoined
        ]
    touching areas _ = "READY\nDone.\nTouches: " <> areas <> "\n"
    -- The areas each fix's join logged, in log order.
    joinedTouches :: IORef World -> IO [Set.Set Area]
    joinedTouches world =
        ( \events ->
            [ commit.touches
            | Took _ (AnyOutcome ReviewLayer (SomeOutcome Fix _ (FixDone commit))) <-
                map (.event) events
            ]
        )
            <$> logged world

-- | From the start to @slice@, at Balanced.
atSliceStep :: [Act]
atSliceStep = Record ["fuel.set", "balanced"] : toSliceStep

-- | The slices adds and changes logged whole, in log order.
slicesLogged :: [Envelope] -> [Slice]
slicesLogged events =
    concat
        [ [s | OfWorkgraph (SliceAdded s) <- [e.event]]
            <> [s | OfWorkgraph (SliceChanged s) <- [e.event]]
        | e <- events
        ]
