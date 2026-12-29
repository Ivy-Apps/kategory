{- | The e2e scenarios of #360 on the built @state@ binary: the 10x lead and its
children.
-}
module App.E2E.TenXSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.Effects.Log (projected)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
import Engine.Store.Effects.Impl.Connection (
    Durability (Unsynced),
    OnStale (Refresh),
    patience,
    withStore,
 )
import Engine.Store.Effects.Impl.Events qualified as Store
import Engine.Store.Open (OpenRefusal)
import Engine.Store.Upcast (shipped)
import Run.Testlib.RunGen (resumeTail)
import Shared.Stored.Fuel (Fuel (Low))
import Shared.Stored.StepArtifact (Base (OnEpic), Task (base, fuel, repo))
import Shared.Stored.StepArtifact qualified as Event (Repo (..))
import Shared.Testlib.Spelled (epicNamed)
import Shared.Testlib.TaskFixtures (plainTask, roundTask)
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    it
        "records a child's parent run, and the store lists it among the parent's children"
        $ \repo -> do
            parent <- tenXAtFanOut bin repo
            (_, child) <- childOn bin repo parent 1 "t1"
            listed <- childrenOf repo parent
            listed `shouldBe` Right [child]

    it
        "answers one direct child's question from the architect's run, which forwards a Design; only that child resumes, its sibling runs on unaffected"
        $ \repo -> do
            parent <- flowRun bin repo "architect"
            w1 <- worktree repo "w1"
            w2 <- worktree repo "w2"
            asking <- directChild bin w1 parent "n1"
            sibling <- directChild bin w2 parent "n2"
            qid <- askedQid bin w1 "Design" ["which", "store?"]
            waiting <- called bin w1 ["next"]
            moved <- called bin w2 ["record", "fuel.set", "low"]
            siblingAsked <- called bin w2 ["next"]
            pending <- called bin repo ["pending"]

            _ <- called bin repo ["answer", Text.unpack qid, "postgres"]
            resumed <- called bin w1 ["next"]
            siblingRuled <- called bin w2 ["next"]
            shownAsking <- called bin w1 ["show"]
            shownSibling <- called bin w2 ["show"]
            listed <- childrenOf repo parent

            listed `shouldBe` Right [asking, sibling]
            take 1 waiting
                `shouldSatisfy` all ("HANDBACK NEEDS_DECISION Design " `Text.isPrefixOf`)
            recorded moved `shouldBe` ["fuel.set -> gather"]
            pending `shouldSatisfy` mentions qid
            take 1 resumed `shouldBe` ["RUN state record fuel.set <fuel>"]
            shownAsking `shouldSatisfy` mentions (qid <> " Design: which store? - postgres")
            siblingRuled `shouldBe` siblingAsked
            shownSibling `shouldSatisfy` (not . mentions qid)

    it
        "offers a skeptic's question only the move the engineer's row allows, which it takes"
        $ \repo -> do
            _ <- flowRun bin repo "engineer"
            fact <- askedQid bin repo "Fact" ["--from", "skeptic", "which", "port?"]
            ruling <- called bin repo ["next"]
            _ <- called bin repo (ruleOn fact [] "80" "read" "none")
            design <- askedQid bin repo "Design" ["--from", "skeptic", "which", "store?"]
            forwarding <- called bin repo ["next"]
            _ <- called bin repo ["forward", Text.unpack design]

            (take 1 ruling, take 1 forwarding)
                `shouldBe` (
                               [ "RUN state rule "
                                    <> fact
                                    <> " --answer <answer> --why <why> --cost <cost> - Fact "
                                    <> fact
                                    <> ": which port?"
                               ]
                           , ["RUN state forward " <> design <> " - Design " <> design <> ": which store?"]
                           )

    describe "the 10x" $ do
        it
            "rules one child's question, forwards the other's Security question, and resumes both"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                (w1, c1) <- childOn bin repo parent 1 "t1"
                (w2, c2) <- childOn bin repo parent 2 "t2"
                q1 <- askedQid bin w1 "Design" ["which", "store?"]
                q2 <- askedQid bin w2 "Security" ["token", "in", "env?"]
                _ <- called bin repo (ruleOn q1 [] "postgres" "already used" "none")
                _ <- errorOf bin repo (ruleOn q2 [] "yes" "fine" "none")
                _ <- called bin repo ["forward", Text.unpack q2]
                first <- called bin repo ["next"]
                take 1 first
                    `shouldBe` [resumeWith c1 q1 "postgres"]
                _ <- called bin repo ["record", "resumed", Text.unpack c1]
                userHolds <- called bin repo ["next"]
                map
                    (("ASK Security " <> q2 <> ": token in env? - ") `Text.isPrefixOf`)
                    (take 1 userHolds)
                    `shouldBe` [True]
                _ <- called bin repo ["answer", Text.unpack q2, "use", "a", "vault"]
                second <- called bin repo ["next"]
                take 1 second
                    `shouldBe` [resumeWith c2 q2 "use a vault"]
                _ <- called bin repo ["record", "resumed", Text.unpack c2]
                _ <- errorOf bin repo ["record", "resumed", Text.unpack c2]
                -- Each answer was written down to the child that asked it.
                shown1 <- called bin w1 ["show"]
                shown2 <- called bin w2 ["show"]
                shown1
                    `shouldSatisfy` mentions (q1 <> " Design: which store? - postgres")
                shown2
                    `shouldSatisfy` mentions (q2 <> " Security: token in env? - use a vault")
                -- The child's own answer, the same, adds nothing; another is refused.
                _ <-
                    called bin w1 ["answer", Text.unpack q1, "postgres", "--by", Text.unpack parent]
                _ <-
                    errorOf bin w1 ["answer", Text.unpack q1, "sqlite", "--by", Text.unpack parent]
                relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]
                third <- called bin repo ["next"]
                take 1 third
                    `shouldBe` ["AWAIT children: tasks t2 - end your turn; each hand-back wakes you"]

        it
            "runs a parked task again once its child is resumed, and takes that child's hand-back"
            $ \repo -> do
                parent <- flowRun bin repo "10x"
                -- The only task: parked, it would settle the fan-out.
                for_
                    (brokenDownTo [plainTask "t1" []] <> [["record", "spawning", "t1"]])
                    (called bin repo)
                (_, c1) <- childOn bin repo parent 1 "t1"
                for_
                    [ ["record", "task", "t1", "parked", "its", "agent", "is", "lost"]
                    , ["record", "resumed", Text.unpack c1]
                    ]
                    (called bin repo)
                -- Parking settled the fan-out; the resume reopened it, to await its child.
                awaited <- called bin repo ["next"]
                take 1 awaited
                    `shouldBe` ["AWAIT children: tasks t1 - end your turn; each hand-back wakes you"]
                relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]

        it "writes every ruling down to a child that asked two questions" $ \repo -> do
            parent <- tenXAtFanOut bin repo
            (w1, c1) <- childOn bin repo parent 1 "t1"
            q1 <- askedQid bin w1 "Design" ["which", "store?"]
            q2 <- askedQid bin w1 "Design" ["which", "queue?"]
            for_ [(q1, "postgres"), (q2, "kafka")] $ \(qid, answer) ->
                called bin repo (ruleOn qid [] answer "fine" "none")
            shown <- called bin w1 ["show"]
            resumed <- called bin repo ["next"]
            map
                (`mentions` shown)
                [ q1 <> " Design: which store? - postgres"
                , q2 <> " Design: which queue? - kafka"
                ]
                `shouldBe` [True, True]
            -- Resumed once, with its latest question's answer: the earlier one is in its log.
            take 1 resumed
                `shouldBe` [resumeWith c1 q2 "kafka"]

        it "asks the user its own breakdown Confirm, and refuses to rule on it" $ \repo -> do
            _ <- flowRun bin repo "10x"
            _ <- called bin repo ["override", "confirm", "the", "plan", "is", "written"]
            asked <-
                called bin repo ["ask", "--kind", "Confirm", "start", "the", "breakdown?"]
            asked `shouldSatisfy` mentions "ASK user"
            let own = Text.drop (Text.length "asked ") . Text.concat . take 1 $ asked
            void $ errorOf bin repo (ruleOn own [] "yes" "fits" "none")

        it "rules a child's task-plan Confirm" $ \repo -> do
            parent <- tenXAtFanOut bin repo
            (w1, c1) <- childOn bin repo parent 1 "t1"
            qid <- askedQid bin w1 "Confirm" ["the", "plan", "holds?"]
            _ <- called bin repo (ruleOn qid [] "confirmed" "fits t1" "none")
            resume <- called bin repo ["next"]
            take 1 resume
                `shouldBe` [resumeWith c1 qid "confirmed"]

        it "refuses a task added with no base, naming the option" $ \repo -> do
            _ <- tenXAtFanOut bin repo
            baseless <-
                errorOf
                    bin
                    repo
                    ["task", "add", "fix", "Fix", "--branch", "fix", "--fuel", "balanced"]
            baseless `shouldSatisfy` mentions "--base"

        it
            "breaks down by a task add each, then changes and drops a task, and show prints the plan"
            $ \repo -> do
                run <- tenXAtFanOut bin repo
                for_
                    [
                        [ "task"
                        , "change"
                        , "t2"
                        , "--title"
                        , "Task two"
                        , "--after"
                        , "none"
                        , "--qa"
                        , "yes"
                        ]
                    , taskAdd (plainTask "t3" ["t2"])
                    , ["task", "drop", "t1"]
                    ]
                    (called bin repo)
                shown <- called bin repo ["show"]
                resumed <- called bin repo ["resume"]
                brief <- called bin repo ["brief", "engineer", "--task", "t2"]
                events <-
                    eventsOf
                        ["task_added", "task_changed", "task_dropped", "breakdown.done"]
                        repo
                        run
                ( filter ("task t" `Text.isInfixOf`) shown
                    , [ Text.words line
                      | line <- resumed
                      , any (`Text.isPrefixOf` Text.strip line) ["t1 ", "t2 ", "t3 "]
                      ]
                    , take 2 brief
                    , map fst events
                    )
                    `shouldBe` ( ["task t2: not started, tries 0", "task t3: not started, tries 0"]
                               ,
                                   [ ["t2", "planned", "no", "on_default", "-", "-", "-"]
                                   , ["t3", "planned", "no", "on_default", "-", "-", "-", "after", "t2"]
                                   ]
                               , ["Task: t2", "Title: Task two"]
                               ,
                                   [ "task_added"
                                   , "task_added"
                                   , "breakdown.done"
                                   , "task_changed"
                                   , "task_added"
                                   , "task_dropped"
                                   ]
                               )

        it "adds a task mid-run and spawns it" $ \repo -> do
            _ <- tenXAtFanOut bin repo
            _ <- called bin repo (taskAdd (plainTask "fix" []))
            _ <- called bin repo ["record", "spawning", "t1"]
            spawn <- called bin repo ["next"]
            take 1 spawn `shouldBe` ["SPAWN engineer --task fix background: yes"]

        it
            "spawns a task once: next waits on it from the recorded spawn, before the child starts"
            $ \repo -> do
                _ <- tenXAtFanOut bin repo
                spawn <- called bin repo ["next"]
                take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
                _ <- called bin repo ["record", "spawning", "t1"]
                waits <- called bin repo ["next"]
                take 1 waits
                    `shouldBe` ["AWAIT children: tasks t1 - end your turn; each hand-back wakes you"]
                void $ errorOf bin repo ["record", "spawning", "t1"]

        it
            "records a child's stop in its run once, a repeated next adding nothing, and triages it"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                (w1, c1) <- childOn bin repo parent 1 "t1"
                _ <- called bin w1 ["stop", "failed", "no", "access"]
                once <- logLines bin repo
                _ <- called bin w1 ["next"]
                again <- logLines bin repo
                triage <- called bin repo ["next"]
                again `shouldBe` once
                take 1 triage
                    `shouldBe` [triageOf c1 "FAILED no access"]

        it
            "leaves a child's recorded hand-back be once its parent moved past the fan-out"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                writeFile repo.prJson (pullRequest True "OPEN")
                (w1, _) <- childOn bin repo parent 1 "t1"
                for_ greenToGaps (called bin w1)
                _ <- called bin w1 ["next"]
                _ <-
                    called bin repo ["record", "task", "t2", "parked", "out", "of", "scope"]
                _ <- called bin repo ["next"]
                once <- logLines bin repo
                again <- called bin w1 ["next"]
                after <- logLines bin repo
                (after, filter (Text.isPrefixOf "parent: ") again) `shouldBe` (once, [])

        it
            "tells a child its parent off the fan-out refused its hand-back, and the parent's next names it back there"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                writeFile repo.prJson (pullRequest True "OPEN")
                (w1, c1) <- childOn bin repo parent 1 "t1"
                for_ greenToGaps (called bin w1)
                _ <-
                    called
                        bin
                        repo
                        ["override", "breakdown", "the", "test", "leaves", "the", "fan-out"]
                refused <- called bin w1 ["next"]
                _ <- called bin repo ["override", "engineers", "the", "test", "returns"]
                named <- called bin repo ["next"]
                refused `shouldSatisfy` mentions "parent: "
                take 1 named `shouldBe` ["RUN state handback engineer"]
                named
                    `shouldContain` [ "    state handback engineer - child "
                                        <> c1
                                        <> " ended, its hand-back unrecorded: pipe it in"
                                    ]

        it "triages a child's stop before it retries the task" $ \repo -> do
            parent <- tenXAtFanOut bin repo
            (_, c1) <- childOn bin repo parent 1 "t1"
            relay bin repo ["HANDBACK BLOCKED no access to the registry", "Run: " <> c1]
            triage <- called bin repo ["next"]
            take 1 triage
                `shouldBe` [triageOf c1 "BLOCKED no access to the registry"]
            qid <-
                askedQid
                    bin
                    repo
                    "Stuck"
                    ["--from", Text.unpack c1, "retry", "with", "a", "token?"]
            _ <- called bin repo (ruleOn qid [] "retry" "first try" "one try")
            retry <- called bin repo ["next"]
            take 1 retry `shouldBe` ["SPAWN engineer --task t1 background: yes"]

        it
            "offers a child's Stuck question no forward to the user once the plan is confirmed, and refuses one"
            $ \repo -> do
                parent <- flowRun bin repo "10x"
                for_
                    ( ["override", "confirm", "the", "plan", "is", "written"]
                        : ["record", "confirm.confirmed"]
                        : drop 1 (brokenDownTo [plainTask "t1" []])
                    )
                    (called bin repo)
                (_, c1) <- childOn bin repo parent 1 "t1"
                relay bin repo ["HANDBACK BLOCKED no access to the registry", "Run: " <> c1]
                qid <- askedQid bin repo "Stuck" ["--from", Text.unpack c1, "retry?"]
                triage <- called bin repo ["next"]
                forward <- errorOf bin repo ["forward", Text.unpack qid]
                take 1 triage
                    `shouldBe` [ "RUN state rule "
                                    <> qid
                                    <> " --answer <answer> --why <why> --cost <cost> - Stuck "
                                    <> qid
                                    <> ": retry?"
                               ]
                take 1 forward
                    `shouldBe` [ "state forward: a forward of Stuck to the user - the plan is confirmed: this run rules on it, the user reviews the PR"
                               ]

        it "retries a stopped child's task under a fresh notes dir, once" $ \repo -> do
            parent <- flowRun bin repo "10x"
            for_
                (brokenDownTo [t1OfRepo])
                (called bin repo)
            first <- called bin repo ["brief", "engineer", "--task", "t1"]
            (_, c1) <- childOn bin repo parent 1 "t1"
            relay bin repo ["HANDBACK BLOCKED no access to the registry", "Run: " <> c1]
            retry <- called bin repo ["retry", "t1", "--why", "the token is set now"]
            spawn <- called bin repo ["next"]
            (_, c2) <- childOn bin repo parent 2 "t1"
            relay bin repo ["HANDBACK BLOCKED no access still", "Run: " <> c2]
            capped <- errorOf bin repo ["retry", "t1", "--why", "once more"]
            triage <- called bin repo ["next"]
            first
                `shouldSatisfy` mentions ("state init --notes /tmp/engineer-o-r-t1/ --parent " <> parent)
            retry
                `shouldSatisfy` mentions ("state init --notes /tmp/engineer-o-r-t1-t2/ --parent " <> parent)
            take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
            take 1 capped
                `shouldBe` [ "state retry: task t1 - 2 tries (children and reopens), its one retry is spent"
                           ]
            take 1 triage
                `shouldBe` [ "RUN state ask --kind <kind> --from "
                                <> c2
                                <> " <question> - triage: BLOCKED no access still"
                           ]

        it
            "reopens each stopped child of a stopped and reopened lead once, under its id"
            $ \repo -> do
                (parent, children) <-
                    stoppedChildren bin hookBin repo ["k3", "k8", "p3", "p4", "p6", "p8", "p9"]
                reopened <- for children (called bin repo . reopenOf . (.task))
                childRows <- for children $ \child -> dumpOf bin child.at child.run
                lead <- dumpOf bin repo parent
                next <- called bin repo ["next"]
                ( zipWith printsRejoin (map (.run) children) reopened
                    , map reopens childRows
                    , [ child.run
                      | child <- children
                      , any
                            (\row -> "\"resumed\"" `Text.isInfixOf` row && child.run `Text.isInfixOf` row)
                            lead
                      ]
                    , take 1 next
                    )
                    `shouldBe` ( map (const True) children
                               , map (const 1) children
                               , map (.run) children
                               , take
                                    1
                                    [ "RESUME "
                                        <> child.run
                                        <> " reopened: a fresh engineer with its spawn prompt"
                                        <> resumeTail child.run
                                    | child <- children
                                    ]
                               )

        it
            "rejoins a reopened child where it stopped, and refuses it a second reopen of its own"
            $ \repo -> do
                (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                _ <- called bin repo (reopenOf child.task)
                rejoined <-
                    called bin child.at ["init", "--resume", Text.unpack child.run]
                next <- called bin child.at ["next"]
                again <-
                    errorOf
                        bin
                        child.at
                        ["init", "--resume", Text.unpack child.run, "--reopen", "once more"]
                (drop 1 again, take 1 rejoined, next)
                    `shouldBe` ( ["fix: state init --resume " <> child.run]
                               , ["resumed " <> child.run]
                               , child.going
                               )

        it "holds a reopen run again: it writes nothing and prints the brief" $ \repo -> do
            (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
            _ <- called bin repo (reopenOf child.task)
            lead <- logLines bin repo
            own <- length <$> dumpOf bin child.at child.run
            again <- called bin repo (reopenOf child.task)
            after <-
                (,) <$> logLines bin repo <*> (length <$> dumpOf bin child.at child.run)
            (printsRejoin child.run again, after)
                `shouldBe` (True, (lead, own))

        it
            "holds a reopen run again after the lead recorded the child resumed: it prints the child's rejoin"
            $ \repo -> do
                (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                _ <- called bin repo (reopenOf child.task)
                _ <- called bin repo ["record", "resumed", Text.unpack child.run]
                lead <- logLines bin repo
                again <- called bin repo (reopenOf child.task)
                after <- logLines bin repo
                (printsRejoin child.run again, mentions "state init --notes" again, after)
                    `shouldBe` (True, False, lead)

        it
            "reopens a stopped child whose stop the lead asked as Stuck first, as record resumed's fix says"
            $ \repo -> do
                (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
                _ <- askedQid bin repo "Stuck" ["--from", Text.unpack child.run, "reopen?"]
                fix <- fixOf bin repo ["record", "resumed", Text.unpack child.run]
                reopened <- called bin repo (reopenOf child.task)
                own <- dumpOf bin child.at child.run
                (fix, printsRejoin child.run reopened, reopens own)
                    `shouldBe` ("state retry k3 --reopen --why <why>", True, 1)

        it "refuses a second reopen once the task's one retry is spent" $ \repo -> do
            (_, [child]) <- stoppedChildren bin hookBin repo ["k3"]
            _ <- called bin repo (reopenOf child.task)
            _ <- called bin child.at ["init", "--resume", Text.unpack child.run]
            _ <- called bin child.at ["stop", "replan", "still", "wrong"]
            capped <- errorOf bin repo (reopenOf child.task)
            take 1 capped
                `shouldBe` [ "state retry: task k3 - 2 tries (children and reopens), its one retry is spent"
                           ]

        it "refuses a retry of a task with no stopped child to triage" $ \repo -> do
            _ <- childAtWork bin repo
            refused <- errorOf bin repo ["retry", "t1", "--why", "a guess"]
            refused
                `shouldBe` [ "state retry: task t1 - no stopped child of it awaits triage"
                           , "fix: state next"
                           ]

        it "lists, after a crash, the child still running and the question pending" $ \repo -> do
            parent <- tenXAtFanOut bin repo
            (_, c1) <- childOn bin repo parent 1 "t1"
            (w2, c2) <- childOn bin repo parent 2 "t2"
            qid <- askedQid bin w2 "Design" ["which", "store?"]
            advice <- called bin repo ["next"]
            qid `shouldSatisfy` ((c2 <> ":") `Text.isPrefixOf`)
            take 1 advice `shouldSatisfy` mentions ("state rule " <> qid)
            advice `shouldContain` ["  task t1: child " <> c1 <> " running, tries 1"]

        it
            "awaits CI a child hands back, then leaves the fan-out once the child is ready"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                writeFile repo.prJson (pullRequest True "OPEN")
                (w1, _) <- childOn bin repo parent 1 "t1"
                _ <- called bin w1 (startAt "await_ci")
                _ <- called bin w1 ["next"]
                _ <-
                    called bin repo ["record", "task", "t2", "parked", "out", "of", "scope"]
                awaiting <- called bin repo ["next"]
                take 1 awaiting
                    `shouldBe` [ciAwaited]
                for_ [["await_ci.green"], ["ready.done", prUrlString], ["gaps.done"]] $ \argv ->
                    called bin w1 ("record" : argv)
                _ <- called bin w1 ["next"]
                left <- called bin repo ["next"]
                recorded left `shouldBe` []
                left `shouldSatisfy` mentions "AWAIT merge tasks t1"
                left
                    `shouldSatisfy` mentions
                        "An epic child merges once reviewed, with no approval wait"
                _ <- errorOf bin repo ["record", "merge.done", prUrlString]
                _ <- called bin repo ["record", "task", "t1", "merged", prUrlString]
                done <- called bin repo ["next"]
                take 1 done `shouldBe` ["RUN one option below"]
                done
                    `shouldContain` [ "  options:"
                                    , "    state record merge.done " <> prUrl <> " - on to gaps"
                                    , "    state record merge.next_round - back to gather, the round loop's next round"
                                    ]

        it
            "passes a child whose PR goes into an epic from its CI to ready, with no wait"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                writeFile repo.prJson (pullRequestInto "epic/limits" True "OPEN")
                (w1, _) <- childOn bin repo parent 1 "t1"
                _ <- called bin w1 (startAt "await_ci")

                deferring <- called bin w1 ["next"]

                recorded deferring `shouldBe` ["await_ci.deferred -> ready"]
                deferring `shouldSatisfy` (not . mentions "HANDBACK")
                leading <- called bin repo ["next"]
                leading `shouldSatisfy` (not . mentions "AWAIT ci")

        it
            "defers a child already waiting on its CI once GitHub says its PR goes into an epic"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                -- No PR's JSON, so the child cannot read its PR's base.
                writeFile repo.prJson "GitHub is down"
                (w1, _) <- childOn bin repo parent 1 "t1"
                _ <- called bin w1 (startAt "await_ci")
                waiting <- called bin w1 ["next"]
                take 1 waiting `shouldBe` ["HANDBACK AWAIT ci the PR"]
                writeFile repo.prJson (pullRequestInto "epic/limits" True "OPEN")

                deferring <- called bin w1 ["next"]

                recorded deferring `shouldBe` ["await_ci.deferred -> ready"]

        it "defers a child whose PR cannot be read once it logged a draft into an epic" $ \repo -> do
            parent <- tenXAtFanOut bin repo
            (w1, _) <- childOn bin repo parent 1 "t1"
            for_
                [ startAt "draft"
                , ["record", "draft.done", prUrlString, "epic/limits", "t1"]
                , startAt "await_ci"
                ]
                (called bin w1)

            deferring <- called bin w1 ["next"]

            recorded deferring `shouldBe` ["await_ci.deferred -> ready"]

        it
            "awaits a finished task's CI after a fixer's push, and leaves the fan-out only once it is in review"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                (_, c1) <- childOn bin repo parent 1 "t1"
                relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]
                for_
                    [ ["task", "t1", "ci", prUrlString]
                    , ["task", "t2", "parked", "out", "of", "scope"]
                    ]
                    (called bin repo . ("record" :))
                waits <- called bin repo ["next"]
                (recorded waits, take 1 waits) `shouldBe` ([], [ciAwaited])
                _ <- called bin repo ["record", "task", "t1", "review", prUrlString]
                left <- called bin repo ["next"]
                recorded left `shouldBe` []

        it
            "prints a line per task it can act on: the resume first, then a free task's spawn"
            $ \repo -> do
                parent <- tenXAtFanOut bin repo
                _ <- called bin repo (taskAdd (plainTask "fix" []))
                (w1, c1) <- childOn bin repo parent 1 "t1"
                qid <- askedQid bin w1 "Confirm" ["the", "plan", "holds?"]
                _ <- called bin repo (ruleOn qid [] "confirmed" "fits t1" "none")
                advice <- called bin repo ["next"]
                take 3 advice
                    `shouldBe` [ resumeWith c1 qid "confirmed"
                               , "SPAWN engineer --task fix background: yes"
                               , "  at engineers: children at work"
                               ]

        it "runs from init to done, its child through the engineer flow" $ \repo -> do
            parent <- flowRun bin repo "10x"
            plan <- writtenPlan repo
            for_
                (toPresented plan <> [["confirm.confirmed"]])
                (called bin repo . ("record" :))
            for_
                [taskAdd ((plainTask "t1" []) {fuel = Low}), ["record", "breakdown.done"]]
                (called bin repo)
            spawn <- called bin repo ["next"]
            take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
            (w1, _) <- childOn bin repo parent 1 "t1"
            -- The task's Fuel is the child's from init: it records none.
            child <- driveOn bin w1 (drop 1 lowPath)
            child `shouldBe` drop 1 lowTranscript
            merging <- called bin repo ["next"]
            recorded merging `shouldBe` []
            for_
                [ ["task", "t1", "merged", prUrlString]
                , ["merge.done", prUrlString]
                , ["gaps.done"]
                ]
                (called bin repo . ("record" :))
            done <- called bin repo ["next"]
            take 1 done `shouldBe` ["DONE " <> prUrl]

        it
            "keeps a round's PR open, loops back to gather with fresh budgets, and respawns the task"
            $ \repo -> do
                parent <- flowRun bin repo "10x"
                writeFile repo.prJson (pullRequest True "OPEN")
                plan <- writtenPlan repo
                let
                    -- Up to confirm, Max's fifty questions asked.
                    questioned =
                        toPresented plan
                            <> concat (replicate 50 [["confirm.questions"], ["present.done"]])
                    -- A round's task, under a fresh id each round.
                    brokenDownAs task =
                        [taskAdd (roundTask task prUrl), ["record", "breakdown.done"]]
                for_
                    (questioned <> [["confirm.confirmed"]])
                    (called bin repo . ("record" :))
                for_ (brokenDownAs "t1") (called bin repo)
                (w1, _) <- childOn bin repo parent 1 "t1"
                skipsReady bin w1
                merging <- called bin repo ["next"]
                recorded merging `shouldBe` []
                merging
                    `shouldSatisfy` mentions
                        "state record merge.next_round - back to gather, the round loop's next round"
                for_
                    (["merge.next_round"] : questioned)
                    (called bin repo . ("record" :))
                _ <- errorOf bin repo ["record", "confirm.questions"]
                _ <- called bin repo ["record", "confirm.confirmed"]
                for_ (brokenDownAs "t1r2") (called bin repo)
                respawn <- called bin repo ["next"]
                take 1 respawn `shouldBe` ["SPAWN engineer --task t1r2 background: yes"]

        it
            "runs another round on a task in review: spawns it under a fresh notes dir, refused while its child runs, kept on READY"
            $ \repo -> do
                parent <- flowRun bin repo "10x"
                writeFile repo.prJson (pullRequest True "OPEN")
                for_
                    (brokenDownTo [t1OfRepo])
                    (called bin repo)
                (w1, _) <- childOn bin repo parent 1 "t1"
                for_
                    [ startAt "ready"
                    , ["record", "ready.done", prUrlString]
                    , ["record", "gaps.done"]
                    ]
                    (called bin w1)
                _ <- called bin w1 ["next"]
                inReview <- called bin repo ["next"]
                recorded inReview `shouldBe` []
                _ <-
                    errorOf
                        bin
                        repo
                        ["record", "task", "t1", "round", "https://example.com/o/r/pull/1"]
                _ <- called bin repo ["record", "task", "t1", "round", prUrlString]
                spawn <- called bin repo ["next"]
                take 1 spawn `shouldBe` ["SPAWN engineer --task t1 background: yes"]
                brief <- called bin repo ["brief", "engineer", "--task", "t1"]
                brief
                    `shouldSatisfy` mentions ("state init --notes /tmp/engineer-o-r-t1-r1/ --parent " <> parent)
                (w2, _) <- childOn bin repo parent 2 "t1"
                _ <- errorOf bin repo ["record", "task", "t1", "round", prUrlString]
                skipsReady bin w2
                kept <- called bin repo ["next"]
                recorded kept `shouldBe` []
                shown <- called bin repo ["show"]
                shown `shouldSatisfy` mentions ("PR kept " <> prUrl)

        it
            "keeps an epic and its tasks' base, head and delivery, and resume prints them in order"
            $ \repo -> do
                parent <- flowRun bin repo "10x"
                _ <-
                    called
                        bin
                        repo
                        ["epic", "open", "limits", "--repo", "o/r", "--branch", "epic/limits"]
                _ <-
                    brokenDown
                        bin
                        repo
                        [ (plainTask "t1" []) {base = OnEpic (epicNamed "limits")}
                        , plainTask "t2" ["t1"]
                        ]
                _ <- called bin repo ["record", "spawning", "t1"]
                (w1, c1) <- childOn bin repo parent 1 "t1"
                relay bin repo ["HANDBACK READY " <> prUrl, "Run: " <> c1]
                head' <- revision w1 "HEAD"
                let epicPr = "https://github.com/o/r/pull/40"
                for_
                    [ ["record", "task", "head", "t1", Text.unpack head']
                    , ["task", "change", "t2", "--base", "on_task:t1"]
                    , ["record", "task", "t1", "delivered", prUrlString]
                    , ["epic", "ready", "limits", "--pr", epicPr]
                    ]
                    (called bin repo)
                resumed <- called bin repo ["resume"]
                ( takeWhile (not . Text.isPrefixOf "child runs:")
                        . dropWhile (/= "owed to the user:")
                        $ resumed
                    )
                    `shouldBe` [ "owed to the user:"
                               , "  - merge epic limits (ready_for_review, " <> Text.pack epicPr <> ")"
                               , "epics:"
                               , "  limits o/r epic/limits ready_for_review " <> Text.pack epicPr
                               , "tasks (breakdown " <> parent <> ":5, in breakdown order):"
                               , "  id  status     at_work  base            pr                             head     child run"
                               , "  t1  delivered  no       on_epic:limits  "
                                    <> prUrl
                                    <> "  "
                                    <> Text.take 7 head'
                                    <> "  "
                                    <> c1
                               , "  t2  planned    no       on_task:t1      -                              -        -          after t1"
                               ]

-- | The children the store lists of this run.
childrenOf :: Repo -> Text -> IO (Either OpenRefusal [Text])
childrenOf repo parent =
    withStore
        patience
        Refresh
        Unsynced
        (storeOf repo)
        (projected shipped)
        (`Store.children` parent)

-- | What a call that must be refused, with exit code 2, printed as its error.
errorOf :: FilePath -> Repo -> [String] -> IO [Text]
errorOf bin repo argv = do
    ran <- state bin repo argv
    ran.code `shouldBe` 2
    pure ran.err

-- | The child, set at ready with nothing to ready, skips it and ends.
skipsReady :: FilePath -> Repo -> IO ()
skipsReady bin child = do
    _ <- called bin child (startAt "ready")
    skipped <- called bin child ["next"]
    recorded skipped `shouldBe` ["ready.skipped -> gaps"]
    for_ [["record", "gaps.done"], ["next"]] (called bin child)

-- | A child's calls from its PR's green CI to its end.
greenToGaps :: [[String]]
greenToGaps =
    startAt "await_ci"
        : map
            ("record" :)
            [["await_ci.green"], ["ready.done", prUrlString], ["gaps.done"]]

-- | What a lead records from gather to the present of the plan at this path.
toPresented :: FilePath -> [[String]]
toPresented plan =
    [ ["gather.enough"]
    , ["gather/notes.done"]
    , ["skip_derisk.run"]
    , ["derisk.enough"]
    , ["derisk/notes.done"]
    , ["plan.done", plan]
    , ["skip_refine.run"]
    , ["simplify_plan.done"]
    , ["generalize_plan.done"]
    , ["standards_plan.done"]
    , ["align_plan.done"]
    , ["present.done"]
    ]

-- | Task t1 with its GitHub repo named, as the notes dir of its brief needs.
t1OfRepo :: Task
t1OfRepo = (plainTask "t1" []) {repo = Just (Event.Repo "o" "r")}

-- | The line that resumes a child with this question's answer.
resumeWith :: Text -> Text -> Text -> Text
resumeWith child qid answer =
    "RESUME "
        <> child
        <> " with the answer to "
        <> qid
        <> ": "
        <> answer
        <> resumeTail child

-- | The line that has the lead triage task t1's child, stopped as this says.
triageOf :: Text -> Text -> Text
triageOf child stopped =
    "RUN state retry t1 --why <why> | state retry t1 --reopen --why <why> | state ask --kind <kind> --from "
        <> child
        <> " <question> - triage: "
        <> stopped

-- | How many of the rows reopen the run.
reopens :: [Text] -> Int
reopens = length . filter ("\"reopened\"" `Text.isInfixOf`)

-- | The output names the call that rejoins this run.
printsRejoin :: Text -> [Text] -> Bool
printsRejoin run = mentions ("state init --resume " <> run)
