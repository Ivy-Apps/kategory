{- | The e2e scenarios of #360 on the built @state@ binary: the engineer flow
from init to its end, its questions, and the events it refuses.
-}
module App.E2E.FlowSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Run.Testlib.RunGen (refinedTranscript)
import System.FilePath ((</>))
import Test.Hspec (Spec, it, shouldBe, shouldContain, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    it "runs the engineer flow at Balanced from init to its end" $ \repo -> do
        transcript <- drive bin repo balancedPath
        transcript `shouldBe` balancedTranscript
        done <- called bin repo ["next"]
        take 6 done
            `shouldBe` [ "DONE " <> prUrl
                       , "  at the end: the flow is done"
                       , "  title the run: state record title \"<words>\""
                       , "  fuel: balanced"
                       , "  changed lines: 1"
                       , "  PR: " <> prUrl <> " (draft)"
                       ]

    it
        "takes questions on the plan, then an adjust that gathers again, then a confirm on to draft"
        $ \repo -> do
            let proposed = throughDerisk <> [Planned] <> refinePasses
            adjusted <-
                drive
                    bin
                    repo
                    ( Record ["fuel.set", "balanced"]
                        : proposed
                            <> [ Record ["confirm.questions"]
                               , Record ["present.done"]
                               , Record ["confirm.adjusted"]
                               , Record ["adjust.done", "one module, not two"]
                               ]
                    )
            atGather <- called bin repo ["next"]
            confirmed <- driveOn bin repo (proposed <> [Record ["confirm.confirmed"]])
            (adjusted, filter (Text.isInfixOf "Re-plan for") atGather, confirmed)
                `shouldBe` ( [ "fuel.set -> gather"
                             , "gather.enough -> gather/notes"
                             , "gather/notes.done -> skip_derisk"
                             , "skip_derisk.run -> derisk"
                             , "derisk.enough -> derisk/notes"
                             , "derisk/notes.done -> plan"
                             ]
                                <> refinedTranscript
                                <> [ "confirm.questions -> present"
                                   , "present.done -> confirm"
                                   , "confirm.adjusted -> adjust"
                                   , "adjust.done -> gather"
                                   ]
                           , ["  Re-plan for: one module, not two"]
                           , [ "gather.enough -> gather/notes"
                             , "gather/notes.done -> skip_derisk"
                             , "skip_derisk.run -> derisk"
                             , "derisk.enough -> derisk/notes"
                             , "derisk/notes.done -> plan"
                             ]
                                <> refinedTranscript
                                <> ["confirm.confirmed -> draft"]
                           )

    it
        "still asks Confirm after the 20th question round at Balanced, its cap shown beside it"
        $ \repo -> do
            _ <-
                drive
                    bin
                    repo
                    ( Record ["fuel.set", "balanced"]
                        : throughDerisk
                            <> [Planned]
                            <> refinePasses
                            <> concat (replicate 20 [Record ["confirm.questions"], Record ["present.done"]])
                    )
            atCap <- called bin repo ["next"]
            (take 1 atCap, filter (Text.isInfixOf "Questions: ") atCap)
                `shouldBe` ( ["ASK Confirm the presented plan: confirmed, or adjusted, or questions?"]
                           , ["  Questions: 20 of 20 used, none left"]
                           )
            -- The user asks questions first: extend, then the 21st round, with Confirm asked once.
            _ <-
                driveOn
                    bin
                    repo
                    [ AskUser "Confirm" ["the", "plan", "holds?"]
                    , Record ["extend", "the", "user", "asks", "questions", "first"]
                    ]
            extended <- called bin repo ["next"]
            path <- driveOn bin repo [Record ["confirm.questions"]]
            (filter (Text.isPrefixOf "ASK") extended, path)
                `shouldBe` ([], ["confirm.questions -> present"])

    it
        "runs a user's round on an existing PR: GitHub's PR is its draft, unasked, and ready is skipped"
        $ \repo -> do
            _ <- startedIn bin repo ["--notes", repo.notes, "--pr", roundUrlString]
            transcript <- driveOn bin repo roundPath
            transcript
                `shouldBe` take (length lowTranscript - 2) lowTranscript
                    <> ["ready.skipped -> gaps", "gaps.done -> out"]
            done <- called bin repo ["next"]
            take 1 done `shouldBe` ["DONE " <> Text.pack roundUrlString]

    it
        "walks an architect's talk: a labelled explain, a researcher, a child engineer spawned on its prompt, a 10x's prompt given, enough waiting for the child, and an end naming the notes and its PR"
        $ \repo -> do
            architect <- flowRun bin repo "architect"
            explained <-
                driveOn bin repo [Record ["fuel.set", "low"], Record ["architect.explain"]]
            _ <-
                called
                    bin
                    repo
                    [ "note"
                    , "--topic"
                    , "design"
                    , "--tier"
                    , "core"
                    , "--label"
                    , "Idea"
                    , "one"
                    , "store"
                    ]
            talked <-
                driveOn
                    bin
                    repo
                    ( [ Record ["explain.done"]
                      , Record ["architect.research"]
                      , Spawn "researcher"
                      ]
                        <> spawnsOnPrompt repo
                    )
            w1 <- worktree repo "w1"
            child <- directChild bin w1 architect "n1"
            prompted <-
                driveOn bin repo [Record ["architect.prompt"], Record ["prompt_kind.engineer"]]
            capped <- state bin repo ["record", "prompt_how.spawn"]
            ended <-
                driveOn
                    bin
                    repo
                    [ Record ["prompt_how.give"]
                    , Record ["brief.written", repo.notes </> "prompt-given.md"]
                    , Record ["architect.prompt"]
                    , Record ["prompt_kind.10x"]
                    , Record ["10x/brief.written", repo.notes </> "prompt-10x.md"]
                    , Record ["architect.enough"]
                    , HandsBack "researcher" researched
                    , Record ["architect/notes.done"]
                    ]
            waiting <- called bin repo ["next"]
            _ <-
                succeeded
                    =<< stateIn
                        bin
                        repo
                        ("READY https://github.com/o/r/pull/7\nRun: " <> Text.unpack child)
                        ["handback", "engineer", "--child", Text.unpack child]
            done <- called bin repo ["next"]
            labelled <-
                called
                    bin
                    repo
                    [ "sql"
                    , "select n.text from notes n join labels l on l.run_id = n.run_id and l.event_seq = n.id where l.label = 'Idea'"
                    ]
            ( explained <> talked <> prompted <> ended
                , (capped.code, take 1 capped.err)
                , take 1 waiting
                , take 1 done
                , drop 1 labelled
                )
                `shouldBe` (
                               [ "fuel.set -> architect"
                               , "architect.explain -> explain"
                               , "explain.done -> architect"
                               , "architect.research -> architect/research"
                               , "architect/research.spawned -> architect"
                               , "architect.prompt -> prompt_kind"
                               , "prompt_kind.engineer -> prompt_how"
                               , "prompt_how.spawn -> spawn/brief"
                               , "spawn/brief.written -> spawn_delegates"
                               , "architect.prompt -> prompt_kind"
                               , "prompt_kind.engineer -> prompt_how"
                               , "prompt_how.give -> brief"
                               , "brief.written -> architect"
                               , "architect.prompt -> prompt_kind"
                               , "prompt_kind.10x -> 10x/brief"
                               , "10x/brief.written -> architect"
                               , "architect.enough -> architect/researchers"
                               , "architect/research.handed_back -> architect/researchers"
                               , "span_ended -> architect/notes"
                               , "architect/notes.done -> delegates"
                               ]
                           ,
                               ( 2
                               ,
                                   [ "state record: the spend at prompt_how - Spawned engineers allows 1 at this Fuel, all spent"
                                   ]
                               )
                           , ["RUN end your turn"]
                           ,
                               [ "DONE "
                                    <> Text.pack (repo.notes </> "notes.md")
                                    <> " https://github.com/o/r/pull/7"
                               ]
                           , ["one store"]
                           )

    it
        "ends an upgrader run at mode stop: detect names the detector and its report, and the end names the notes"
        $ \repo -> do
            _ <- flowRun bin repo "upgrader"
            atDetect <- driveOn bin repo [Record ["fuel.set", "low"]]
            detectText <- called bin repo ["next"]
            atMode <- driveOn bin repo [Record ["detect.done"]]
            modeText <- called bin repo ["next"]
            stopped <- driveOn bin repo [Record ["mode.stop"]]
            done <- called bin repo ["next"]
            ( atDetect <> atMode <> stopped
                , [ named
                  | named <- ["upgrader-detect", "detect.json", "notes.md"]
                  , not (any (named `Text.isInfixOf`) detectText)
                  ]
                , filter ("state record mode." `Text.isInfixOf`) modeText
                , take 1 done
                )
                `shouldBe` ( ["fuel.set -> detect", "detect.done -> mode", "mode.stop -> out"]
                           , []
                           ,
                               [ "    state record mode.bootstrap - on to gather"
                               , "    state record mode.stop - the flow ends"
                               ]
                           , ["DONE " <> Text.pack (repo.notes </> "notes.md")]
                           )

    it
        "bootstraps an upgrader run: gathers, plans, files the issue, writes the 10x's prompt, and the end names the notes and the issue"
        $ \repo -> do
            _ <- flowRun bin repo "upgrader"
            walked <-
                driveOn
                    bin
                    repo
                    ( [ Record ["fuel.set", "balanced"]
                      , Record ["detect.done"]
                      , Record ["mode.bootstrap"]
                      ]
                        <> throughDerisk
                        <> [Planned]
                        <> refinePasses
                        <> [ Record ["confirm.confirmed"]
                           , Record ["ticket.written", "https://github.com/o/r/issues/9"]
                           , Record ["10x/brief.written", repo.notes </> "prompt-10x.md"]
                           ]
                    )
            done <- called bin repo ["next"]
            (walked, take 1 done)
                `shouldBe` ( [ "fuel.set -> detect"
                             , "detect.done -> mode"
                             , "mode.bootstrap -> gather"
                             , "gather.enough -> gather/notes"
                             , "gather/notes.done -> skip_derisk"
                             , "skip_derisk.run -> derisk"
                             , "derisk.enough -> derisk/notes"
                             , "derisk/notes.done -> plan"
                             ]
                                <> refinedTranscript
                                <> [ "confirm.confirmed -> adopt"
                                   , "adopt.done -> ticket"
                                   , "ticket.written -> 10x/brief"
                                   , "10x/brief.written -> out"
                                   ]
                           ,
                               [ "DONE "
                                    <> Text.pack (repo.notes </> "notes.md")
                                    <> " https://github.com/o/r/issues/9"
                               ]
                           )

    it
        "keeps a fleet run at its hub: two bursts of research, a handover, a new session's resume with its meters, and an end two voids undo"
        $ \repo -> do
            run <- fleetAtHub bin hookBin repo
            let onHub =
                    filter (\line -> any (`Text.isPrefixOf` line) ["  at ", "  Researchers: "])
                -- One researcher spawned and handed back: where the run is then.
                burst agent = do
                    _ <- driveOn bin repo [Record ["fleet.research"]]
                    _ <- workerAt hookBin repo Null agent
                    onHub <$> called bin repo ["next"]
            bursts <- traverse burst ["a1", "a2"]
            handBacks <- length <$> eventsOf ["fleet/research.handed_back"] repo run
            relayedTo "s2" bin hookBin repo run
            resumed <- called bin repo ["next"]
            ended <- driveOn bin repo [Record ["fleet.enough"], Record ["fleet/notes.done"]]
            done <- called bin repo ["next"]
            -- Another fleet run of the store, ended too: seqs count per run.
            other <- worktree repo "w2"
            _ <- startedIn bin other ["--notes", repo.root </> "n2", "--flow", "fleet"]
            _ <-
                driveOn
                    bin
                    other
                    [ Record ["fuel.set", "low"]
                    , Record ["fleet.enough"]
                    , Record ["fleet/notes.done"]
                    ]
            -- The undo query of the chief skill, then its voids.
            undo <-
                called
                    bin
                    repo
                    [ "sql"
                    , "SELECT seq, type FROM events WHERE run_id = '"
                        <> Text.unpack run
                        <> "' AND type IN ('fleet.enough', 'fleet/notes.done') ORDER BY seq DESC"
                    ]
            for_ (drop 1 undo) $ \row ->
                called
                    bin
                    repo
                    ["void", Text.unpack (Text.takeWhile (/= '\t') row), "ended in error"]
            reopened <- called bin repo ["next"]
            let hubAt used = ["  at fleet: a branch you pick", "  Researchers: " <> used]
            ( bursts
                , handBacks
                , onHub resumed
                , ended
                , take 1 done
                , onHub reopened
                )
                `shouldBe` ( [hubAt "1 of 50 used, 49 left", hubAt "2 of 50 used, 48 left"]
                           , 2
                           , hubAt "2 of 50 used, 48 left"
                           , ["fleet.enough -> fleet/notes", "fleet/notes.done -> out"]
                           , ["DONE " <> Text.pack (repo.notes </> "notes.md")]
                           , hubAt "2 of 50 used, 48 left"
                           )

    it "gives the session that resumes a fleet run its rule, answer and research" $
        \repo -> do
            run <- fleetAtHub bin hookBin repo
            _ <- called bin repo ["record", "instructed", "rule", "category means kategory"]
            qid <- askedQid bin repo "Design" ["which", "template?"]
            _ <- called bin repo ["answer", Text.unpack qid, "the", "small", "one"]
            writeFile (repo.notes </> "setups.md") "the setups compared"
            _ <-
                called
                    bin
                    repo
                    ["artifact", repo.notes </> "setups.md", "--kind", "research", "--tier", "core"]
            relayedTo "s2" bin hookBin repo run
            packet <- called bin repo ["resume"]
            filter
                ( \line ->
                    any (`Text.isInfixOf` line) ["category means", "which template?", "setups.md"]
                )
                packet
                `shouldBe` [ "  5 rule \"category means kategory\""
                           , "  " <> qid <> " Design: which template? - the small one"
                           , "research "
                                <> run
                                <> ":9 "
                                <> Text.pack (repo.notes </> "setups.md")
                                <> " ~5 tok: the setups compared"
                           ]

    it
        "rules on its child's Design question once it spawned the child on its prompt, and still asks the user its own"
        $ \repo -> do
            architect <- flowRun bin repo "architect"
            _ <- driveOn bin repo (Record ["fuel.set", "low"] : spawnsOnPrompt repo)
            w1 <- worktree repo "w1"
            child <- directChild bin w1 architect "n1"
            qid <-
                askedQid bin repo "Design" ["--from", Text.unpack child, "which", "store?"]
            triage <- called bin repo ["next"]
            ruled <- state bin repo (sqliteRuled qid)
            _ : own <- called bin repo ["ask", "--kind", "Design", "which", "queue?"]
            ( take 1 triage
                , ruled.code
                , map ("ASK user" `Text.isPrefixOf`) own
                )
                `shouldBe` (
                               [ "RUN state rule "
                                    <> qid
                                    <> " --answer <answer> --why <why> --cost <cost> - Design "
                                    <> qid
                                    <> ": which store?"
                               ]
                           , 0
                           , [True]
                           )

    it "refuses init --pr of no GitHub PR URL in the house format" $ \repo -> do
        refused <-
            state
                bin
                repo
                ["init", "--notes", repo.notes, "--pr", "https://github.com/o/r/issues/7"]
        (refused.code, refused.err)
            `shouldBe` ( 2
                       ,
                           [ "state init: --pr https://github.com/o/r/issues/7 - the PR is a GitHub PR URL, https://github.com/<owner>/<repo>/pull/<n>"
                           , "fix: state init --notes <dir> --pr https://github.com/<owner>/<repo>/pull/<n>"
                           ]
                       )

    it "starts a review with the deadline and the spawner its harness names" $ \repo -> do
        let harnessed =
                exporting
                    "STATE_SPAWNER"
                    "spawn_agents"
                    (exporting "REVIEW_DEADLINE" "1796904000" repo)
        _ <-
            startedIn
                bin
                harnessed
                ["--notes", repo.notes, "--flow", "review", "--base", "main"]
        started <-
            called
                bin
                repo
                [ "sql"
                , "SELECT data ->> '$.deadline', data ->> '$.interface' FROM events WHERE type = 'started'"
                ]
        drop 1 started
            `shouldBe` [ "2026-12-10T12:00:00.000Z\t[\"ask_user\",\"await\",\"notify\",\"hooks\",\"background\",\"spawner\"]"
                       ]

    it "starts a run with the continuer its harness names, and no spawner" $ \repo -> do
        _ <-
            startedIn
                bin
                (exporting "STATE_CONTINUER" "SendMessage" repo)
                ["--notes", repo.notes, "--flow", "review", "--base", "main"]
        started <-
            called
                bin
                repo
                ["sql", "SELECT data ->> '$.interface' FROM events WHERE type = 'started'"]
        drop 1 started
            `shouldBe` ["[\"ask_user\",\"await\",\"notify\",\"hooks\",\"background\",\"continuer\"]"]

    it "starts a run with no deadline and no spawner when its harness names neither" $ \repo -> do
        _ <-
            startedIn bin repo ["--notes", repo.notes, "--flow", "review", "--base", "main"]
        started <-
            called
                bin
                repo
                [ "sql"
                , "SELECT data ->> '$.deadline', data ->> '$.interface' FROM events WHERE type = 'started'"
                ]
        drop 1 started
            `shouldBe` ["\\N\t[\"ask_user\",\"await\",\"notify\",\"hooks\",\"background\"]"]

    it "refuses init under a REVIEW_DEADLINE that is no time, and starts no run" $ \repo -> do
        refused <-
            state
                bin
                (exporting "REVIEW_DEADLINE" "tomorrow" repo)
                ["init", "--notes", repo.notes, "--flow", "review", "--base", "main"]
        shown <- state bin repo ["show"]
        (refused.code, refused.err, shown.code == 0)
            `shouldBe` ( 2
                       ,
                           [ "state init: REVIEW_DEADLINE tomorrow - it is no whole number of seconds since the Unix epoch"
                           , "fix: unset REVIEW_DEADLINE  # a run with no deadline; else export it as epoch seconds"
                           ]
                       , False
                       )

    it
        "exits a clean review on to describe, runs on to its end, and takes a title there"
        $ \repo -> do
            transcript <- drive bin repo cleanPath
            transcript `shouldBe` cleanTranscript
            done <- called bin repo ["next"]
            take 1 done `shouldBe` ["DONE " <> prUrl]
            done `shouldContain` ["  title the run: state record title \"<words>\""]
            _ <- called bin repo ["record", "title", "Add the title event"]
            rows <- dumped bin repo
            filter ("Add the title event" `Text.isInfixOf`) rows
                `shouldSatisfy` any ("titled" `Text.isInfixOf`)

    it
        "runs the engineer flow at Low from init to its end with one researcher, the kernel recording each skip: derisk, refine, refactor and polish"
        $ \repo -> do
            transcript <- drive bin repo lowPath
            transcript `shouldBe` lowTranscript
            done <- called bin repo ["next"]
            take 1 done `shouldBe` ["DONE " <> prUrl]

    it "refuses an event with no arrow: exit 2, a fix line, and next warns" $ \repo -> do
        _ <- drive bin repo [Record ["fuel.set", "balanced"]]
        refused <- state bin repo ["record", "ready.done", prUrlString]
        (refused.code, refused.err)
            `shouldBe` ( 2
                       ,
                           [ "state record: ready.done - no such arrow out of gather"
                           , "fix: state record gather.enough"
                           , "fix: state record gather.interview"
                           , "fix: state record gather.research"
                           ]
                       )
        rows <- dumpOf bin repo =<< runOf bin repo
        [ snd (Text.breakOn "\"data\":" row)
          | row <- rows
          , "\"type\":\"refused\"" `Text.isInfixOf` row
          ]
            `shouldBe` [ "\"data\":{\"code\":\"no_edge\",\"message\":\"ready.done - no such arrow out of gather\",\"fix\":\"state record gather.enough\\nfix: state record gather.interview\\nfix: state record gather.research\"}}"
                       ]
        warned <- called bin repo ["next"]
        take 5 warned
            `shouldBe` [ "RUN one option below"
                       , "refused: ready.done - no such arrow out of gather"
                       , "fix: state record gather.enough"
                       , "fix: state record gather.interview"
                       , "fix: state record gather.research"
                       ]
        _ <- called bin repo ["record", "gather.enough"]
        moved <- called bin repo ["next"]
        moved `shouldSatisfy` (not . mentions "refused:")

    it
        "refuses an unknown event, listing the gather's picks and fixing it by state next, unlogged"
        $ \repo -> do
            _ <- drive bin repo [Record ["fuel.set", "balanced"]]
            before <- logLines bin repo
            refused <- state bin repo ["record", "gather.bogus"]
            after <- logLines bin repo
            (refused.code, refused.err, after - before)
                `shouldBe` ( 2
                           ,
                               [ "state record: no event gather.bogus - at gather the run takes gather.enough, gather.interview, gather.research, extend"
                               , "fix: state next"
                               ]
                           , 0
                           )

    it
        "refuses an unknown event with no run, listing every event and fixing it by the help"
        $ \repo -> do
            refused <- state bin repo ["record", "bogus"]
            ( refused.code
                , map
                    ( Text.isPrefixOf
                        "state record: no event bogus - the events are gap, instructed, decision, fact, user_needed, title, research.spawned, "
                    )
                    (take 1 refused.err)
                , drop 1 refused.err
                )
                `shouldBe` (2, [True], ["fix: state help"])

    it "takes a question's kind in any case" $ \repo -> do
        _ <- startedRun bin repo
        asked <-
            traverse
                (\(kind, store) -> state bin repo ["ask", "--kind", kind, "which", store])
                [("design", "store?"), ("DESIGN", "queue?"), ("Design", "cache?")]
        map (.code) asked `shouldBe` [0, 0, 0]

    it "refuses a ruling's unquoted words, telling to quote them" $ \repo -> do
        (w1, qid) <- childQuestion bin repo
        unquoted <-
            state
                bin
                w1
                [ "rule"
                , Text.unpack qid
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
        (unquoted.code, unquoted.err)
            `shouldBe` ( 2
                       ,
                           [ "state rule: --answer, --why and --cost - each takes one word: quote a longer one"
                           , "fix: state rule " <> qid <> " --answer \"<a>\" --why \"<w>\" --cost \"<c>\""
                           ]
                       )

    it "takes a ruling's quoted words as one answer, why and cost" $ \repo -> do
        (w1, qid) <- childQuestion bin repo
        _ <-
            called
                bin
                w1
                (ruleOn qid [] "use Y" "it is simpler" "none")
        shown <- called bin w1 ["show"]
        shown
            `shouldContain` ["  Ruling " <> qid <> " Pick: use Y - it is simpler - none"]

    it
        "asks the user a Design question before the plan is confirmed, and rules on one after"
        $ \repo -> do
            let proposed = throughDerisk <> [Planned] <> refinePasses
                askDesign what = called bin repo ["ask", "--kind", "Design", "which", what]
            _ <- drive bin repo (Record ["fuel.set", "balanced"] : proposed)
            _ : planning <- askDesign "store?"
            _ <- driveOn bin repo [Record ["confirm.confirmed"]]
            asked : confirmed <- askDesign "queue?"
            let qid = Text.drop (Text.length "asked ") asked
            forward <- state bin repo ["forward", Text.unpack qid]
            _ <- called bin repo (sqliteRuled qid)
            shown <- called bin repo ["show"]
            ( map ("ASK user" `Text.isPrefixOf`) planning
                , confirmed
                , (forward.code, forward.err)
                , filter (Text.isInfixOf ("Ruling " <> qid)) shown
                )
                `shouldBe` ( [True]
                           , ["ANSWER yourself"]
                           ,
                               ( 2
                               ,
                                   [ "state forward: a forward of Design to the user - the plan is confirmed: this run rules on it, the user reviews the PR"
                                   , "fix: state rule "
                                        <> qid
                                        <> " --answer \"<answer>\" --why \"<why>\" --cost \"<cost>\""
                                   ]
                               )
                           , ["  Ruling " <> qid <> " Design: sqlite - one file - none"]
                           )

    it "refuses a question id that is not open, listing the open ones" $ \repo -> do
        run <- startedRun bin repo
        qid <- askedQid bin repo "Design" ["which", "store?"]
        refused <-
            traverse
                (\raw -> state bin repo ["forward", raw])
                ["q1", Text.unpack run <> ":99"]
        [ ( ran.code
          , drop 1 (Text.splitOn " - " (Text.concat (take 1 ran.err)))
          , drop 1 ran.err
          )
          | ran <- refused
          ]
            `shouldBe` replicate 2 (2, ["it is not open; open: " <> qid], ["fix: state pending"])

-- | The @state rule@ call that answers this question: sqlite, one file, at no cost.
sqliteRuled :: Text -> [String]
sqliteRuled qid = ruleOn qid [] "sqlite" "one file" "none"

-- | A fleet run at Low with the user's goal, at its hub; its id.
fleetAtHub :: FilePath -> FilePath -> Repo -> IO Text
fleetAtHub bin hookBin repo = do
    run <- leadRun bin hookBin repo ["--flow", "fleet"]
    _ <- called bin repo ["record", "instructed", "goal", "run my agents"]
    _ <- driveOn bin repo [Record ["fuel.set", "low"]]
    pure run

-- | Hands the run over at its context limit, and this session resumes it.
relayedTo :: Text -> FilePath -> FilePath -> Repo -> Text -> IO ()
relayedTo session bin hookBin repo run = do
    _ <- called bin repo contextHandover
    _ <- called bin repo relaySuccessor
    void $ resumedBy session bin hookBin repo run
