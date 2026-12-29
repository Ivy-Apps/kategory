{- | The e2e scenarios of #360 on the built @state@ binary: snapshots, resume
and reopen, the refusals of init, override, void and move.
-}
module App.E2E.ResumeSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.Testlib.World (nextAt)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Show (utf8Bytes)
import Shared.Stored.StepArtifact (Task (worktree), shellPath)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Concurrently (bothAtOnce)
import Shared.Testlib.TaskFixtures (plainTask)
import System.Directory (
    createDirectory,
    emptyPermissions,
    removeFile,
    setPermissions,
 )
import System.FilePath ((</>))
import Test.Hspec (
    Spec,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    it
        "keeps a file's snapshot past its deletion: handover re-registers the edited one, skips the deleted one"
        $ \repo -> do
            run <- Text.unpack <$> goalRun bin repo
            writeFile (repo.work </> "notes.md") "v1\n"
            writeFile (repo.work </> "b.md") "b\n"
            _ <- called bin repo (notesArtifact "notes.md")
            _ <- called bin repo (notesArtifact "b.md")
            writeFile (repo.work </> "notes.md") "v2\n"
            removeFile (repo.work </> "b.md")
            handedOver <- called bin repo contextHandover
            removeFile (repo.work </> "notes.md")
            newer <- called bin repo ["show", run <> ":5"]
            original <- called bin repo ["show", run <> ":4"]
            ( any ("skipped " `Text.isPrefixOf`) handedOver
                , any
                    (Text.isSuffixOf "b.md: gone or unreadable, its last snapshot kept")
                    handedOver
                , newer
                , original
                )
                `shouldBe` (True, True, ["v2"], ["b"])

    it
        "resumes from a file's snapshot past its deletion: register, delete, hand over, resume, show"
        $ \repo -> do
            run <- goalRun bin repo
            let notes = repo.work </> "notes.md"
            writeFile notes "v1\n"
            _ <- called bin repo (notesArtifact "notes.md")
            removeFile notes
            _ <- called bin repo contextHandover
            resumed <- called bin repo ["resume"]
            shown <- called bin repo ["show", Text.unpack run <> ":3"]
            ( filter (Text.isInfixOf "state show") resumed
                , filter (Text.isPrefixOf "  1. ") resumed
                , shown
                )
                `shouldBe` ( ["  notes.md  ~1  state show " <> run <> ":3"]
                           , ["  1. go on"]
                           , ["v1"]
                           )

    it "lists a decision the lead logged" $ \repo -> do
        run <- goalRun bin repo
        _ <-
            called
                bin
                repo
                ["record", "decision", "Kept SQLite, a server adds a service", "--important"]
        resumed <- called bin repo ["resume"]
        take 2 (dropWhile (/= "decided without the user (1):") resumed)
            `shouldBe` [ "decided without the user (1):"
                       , "  "
                            <> Text.take 8 run
                            <> ":3 by the lead, important: Kept SQLite, a server adds a service"
                       ]

    it
        "prints a long packet in pages: each names the command of the next one, up to the last, and joined they hold it all"
        $ \repo -> do
            _ <- goalRun bin repo
            let steps = ["step-" <> Text.replicate 1000 (tshow n) | n <- [1 .. 9 :: Int]]
                note n =
                    [ "note"
                    , "--tier"
                    , "core"
                    , "--topic"
                    , "t" <> show n
                    , Text.unpack (Text.unwords steps)
                    ]
            for_ [1 .. 5 :: Int] (called bin repo . note)

            printed <- pagesFrom bin repo ["resume"]

            map ((<= 25000) . utf8Bytes . Text.unlines) printed
                `shouldBe` (True <$ printed)
            [n | (n, page) <- zip [1 ..] printed, "this is the last page" `elem` page]
                `shouldBe` [length printed]
            length printed `shouldSatisfy` (> 1)
            -- Two lines are around a page's body: its number, and the next command or that it is the last.
            let joined = Text.concat (foldMap (init . drop 1) printed)
            map (`Text.count` joined) steps `shouldBe` (5 <$ steps)

    it "resumes a moved run at its new worktree" $ \repo -> do
        _ <- startedRun bin repo
        target <- worktree repo "target"
        top <- topLevel target
        _ <- called bin repo ["move", target.work]
        resumed <- called bin target ["resume"]
        filter (Text.isPrefixOf "  worktree: ") resumed
            `shouldBe` ["  worktree: " <> top <> "   repo: none"]

    it
        "takes a run over in a new worktree once its own is deleted: binds, writes, names the new worktree, restores its notes"
        $ \repo -> do
            old <- worktree repo "old"
            run <- goalRun bin old
            let plan = repo.notes </> "plan.md"
            writeFile plan "the plan\n"
            _ <- called bin old (notesArtifact plan)
            _ <- called bin old contextHandover
            git repo ["worktree", "remove", "--force", old.work]
            removeFile plan
            new <- worktree repo "new"
            top <- topLevel new
            _ <- hooked hookBin new "begin" (typed new "engineer")

            printed <- resumedBy "s1" bin hookBin new run
            routed <- hooked hookBin new "route" (edited new Null)
            gap <- state bin new ["record", "gap", "--source", "harness", "a gap"]
            restored <- readFile plan

            ( take 2 printed
                , filter (Text.isPrefixOf "  worktree: ") printed
                , routed
                , gap.code
                , restored
                )
                `shouldBe` (
                               [ "resumed " <> run
                               , "run " <> run
                               ]
                           , ["  worktree: " <> top <> "   repo: none"]
                           , []
                           , 0
                           , "the plan\n"
                           )

    it
        "takes one of two live runs over when both, their worktrees gone, resume into one worktree at once"
        $ \repo -> do
            a <- worktree repo "a"
            b <- worktree repo "b"
            runA <- startedIn bin a ["--notes", repo.root </> "notes-a"]
            runB <- startedIn bin b ["--notes", repo.root </> "notes-b"]
            git repo ["worktree", "remove", "--force", a.work]
            git repo ["worktree", "remove", "--force", b.work]
            target <- worktree repo "target"
            codes <- newIORef []
            let resume run = do
                    ran <- state bin target ["init", "--resume", Text.unpack run]
                    atomicModifyIORef' codes (\seen -> (ran.code : seen, ()))
            bothAtOnce (resume runA) (resume runB)
            sort <$> readIORef codes `shouldReturn` [0, 2]

    it
        "reopens a stopped run from another worktree: refused without --reopen, then kept at its own worktree, which it names, where it stopped"
        $ \repo -> do
            old <- worktree repo "old"
            run <- goalRun bin old
            going <- called bin old ["next"]
            _ <- called bin old stoppedWrong
            new <- worktree repo "new"

            refused <- state bin new ["init", "--resume", Text.unpack run]
            printed <-
                called
                    bin
                    new
                    ["init", "--resume", Text.unpack run, "--reopen", "the plan holds"]
            after <- called bin old ["next"]
            rows <- dumpOf bin old run

            ( refused.code
                , drop 1 refused.err
                , take 1 printed
                , [ kind
                  | row <- rows
                  , kind <- ["\"reopened\"", "\"worktree_moved\""]
                  , kind `Text.isInfixOf` row
                  ]
                , take 1 after
                )
                `shouldBe` ( 2
                           ,
                               [ "fix: state init --resume "
                                    <> run
                                    <> " --reopen \"<why>\" takes it over where it stopped"
                               ]
                           , ["resumed " <> run]
                           , ["\"reopened\""]
                           , take 1 going
                           )
            printed `shouldContain` [nextAt old.work]

    it
        "keeps a 10x run in its run directory when its relayed lead resumes it from the worktree it was launched in, and routes its state calls there"
        $ \repo -> do
            let tenX = repo.root </> "tenx"
            createDirectory tenX
            git repo {work = tenX} ["init", "-q"]
            run <-
                initBound
                    bin
                    hookBin
                    repo
                    Null
                    repo {work = tenX}
                    ["--notes", tenX, "--flow", "10x", "--goal", "ship it"]
            _ <- called bin repo {work = tenX} contextHandover

            printed <- resumedBy "s1" bin hookBin repo run
            said <- hooked hookBin repo "route" (ranIn repo Null "state next")
            moved <- movesOf bin repo run

            printed `shouldContain` [nextAt tenX]
            replyField "decision" said `shouldBe` Just "deny"
            replyField "reason" said
                `shouldSatisfy` any
                    (("fix: cd " <> Text.pack tenX <> " && state next\n") `Text.isSuffixOf`)
            moved `shouldBe` []

    it
        "resumes a 10x's task engineer and its review child in their own worktrees, as the 10x's lead resumes it, all from another worktree"
        $ \repo -> do
            _ <-
                startedIn bin repo ["--notes", repo.notes, "--flow", "10x", "--goal", "ship it"]
            w1 <- worktree repo "w1"
            _ <- brokenDown bin repo [(plainTask "t1" []) {worktree = shellPath w1.work}]
            let engineer = w1 {notes = repo.root </> "n1"}
            engineerRun <-
                runStarted
                    =<< briefedInit bin repo ["brief", "engineer", "--task", "t1"] repo engineer.notes
            _ <- driveOn bin engineer [Override "spawn_review", Commit]
            (reviewRun, lead) <-
                briefedChild
                    bin
                    engineer
                    ["brief", "review-lead"]
                    repo
                    (repo.root </> "review-notes")
            tenXRun <- runOf bin repo
            other <- worktree repo "other"

            resumed <-
                traverse
                    (\run -> called bin other ["init", "--resume", Text.unpack run])
                    [tenXRun, engineerRun, reviewRun]
            moved <-
                traverse
                    (uncurry (movesOf bin))
                    [(repo, tenXRun), (w1, engineerRun), (lead, reviewRun)]

            map (filter (" && state next" `Text.isSuffixOf`)) resumed
                `shouldBe` [ [nextAt at]
                           | at <- [repo.work, w1.work, lead.work]
                           ]
            moved `shouldBe` [[], [], []]

    it "reopens a stopped run with no stale refusal of an event after its stop" $ \repo -> do
        run <- goalRun bin repo
        going <- called bin repo ["next"]
        _ <- called bin repo stoppedWrong
        late <- state bin repo ["record", "fuel.set", "balanced"]
        _ <-
            called
                bin
                repo
                ["init", "--resume", Text.unpack run, "--reopen", "the plan holds"]
        after <- called bin repo ["next"]
        (late.code, after) `shouldBe` (2, going)

    it
        "logs a plan.done whose plan may not be read, with no artifact, and names the path"
        $ \repo -> do
            _ <- drive bin repo (Record ["fuel.set", "balanced"] : throughDerisk)
            let plan = repo.work </> "plan.md"
            writeFile plan "the plan"
            setPermissions plan emptyPermissions
            ran <- called bin repo ["record", "plan.done", plan]
            (take 1 ran, filter ("recorded " `Text.isPrefixOf`) ran)
                `shouldBe` (
                               [ "file_unreadable "
                                    <> Text.pack plan
                                    <> ": gone or unreadable, no artifact logged"
                               ]
                           , ["recorded 8 plan.done -> skip_refine"]
                           )

    it
        "closes a researcher's child as it returns with its report, which has no token, so the waiting gather goes on to its notes"
        $ \repo -> do
            _ <-
                drive
                    bin
                    repo
                    [ Record ["fuel.set", "balanced"]
                    , Record ["gather.research"]
                    , Spawn "researcher"
                    ]
            enough <- called bin repo ["record", "gather.enough"]
            back <-
                hooked hookBin repo "handback" (reportedBack repo "researcher" researched)
            (recorded enough, back) `shouldSatisfy` \case
                (["gather.enough -> gather/researchers"], [reply]) ->
                    all
                        (`Text.isInfixOf` reply)
                        [ "gather/research.handed_back -> gather/researchers"
                        , "span_ended -> gather/notes"
                        ]
                _ -> False

    it "prints each record it advises with its arguments" $ \repo -> do
        _ <- drive bin repo (Record ["fuel.set", "balanced"] : throughDerisk)
        advice <- called bin repo ["next"]
        take 1 advice `shouldBe` ["RUN state record plan.done <path>"]

    it "prints the run's id, then its id alone on the line a hook parses" $ \repo -> do
        started@[said, _, _] <-
            called bin repo ["init", "--notes", repo.notes <> "/"]
        let run = Text.drop (Text.length "started ") said
        resumed <- called bin repo ["init", "--notes", repo.notes]
        (started, resumed)
            `shouldBe` (
                           [ "started " <> run
                           , "run " <> run
                           , "next: state next"
                           ]
                       ,
                           [ "resumed " <> run
                           , "run " <> run
                           , "next: state next"
                           ]
                       )

    it "refuses another run over the worktree's unfinished one" $ \repo -> do
        run <- startedRun bin repo
        other <- state bin repo ["init", "--notes", repo.root </> "other"]
        (other.code, other.err)
            `shouldBe` ( 2
                       ,
                           [ "state init: --notes "
                                <> Text.pack (repo.root </> "other")
                                <> " - the worktree holds unfinished run "
                                <> run
                                <> " in "
                                <> Text.pack repo.notes
                           , "fix: state next goes on with it, or state stop <reason> <why> ends it"
                           ]
                       )

    it "refuses a relative notes dir" $ \repo -> do
        relative <- state bin repo ["init", "--notes", "notes"]
        (relative.code, take 1 relative.err)
            `shouldBe` ( 2
                       ,
                           [ "state init: --notes notes - the notes dir is an absolute path of ASCII letters, digits and ._/@+-"
                           ]
                       )

    it "starts a run once per notes dir, and refuses one there after it stopped" $ \repo -> do
        run <- startedRun bin repo
        again <- called bin repo ["init", "--notes", repo.notes]
        take 1 again `shouldBe` ["resumed " <> run]
        _ <- called bin repo stoppedWrong
        refused <- state bin repo ["init", "--notes", repo.notes]
        (refused.code, drop 1 refused.err)
            `shouldBe` ( 2
                       ,
                           [ "fix: state init --resume "
                                <> run
                                <> " --reopen \"<why>\" takes it over where it stopped"
                           ]
                       )

    it
        "fixes a refused event by the arrows this Fuel takes, never a skip it refuses"
        $ \repo -> do
            _ <- drive bin repo toSimplifyPr
            refused <- state bin repo ["record", "await_ci.green"]
            (refused.code, refused.err)
                `shouldBe` ( 2
                           ,
                               [ "state record: await_ci.green - no such arrow out of simplify_pr"
                               , "fix: state record simplify_pr.done"
                               ]
                           )

    it "overrides to a named state" $ \repo -> do
        _ <- drive bin repo []
        moved <-
            called bin repo ["override", "spawn_review", "resume", "after", "a", "crash"]
        moved `shouldBe` ["recorded 2 overridden -> spawn_review", "next: state next"]
        shown <- called bin repo ["show"]
        shown `shouldContain` ["step: spawn_review"]

    it "refuses an override to an unknown state, listing the states" $ \repo -> do
        _ <- drive bin repo []
        refused <- state bin repo ["override", "nowhere", "why"]
        (refused.code, refused.err)
            `shouldBe` ( 2
                       ,
                           [ "state override: override to nowhere - the flow has no single state of that name"
                           , "fix: state override \"<state>\" \"<why>\"  # one of: fuel gather gather/researchers gather/notes gather/research interview skip_derisk derisk derisk/researchers derisk/notes derisk/derisk_research derisk_interview plan skip_refine simplify_plan generalize_plan standards_plan align_plan present confirm adjust draft slice implement_slice implementers implement skip_refactor refactor spawn_review review judged pick fix_slice fixers fix re_review describe skip_polish visual simplify_pr await_ci fix_pr ready gaps"
                           ]
                       )

    it
        "voids a line, the run replaying as if it was never logged, and refuses it voided again"
        $ \repo -> do
            _ <- drive bin repo []
            _ <- called bin repo ["override", "review", "resume", "after", "a", "crash"]
            voided <- called bin repo ["void", "2", "overridden", "in", "error"]
            shown <- called bin repo ["show"]
            again <- state bin repo ["void", "2", "again"]
            (voided, "step: review" `elem` shown, again.code, again.err)
                `shouldBe` ( ["recorded 3 voided -> fuel", "next: state next"]
                           , False
                           , 2
                           ,
                               [ "state void: seq 2 - no line the run replays has it: none does, it is voided, or it is a void"
                               , "fix: state void \"<seq>\" \"<why>\"  # the seq of a line state dump prints"
                               ]
                           )

    it
        "moves a run started in the wrong worktree: next and the agent's calls go there, not to the old one"
        $ \repo -> do
            run <- leadRun bin hookBin repo []
            target <- worktree repo "target"
            top <- topLevel target
            moved <- called bin repo ["move", target.work]
            old <- state bin repo ["next"]
            there <- called bin target ["show"]
            routedOld <- hooked hookBin repo "route" (ranIn repo Null "state next")
            routedThere <-
                hooked
                    hookBin
                    repo
                    "route"
                    (ranIn repo Null ("cd " <> Text.pack target.work <> " && state next"))
            (moved, old.code, take 1 there, replyField "decision" routedOld, routedThere)
                `shouldBe` ( ["moved " <> run <> " to " <> top, "next: state next"]
                           , 2
                           , ["run: " <> run <> " (engineer)"]
                           , Just "deny"
                           , []
                           )

    it
        "refuses a move to no worktree, to this worktree, and to one holding an unfinished run"
        $ \repo -> do
            _ <- startedRun bin repo
            target <- worktree repo "target"
            other <- startedIn bin target ["--notes", repo.root </> "other"]
            refused <-
                traverse
                    (\dir -> state bin repo ["move", dir])
                    [repo.root, repo.work, target.work]
            map (\ran -> (ran.code, take 1 ran.err)) refused
                `shouldBe` [
                               ( 2
                               ,
                                   [ "state move: "
                                        <> Text.pack repo.root
                                        <> " is in no git worktree - git finds none there"
                                   ]
                               )
                           ,
                               ( 2
                               ,
                                   [ "state move: "
                                        <> Text.pack repo.work
                                        <> " - it is this worktree, which holds the run already"
                                   ]
                               )
                           ,
                               ( 2
                               ,
                                   [ "state move: "
                                        <> Text.pack target.work
                                        <> " - the worktree holds unfinished run "
                                        <> other
                                        <> " in "
                                        <> Text.pack (repo.root </> "other")
                                   ]
                               )
                           ]

-- | The registration of this file as useful notes.
notesArtifact :: FilePath -> [String]
notesArtifact file = ["artifact", file, "--kind", "notes", "--tier", "useful"]

-- | The run stopped, its plan being wrong.
stoppedWrong :: [String]
stoppedWrong = ["stop", "replan", "the", "plan", "is", "wrong"]

-- | The rows of the run's moves to another worktree.
movesOf :: FilePath -> Repo -> Text -> IO [Text]
movesOf bin repo run = filter ("\"worktree_moved\"" `Text.isInfixOf`) <$> dumpOf bin repo run
