-- | The e2e scenarios of #360 on the built @state@ binary: snapshots, resume and reopen, the refusals of init, override, void and move.
module State.E2E.ResumeSpec (spec) where

import Concurrently (bothAtOnce)
import Control.Monad (replicateM_, void, (<=<))
import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy.Char8 qualified as LBS8
import Data.Foldable (for_)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Payload.Upcast (shipped)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Text.IO qualified as Text
import Data.Traversable (for)
import Database.SQLite.Simple qualified as SQLite
import Effects.Log (projected)
import Effects.Store.Connection (Durability (Unsynced), withStore)
import Effects.Store.Events qualified as Store
import Effects.Store.Projected (projectionRows, projectionTables)
import State.Category.Flow (AgentRole, qualify)
import State.Category.Fuel (Fuel (Low))
import State.Category.Graph (Node (At), OpenGraph (..), Place (..), placeName)
import State.Category.Step (stateNameText)
import State.Cli.Shell.World (
    childHandback,
    keeping,
    nextIn,
    oneSliceTranscript,
    ownWorktreeNamed,
    plantedReviewers,
    ready,
    reviewed,
    reviewerRole,
    simplified,
 )
import State.Cli.View qualified as View
import State.E2E.Drive
import State.E2E.Harness
import State.Golden (golden)
import State.Review.Handback (ReviewBlock (..), exampleBlock, parseBlock)
import State.Role (flowText, graphOf, roleText, runnerRole)
import State.Run.Event (Base (OnEpic), FlowName (..), Task (..))
import State.Run.Event qualified as Event
import State.Run.EventGen (epicNamed)
import State.Run.Fold qualified as Fold
import State.Run.RunGen (
    breakdownArgs,
    plainTask,
    refinedTranscript,
    resumeTail,
    roundTask,
    taskAddArgs,
 )
import State.Step.Artifact (shellPath)
import State.Step.Fan (breakdownName, fanOuts)
import System.Directory (
    canonicalizePath,
    createDirectory,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    emptyPermissions,
    findExecutable,
    getPermissions,
    removeFile,
    setOwnerExecutable,
    setPermissions,
 )
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Hspec (
    Spec,
    around,
    describe,
    expectationFailure,
    it,
    runIO,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "the state binary" $ do
    bin <- runIO (getEnv "STATE_BIN")
    hookBin <- runIO (getEnv "STATE_HOOK_BIN")
    around withRepo $ do
        it
            "keeps a file's snapshot past its deletion: handover re-registers the edited one, skips the deleted one"
            $ \repo -> do
                run <- Text.unpack <$> goalRun bin repo
                writeFile (repo.work </> "notes.md") "v1\n"
                writeFile (repo.work </> "b.md") "b\n"
                _ <-
                    succeeded
                        =<< state bin repo ["artifact", "notes.md", "--kind", "notes", "--tier", "useful"]
                _ <-
                    succeeded
                        =<< state bin repo ["artifact", "b.md", "--kind", "notes", "--tier", "useful"]
                writeFile (repo.work </> "notes.md") "v2\n"
                removeFile (repo.work </> "b.md")
                handedOver <-
                    succeeded =<< state bin repo contextHandover
                removeFile (repo.work </> "notes.md")
                newer <- succeeded =<< state bin repo ["artifact", "show", run <> ":5"]
                original <- succeeded =<< state bin repo ["artifact", "show", run <> ":4"]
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
                _ <-
                    succeeded
                        =<< state bin repo ["artifact", "notes.md", "--kind", "notes", "--tier", "useful"]
                removeFile notes
                _ <-
                    succeeded =<< state bin repo contextHandover
                resumed <- succeeded =<< state bin repo ["resume"]
                shown <-
                    succeeded =<< state bin repo ["artifact", "show", Text.unpack run <> ":3"]
                ( filter (Text.isInfixOf "state artifact show") resumed
                    , filter (Text.isPrefixOf "  1. ") resumed
                    , shown
                    )
                    `shouldBe` ( ["  notes.md  ~1  state artifact show " <> run <> ":3"]
                               , ["  1. go on"]
                               , ["v1"]
                               )

        it "resumes a moved run at its new worktree" $ \repo -> do
            _ <- startedRun bin repo
            target <- worktree repo "target"
            top <- Text.strip . Text.pack <$> gitOut target ["rev-parse", "--show-toplevel"]
            _ <- succeeded =<< state bin repo ["move", target.work]
            resumed <- succeeded =<< state bin target ["resume"]
            filter (Text.isPrefixOf "  worktree: ") resumed
                `shouldBe` ["  worktree: " <> top <> "   repo: none"]

        it
            "takes a run over in a new worktree once its own is deleted: binds, writes, names the new worktree, restores its notes"
            $ \repo -> do
                old <- worktree repo "old"
                run <- goalRun bin old
                let plan = repo.notes </> "plan.md"
                writeFile plan "the plan\n"
                _ <-
                    succeeded
                        =<< state bin old ["artifact", plan, "--kind", "notes", "--tier", "useful"]
                _ <-
                    succeeded =<< state bin old contextHandover
                git repo ["worktree", "remove", "--force", old.work]
                removeFile plan
                new <- worktree repo "new"
                top <- Text.strip . Text.pack <$> gitOut new ["rev-parse", "--show-toplevel"]
                _ <- succeeded =<< hook hookBin new "begin" (typed new "engineer")

                printed <- succeeded =<< state bin new ["init", "--resume", Text.unpack run]
                let command = "state init --resume " <> Text.unpack run
                _ <- succeeded =<< hook hookBin new "bind" (ranShell new Null command printed)
                routed <- succeeded =<< hook hookBin new "route" (edited new Null)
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
                going <- succeeded =<< state bin old ["next"]
                _ <-
                    succeeded =<< state bin old ["stop", "replan", "the", "plan", "is", "wrong"]
                new <- worktree repo "new"

                refused <- state bin new ["init", "--resume", Text.unpack run]
                printed <-
                    succeeded
                        =<< state
                            bin
                            new
                            ["init", "--resume", Text.unpack run, "--reopen", "the plan holds"]
                after <- succeeded =<< state bin old ["next"]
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
                printed `shouldContain` [nextIn old.work]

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
                _ <- succeeded =<< state bin repo {work = tenX} contextHandover

                printed <- succeeded =<< state bin repo ["init", "--resume", Text.unpack run]
                let command = "state init --resume " <> Text.unpack run
                _ <- succeeded =<< hook hookBin repo "bind" (ranShell repo Null command printed)
                said <- succeeded =<< hook hookBin repo "route" (ranIn repo Null "state next")
                moved <- filter ("\"worktree_moved\"" `Text.isInfixOf`) <$> dumpOf bin repo run

                printed `shouldContain` [nextIn tenX]
                replyField "decision" said `shouldBe` Just "deny"
                replyField "reason" said
                    `shouldSatisfy` maybe
                        False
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
                    briefedInit bin repo ["brief", "engineer", "--task", "t1"] repo engineer.notes
                        >>= \case
                            [line, _, "next: state next"]
                                | Just run <- Text.stripPrefix "started " line -> pure run
                            other -> fail ("not started in its task's worktree: " <> show other)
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
                        (\run -> succeeded =<< state bin other ["init", "--resume", Text.unpack run])
                        [tenXRun, engineerRun, reviewRun]
                moved <-
                    traverse
                        ( \(at, run) -> filter ("\"worktree_moved\"" `Text.isInfixOf`) <$> dumpOf bin at run
                        )
                        [(repo, tenXRun), (w1, engineerRun), (lead, reviewRun)]

                [ [line | line <- printed, isJust (ownWorktreeNamed line)]
                  | printed <- resumed
                  ]
                    `shouldBe` [ [nextIn at]
                               | at <- [repo.work, w1.work, lead.work]
                               ]
                moved `shouldBe` [[], [], []]

        it "reopens a stopped run with no stale refusal of an event after its stop" $ \repo -> do
            run <- goalRun bin repo
            going <- succeeded =<< state bin repo ["next"]
            _ <-
                succeeded =<< state bin repo ["stop", "replan", "the", "plan", "is", "wrong"]
            late <- state bin repo ["record", "fuel.set", "balanced"]
            _ <-
                succeeded
                    =<< state
                        bin
                        repo
                        ["init", "--resume", Text.unpack run, "--reopen", "the plan holds"]
            after <- succeeded =<< state bin repo ["next"]
            (late.code, after) `shouldBe` (2, going)

        it
            "logs a plan.done whose plan may not be read, with no artifact, and names the path"
            $ \repo -> do
                _ <- drive bin repo (Record ["fuel.set", "balanced"] : throughDerisk)
                let plan = repo.work </> "plan.md"
                writeFile plan "the plan"
                setPermissions plan emptyPermissions
                ran <- succeeded =<< state bin repo ["record", "plan.done", plan]
                (take 1 ran, filter ("recorded " `Text.isPrefixOf`) ran)
                    `shouldBe` (
                                   [ "file_unreadable "
                                        <> Text.pack plan
                                        <> ": gone or unreadable, no artifact logged"
                                   ]
                               , ["recorded 7 plan.done -> skip_refine"]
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
                enough <- succeeded =<< state bin repo ["record", "gather.enough"]
                back <-
                    succeeded
                        =<< hook hookBin repo "handback" (reportedBack repo "researcher" researched)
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
            advice <- succeeded =<< state bin repo ["next"]
            take 1 advice `shouldBe` ["RUN state record plan.done <path>"]

        it "prints the run's id, then its id alone on the line a hook parses" $ \repo -> do
            started@[said, _, _] <-
                succeeded =<< state bin repo ["init", "--notes", repo.notes <> "/"]
            let run = Text.drop (Text.length "started ") said
            resumed <- succeeded =<< state bin repo ["init", "--notes", repo.notes]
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
            again <- succeeded =<< state bin repo ["init", "--notes", repo.notes]
            take 1 again `shouldBe` ["resumed " <> run]
            _ <-
                succeeded =<< state bin repo ["stop", "replan", "the", "plan", "is", "wrong"]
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
                succeeded
                    =<< state bin repo ["override", "spawn_review", "resume", "after", "a", "crash"]
            moved `shouldBe` ["recorded 2 overridden -> spawn_review", "next: state next"]
            shown <- succeeded =<< state bin repo ["show"]
            shown `shouldContain` ["step: spawn_review"]

        it "refuses an override to an unknown state, listing the states" $ \repo -> do
            _ <- drive bin repo []
            refused <- state bin repo ["override", "nowhere", "why"]
            (refused.code, refused.err)
                `shouldBe` ( 2
                           ,
                               [ "state override: override to nowhere - the flow has no single state of that name"
                               , "fix: state override \"<state>\" \"<why>\"  # one of: fuel gather gather/researchers gather/notes gather/research interview derisk derisk/researchers derisk/notes derisk/derisk_research derisk_interview plan skip_refine simplify_plan generalize_plan standards_plan align_plan present confirm adjust draft slice implement_slice implementers implement skip_refactor refactor spawn_review review judged pick fix_slice fixers fix re_review describe visual simplify_pr await_ci fix_pr ready gaps"
                               ]
                           )

        it
            "voids a line, the run replaying as if it was never logged, and refuses it voided again"
            $ \repo -> do
                _ <- drive bin repo []
                _ <-
                    succeeded
                        =<< state bin repo ["override", "review", "resume", "after", "a", "crash"]
                voided <-
                    succeeded =<< state bin repo ["void", "2", "overridden", "in", "error"]
                shown <- succeeded =<< state bin repo ["show"]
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
                run <- initBound bin hookBin repo Null repo ["--notes", repo.notes]
                target <- worktree repo "target"
                top <- Text.strip . Text.pack <$> gitOut target ["rev-parse", "--show-toplevel"]
                moved <- succeeded =<< state bin repo ["move", target.work]
                old <- state bin repo ["next"]
                there <- succeeded =<< state bin target ["show"]
                routedOld <-
                    succeeded =<< hook hookBin repo "route" (ranIn repo Null "state next")
                routedThere <-
                    succeeded
                        =<< hook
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
