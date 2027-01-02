{- | @state chief start new@, @round@ and @revive@ over the doubles: the JSON it prints and the
worktree it places, a retry, and each refusal, which makes nothing.
-}
module App.Shell.ChiefStartSpec (spec) where

import App.Effects.Log (Log)
import App.Effects.Log qualified as Log
import App.Shell qualified as Shell
import App.Testlib.ChiefWorld (gitHubShowsPr)
import App.Testlib.Starts
import App.Testlib.World
import Control.Monad (join, replicateM_)
import Data.Aeson (
    Value (Null),
    decodeStrict,
    object,
    (.=),
 )
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, mapMaybe)
import Data.String (IsString)
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Engine.Run.Stored.Child (
    Stop (..),
    StopCause (Gave),
    StopReason (Failed),
 )
import Engine.Run.Stored.Event (EngineEvent (Reopened, Stopped))
import Engine.Store.EventRow (EventRow (..))
import Hedgehog (annotateShow, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Api (
    Role (EngineerRole),
    leadOf,
    newPrompt,
    promptText,
 )
import Processes.Handover.Api (
    Launch (..),
    SelfResume (SuccessorLaunched),
    Successor (..),
 )
import Run.Event (Envelope (..), Event (OfEngine, SelfResumed), Source (Cli))
import Shared.Effects.Git (Git (WorktreeLock), HeadAt (..), LockReason (..))
import Shared.ShellCommand (Segment (..), segments)
import Shared.Stored.Id (RunId, SessionId (..), parseRunId)
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo (..),
    Sha (..),
    parsePrAddress,
 )
import Shared.Stored.Text (parseVerbatim)
import Shared.Testlib.Doubles.Git (Checkouts (..))
import Shared.Testlib.IdGen (genEventRef)
import Shared.Testlib.Spelled (titled)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "state chief start over the doubles" $ do
    before newWorld $ do
        describe "state chief start new" $ do
            it
                "cuts the branch into a locked worktree and prints the start as one JSON line"
                $ \world -> do
                    brief <- briefed world

                    ran <- state world (newOf brief)

                    (ran.code, length ran.out, decodeStrict ran.stdout, ran.err)
                        `shouldBe` ( 0
                                   , 1
                                   , Just
                                        ( object
                                            [ "session" .= firstSession
                                            , "title" .= ("fix it" :: Text)
                                            , "worktree" .= leftover
                                            , "prompt"
                                                .= ( "/engineer Base: main\nFuel: low\n\
                                                     \state init --notes /tmp/engineer-acme-widget-fix-a-00010203/"
                                                        <> " --goal 'fix the parser'\n\
                                                           \Your brief, to read before you plan: state show "
                                                        <> brief
                                                   )
                                            , "dead" .= ([] :: [Text])
                                            , "tmux_gone" .= ([] :: [Text])
                                            , "item" .= Null
                                            , "case"
                                                .= object
                                                    [ "kind" .= ("launch" :: Text)
                                                    , "repo" .= ("acme/widget" :: Text)
                                                    , "branch" .= ("fix/a" :: Text)
                                                    , "roadmap" .= Null
                                                    ]
                                            ]
                                        )
                                   , []
                                   )
                    made world `shouldReturn` onHead leftoverTop

            it "places it under the main checkout from another worktree's directory" $ \world -> do
                brief <- briefed world
                addWorktree world "/other"

                ran <- state world (replacing "--repo" "/other" (newOf brief))

                printed "worktree" ran `shouldBe` Just leftover

            it
                "goes on with a leftover no run started in, naming the session of that start as dead"
                $ \world -> do
                    brief <- briefed world
                    succeeds world (newOf brief)
                    launchedBy world "s7"
                    before' <- made world

                    again <- state world (newOf brief)

                    after' <- made world
                    (printed "worktree" again, printed "dead" again, after')
                        `shouldBe` (Just leftover, Just ["s7" :: Text], before')

            it "goes on with a leftover at its base's tip where the main checkout is not" $ \world -> do
                brief <- briefed world
                onOrigin world ["epic/x"]
                tipOnOrigin world "epic/x" 1
                let onEpic = replacing "--base" "epic/x" (newOf brief)
                succeeds world onEpic

                again <- state world onEpic

                (printed "worktree" again, again.err) `shouldBe` (Just leftover, [])

            it "names the session an earlier chief's run launched there too" $ \world -> do
                brief <- briefed world
                succeeds world (newOf brief)
                launchedBy world "s7"
                addWorktree world "/other"
                cdInto world "/other"
                second <- startedIn world ["--flow", "fleet", "--notes", "/second"]
                exported world "STATE_SESSION" "s2"
                takenOverBy world "s2" Null second

                again <- state world (newOf brief)

                printed "dead" again `shouldBe` Just ["s7" :: Text]

            it "refuses a leftover once a run started there" $ \world -> do
                brief <- briefed world
                succeeds world (newOf brief)
                cdInto world leftoverTop
                run <- startedIn world ["--notes", "/theirs"]
                cdInto world "/work"

                refusesNew world (newOf brief) (ranThere run)

            it "refuses a leftover once its session started a run elsewhere" $ \world -> do
                brief <- briefed world
                succeeds world (newOf brief)
                launchedBy world "s7"
                addWorktree world "/other"
                cdInto world "/other"
                exported world "STATE_SESSION" "s7"
                run <- startedIn world ["--notes", "/theirs"]
                exported world "STATE_SESSION" "s1"
                cdInto world "/work"

                refusesNew world (newOf brief) (ranThere run)

            it "refuses a caller that is not chief as check does, making nothing" $ \world -> do
                brief <- briefed world

                refusesOtherThanChief world (newOf brief)

            it "refuses a brief that is no stored artifact" $ \world -> do
                brief <- briefed world

                refusesNoArtifact world brief newOf

            for_
                [
                    ( "a branch in another worktree"
                    , replacing "--branch" "feat"
                    , "--branch feat - it exists, in the worktree /work: name a new one"
                    )
                ,
                    ( "a branch on origin"
                    , replacing "--branch" "main"
                    , "--branch main - it exists, here or on origin: name a new one"
                    )
                ,
                    ( "a branch git refuses"
                    , replacing "--branch" "a b"
                    , "--branch a b - git takes no such branch name"
                    )
                ,
                    ( "a base git refuses"
                    , replacing "--base" "a b"
                    , "--base a b - git takes no such branch name"
                    )
                ,
                    ( "a repository that is not there"
                    , replacing "--repo" "/none"
                    , "--repo /none - no such directory"
                    )
                ,
                    ( "a relative repository"
                    , replacing "--repo" "work"
                    , "--repo work - it is the absolute path of a directory in the repository"
                    )
                ,
                    ( "another role"
                    , replacing "--role" "fleet"
                    , "--role fleet - a role is one of engineer|10x-engineer|architect"
                    )
                ,
                    ( "another Fuel"
                    , replacing "--fuel" "none"
                    , "--fuel none - Fuel is one of low|balanced|max"
                    )
                ,
                    ( "a Fuel for the 10x engineer"
                    , replacing "--role" "10x-engineer"
                    , "--fuel with --role 10x-engineer - its Fuel is always max: leave --fuel out"
                    )
                ,
                    ( "a title tmux would cut"
                    , replacing "--title" "fix;"
                    , "--title fix; - a title is one line, not blank, with no - at its start and no ; at its end"
                    )
                ,
                    ( "a brief that is no artifact's name"
                    , replacing "--brief" "plan.md"
                    , "--brief plan.md - a brief is an artifact, <run>:<seq>, as state artifact printed it"
                    )
                ,
                    ( "a blank goal"
                    , replacing "--goal" " "
                    , "--goal - the goal is the user's words: one character at least that is no space"
                    )
                ]
                $ \(name, with, said) ->
                    it ("refuses " <> name) $ \world -> do
                        brief <- briefed world

                        refusesNew world (with (newOf brief)) said

            it "refuses a goal that makes the prompt too long" $ \world -> do
                brief <- briefed world
                before' <- made world

                (said, _) <-
                    refusal world "" (replacing "--goal" (Text.replicate 12000 "a") (newOf brief))

                after' <- made world
                said
                    `shouldSatisfy` ("state chief: --goal - the prompt would be 12" `Text.isPrefixOf`)
                after' `shouldBe` before'

            it "refuses a path something is at" $ \world -> do
                brief <- briefed world
                putFile world leftoverTop "mine"

                refusesNew
                    world
                    (newOf brief)
                    ( onLeftover
                        "something is there already, or git records a worktree there: name another branch"
                    )

            it
                "refuses a path where git records a gone worktree, so the retry reads the same"
                $ \world -> do
                    brief <- briefed world
                    onBranchAt world leftoverTop "fix-a"
                    addWorktree world leftoverTop
                    deleteWorktreeDir world leftoverTop

                    replicateM_ 2 . refusesNew world (newOf brief) $
                        onLeftover
                            "something is there already, or git records a worktree there: name another branch"

            it "refuses a leftover that is not at the tip of the base asked now" $ \world -> do
                brief <- briefed world
                succeeds world (newOf brief)
                onOrigin world ["epic/x"]
                tipOnOrigin world "epic/x" 1

                refusesMakingNothing
                    world
                    (replacing "--base" "epic/x" (newOf brief))
                    ( "state chief: worktree "
                        <> leftover
                        <> " - an earlier start left it, not at the tip of origin's epic/x: name another branch, or remove it"
                    ,
                        [ "git -C '/work' worktree unlock '"
                            <> leftover
                            <> "' && git -C '/work' worktree remove '"
                            <> leftover
                            <> "' && git -C '/work' branch -d 'fix/a'"
                        ]
                    )

            it
                "gives an architect chief's lines before the user's words, a resume no take-over"
                $ \world -> do
                    brief <- briefed world

                    ran <-
                        state
                            world
                            ( replacing "--role" "architect"
                                . replacing "--goal" "resume the billing work;"
                                $ newOf brief
                            )

                    (Text.lines <$> printed "prompt" ran)
                        `shouldBe` Just
                            [ "/architect Base: main"
                            , "Fuel: low"
                            , "Your brief, to read before you plan: state show " <> brief
                            , "The user's words:"
                            , "resume the billing work;"
                            , "End of the user's words."
                            ]

            it "refuses a repository with no GitHub origin" $ \world -> do
                brief <- briefed world
                modifyIORef' world (\w -> w {origin = Nothing})

                refusesNew
                    world
                    (newOf brief)
                    "--repo /work - its origin is no GitHub repository"

            it "refuses a repository with no main checkout" $ \world -> do
                brief <- briefed world
                modifyIORef' world (\w -> w {gitDir = Right "/work/widget.git"})

                refusesNew
                    world
                    (newOf brief)
                    "--repo /work - its repository has no main checkout to place a worktree under"

            it "fails with git's words, exit 1, on a base origin lacks" $ \world -> do
                brief <- briefed world
                before' <- made world

                ran <- state world (replacing "--base" "gone" (newOf brief))

                after' <- made world
                (ran.code, ran.err, after')
                    `shouldBe` ( 1
                               ,
                                   [ "state chief: worktree "
                                        <> leftover
                                        <> " - git fetch origin: fatal: couldn't find remote ref refs/heads/gone"
                                   , "fix: fix what git says, then run the same command again"
                                   ]
                               , before'
                               )

        describe "state chief start round" $ do
            it "places origin's head branch, locked, and prints the round's start" $ \world -> do
                brief <- briefedForRound world

                ran <- state world (roundOf brief)

                placed <- made world
                ( ran.code
                    , printed "worktree" ran
                    , printed "dead" ran
                    , Text.lines <$> printed "prompt" ran
                    , placed
                    )
                    `shouldBe` ( 0
                               , Just leftover
                               , Just ([] :: [Text])
                               , Just
                                    [ "/engineer Base: main"
                                    , "Round on PR: " <> roundUrl
                                    , "state init --notes /tmp/engineer-acme-widget-fix-a-00010203/ --pr '"
                                        <> roundUrl
                                        <> "' --goal 'fix the parser'"
                                    , "The branch here may be behind origin: pull it before you work."
                                    , "Your brief, to read before you plan: state show " <> brief
                                    ]
                               , onHead leftoverTop
                               )

            it "reuses the standing worktree of the head, naming the session launched there" $ \world -> do
                brief <- briefedForRound world
                onBranchAt world "/other" "fix/a"
                addWorktree world "/other"
                launchedBy world "s7"

                ran <- state world (roundOf brief)

                placed <- made world
                (printed "worktree" ran, printed "dead" ran, placed)
                    `shouldBe` (Just ("/other" :: Text), Just ["s7" :: Text], onHead "/other")

            it "makes a gone worktree of the head anew, its record dropped" $ \world -> do
                brief <- briefedForRound world
                onBranchAt world "/other" "fix/a"
                addWorktree world "/other"
                deleteWorktreeDir world "/other"

                ran <- state world (roundOf brief)

                placed <- made world
                (printed "worktree" ran, placed)
                    `shouldBe` (Just leftover, onHead leftoverTop)

            it "refuses the PR of a run that is not over, naming its revive" $ \world -> do
                brief <- briefedForRound world
                run <- startedAtOther world ["--pr", roundUrl]
                cdInto world "/work"

                refusesRoundOfLive world brief run

            it
                "refuses a head whose worktree a run that is not over works in, its PR not logged"
                $ \world -> do
                    brief <- briefedForRound world
                    run <- startedAtOther world []
                    onBranchAt world "/other" "fix/a"
                    cdInto world "/work"

                    refusesRoundOfLive world brief run

            it "refuses the draft PR of an epic a run that is not over has open" $ \world -> do
                brief <- briefedForRound world
                run <- startedAtOther world ["--flow", "10x"]
                succeeds
                    world
                    ["epic", "open", "a", "--repo", "acme/widget", "--branch", "fix/a"]
                cdInto world "/work"

                refusesRoundOfLive world brief run

            it "takes the PR once that run stopped, though chief's own run registered it" $ \world -> do
                brief <- briefedForRound world
                succeeds world ["artifact", roundUrl, "--kind", "pr", "--tier", "useful"]
                _ <- startedAtOther world ["--pr", roundUrl]
                succeeds world ["stop", "failed", "no access"]
                cdInto world "/work"

                ran <- state world (roundOf brief)

                (ran.code, printed "worktree" ran) `shouldBe` (0, Just leftover)

            it "refuses the PR a child run may have whose log does not read" $ \world -> do
                brief <- briefedForRound world
                root <- startedAtOther world []
                child <-
                    startedIn
                        world
                        ["--notes", "/review", "--parent", root, "--flow", "review", "--pr", roundUrl]
                editLogIn world "/review" newerStart
                cdInto world "/work"

                refusesRound
                    world
                    brief
                    ( "run "
                        <> root
                        <> " is not over, and its child run "
                        <> child
                        <> ", which may have it, does not read: message its session"
                    )
                    (reviveWhenDead root)

            it "refuses a head that is checked out in the main checkout" $ \world -> do
                brief <- briefedForRound world
                modifyIORef' world (\w -> w {branch = Just (Branch "fix/a")})

                refusesRound
                    world
                    brief
                    "its head is checked out in the main checkout /work: switch that to another branch"
                    "chief start round --help"

            it "refuses a path something is at" $ \world -> do
                brief <- briefedForRound world
                putFile world leftoverTop "mine"

                refusesRound
                    world
                    brief
                    "something else is at the path of its worktree, or git records one there: remove it"
                    "chief start round --help"

            it "refuses a caller that is not chief as check does, making nothing" $ \world -> do
                brief <- briefedForRound world

                refusesOtherThanChief world (roundOf brief)

            it "refuses a brief that is no stored artifact" $ \world -> do
                brief <- briefedForRound world

                refusesNoArtifact world brief roundOf

            for_
                [
                    ( "a merged PR"
                    , "MERGED"
                    , "acme/widget"
                    , "it is merged: a start needs an open PR"
                    )
                ,
                    ( "a fork's PR"
                    , "OPEN"
                    , "x/widget"
                    , "its head is in x/widget: a start needs it in the PR's own repository"
                    )
                ]
                $ \(name, standing, from, why) -> it ("refuses " <> name) $ \world -> do
                    brief <- briefed world
                    showsRoundPr world standing from

                    refusesRound world brief why "chief start round --help"

            it "refuses a PR of another repository" $ \world -> do
                brief <- briefed world

                refusesMakingNothing
                    world
                    (replacing "--pr" "https://github.com/acme/api/pull/7" (roundOf brief))
                    ( "state chief: --pr https://github.com/acme/api/pull/7 - --repo is of acme/widget: name a directory of the PR's repository"
                    , ["chief start round --help"]
                    )

            it "fails, exit 1, when GitHub gives no answer" $ \world -> do
                brief <- briefed world

                ran <- state world (roundOf brief)

                (ran.code, take 1 ran.err)
                    `shouldBe` (1, [onPr "gh api graphql: HTTP 502: Bad Gateway"])

        describe "state chief start revive" $ do
            it
                "starts in the worktree on another branch, locked, and logs that chief revived it"
                $ \world -> do
                    run <- briefedDead world
                    onBranchAt world "/other" "else"
                    before' <- loggedEventsIn world "/theirs"
                    chiefRows <- logRows world

                    ran <- state world (reviveOf run)

                    (ran.code, decodeStrict ran.stdout, ran.err)
                        `shouldBe` ( 0
                                   , Just
                                        ( object
                                            [ "session" .= firstSession
                                            , "title" .= ("theirs · restart 0" :: Text)
                                            , "worktree" .= ("/other" :: Text)
                                            , "prompt" .= ("/engineer resume " <> run)
                                            , "dead" .= ["s7" :: Text]
                                            , "tmux_gone" .= ([] :: [Text])
                                            , "item" .= Null
                                            , "case" .= object ["kind" .= ("revive" :: Text), "run" .= run]
                                            ]
                                        )
                                   , []
                                   )
                    (_, checkouts) <- made world
                    (checkouts.heads, checkouts.locks)
                        `shouldBe` ( Map.singleton "/other" (OnBranch (Branch "else"))
                                   , Map.singleton "/other" (Just (LockReason "chief"))
                                   )
                    theirsGained world before' `shouldReturn` ["revived"]
                    logRows world `shouldReturn` chiefRows

            it
                "makes one git no longer records anew on its launch's branch, by the launch's title"
                $ \world -> do
                    run <- launchedDead world
                    onOrigin world ["fix/a"]
                    removeWorktree world "/other"

                    (ran, on) <- revived world run

                    (printed "title" ran, printed "worktree" ran, on)
                        `shouldBe` ( Just ("fix it" :: Text)
                                   , Just ("/other" :: Text)
                                   , otherOn (OnBranch (Branch "fix/a"))
                                   )

            it
                "makes one git no longer records anew on its drafted PR's branch, not its launch's"
                $ \world -> do
                    _ <- briefed world
                    launchedBy world "s7"
                    run <- drivenAtOther world (Record ["fuel.set", "balanced"] : toSliceStep)
                    onOrigin world ["fix/a", "feat"]
                    -- The main checkout leaves the PR's branch free.
                    modifyIORef' world (\w -> w {branch = Just (Branch "main")})
                    removeWorktree world "/other"

                    (_, on) <- revived world run

                    on `shouldBe` otherOn (OnBranch (Branch "feat"))

            it "makes a gone one anew on the branch git records there, not its launch's" $ \world -> do
                run <- launchedDead world
                onOrigin world ["fix/a"]
                onBranchAt world "/other" "else"
                deleteWorktreeDir world "/other"

                (_, on) <- revived world run

                on `shouldBe` otherOn (OnBranch (Branch "else"))

            it
                "makes a gone one anew at the detached HEAD git records there, not on its launch's branch"
                $ \world -> do
                    run <- launchedDead world
                    onOrigin world ["fix/a"]
                    -- Behind the tip, so not where origin's branches are.
                    modifyIORef' world (\w -> w {commits = 1})
                    headAt world "/other" (Detached (headOf 0))
                    deleteWorktreeDir world "/other"

                    (_, on) <- revived world run

                    on `shouldBe` otherOn (Detached (headOf 0))

            it "makes one git no longer records anew at origin's default branch" $ \world -> do
                run <- briefedDead world
                removeWorktree world "/other"
                -- Not where the clone is.
                tipOnOrigin world "main" 3

                (_, (tops, on, _)) <- revived world run

                (tops, on) `shouldBe` (["/other"], Just (Detached (headOf 3)))

            it "leaves the first session its own run, and the one that took it over none" $ \world -> do
                brief <- briefedForRound world
                traverse_ (launchedBy world) ["s7", "s8"]
                run <- deadAtOther world
                atOther world $ takenOverBy world "s8" Null run

                ran <- state world (roundOf brief)

                printed "dead" ran `shouldBe` Just ["s8" :: Text]

            it "starts in a standing worktree of no known repository" $ \world -> do
                _ <- briefed world
                modifyIORef' world (\w -> w {origin = Nothing})
                run <- deadAtOther world
                launchedFrom world "/work" run

                ran <- state world (reviveOf run)

                (ran.code, printed "worktree" ran, ran.err)
                    `shouldBe` (0, Just ("/other" :: Text), [])

            it
                "names the commit only a dropped record had, once git places no worktree at it"
                $ \world -> do
                    run <- briefedDead world
                    -- A commit this repository lacks, so git refuses the worktree.
                    let Sha lost = headOf 9
                    headAt world "/other" (Detached (Sha lost))
                    deleteWorktreeDir world "/other"

                    ran <- state world (reviveOf run <> fromWork)

                    (ran.code, ran.err)
                        `shouldBe` ( 1
                                   ,
                                       [ "state chief: worktree /other - git worktree add /other: fatal: invalid reference; git's record of the gone one is dropped, and it may have been all that named its commit "
                                            <> lost
                                       , "fix: git -C '/work' branch kept-"
                                            <> run
                                            <> " "
                                            <> lost
                                            <> "  # first, or git's garbage collection may take it"
                                       , "fix: git -C '/work' worktree add '/other' kept-"
                                            <> run
                                            <> "  # once what git says is fixed: then run the same command again"
                                       ]
                                   )

            it
                "names the branch only a dropped record had, once git places no worktree on it"
                $ \world -> do
                    run <- briefedDead world
                    -- A branch deleted since, so git refuses the worktree.
                    headAt world "/other" (OnBranch (Branch "else"))
                    deleteWorktreeDir world "/other"

                    ran <- state world (reviveOf run <> fromWork)

                    (ran.code, ran.err)
                        `shouldBe` ( 1
                                   ,
                                       [ "state chief: worktree /other - git fetch origin: fatal: couldn't find remote ref refs/heads/else; git's record of the gone one is dropped, and it may have been all that named its branch else"
                                       , "fix: git -C '/work' worktree add '/other' else  # once what git says is fixed: then run the same command again"
                                       ]
                                   )

            it "names the tmux session of a successor launched since its last bind" $ \world -> do
                run <- briefedDead world
                atOther world $ takenOverBy world "s8" Null run
                editLogIn world "/theirs" (appendEvent successorLaunched)

                ran <- state world (reviveOf run)

                (printed "dead" ran, printed "tmux_gone" ran)
                    `shouldBe` (Just ["s8" :: Text], Just ["theirs-1" :: Text])

            it "starts nothing for a run another session took over meanwhile" $ \world ->
                refusesChanged world (takenOver "s8") "session_started"

            it "starts nothing for a run moved to another worktree meanwhile" $ \world ->
                refusesChanged world (movedTo "/third") "worktree_moved"

            it "leaves a closed run stopped when it was reopened and stopped anew meanwhile" $ \world -> do
                _ <- briefed world
                (run, _) <- closedAtOther world
                before' <- loggedEventsIn world "/theirs"

                ran <- revivedAsLocked world reopenedThenStopped run

                (ran.code, ran.out, any (Text.isInfixOf "it stopped: ") ran.err)
                    `shouldBe` (2, [], True)
                theirsGained world before' `shouldReturn` ["reopened", "stop"]

            it "titles one of no logged launch by the run's recorded title" $ \world -> do
                run <- briefedDead world
                atOther world $ do
                    exported world "STATE_SESSION" "s7"
                    succeeds world ["record", "title", "Name the successor"]
                    exported world "STATE_SESSION" "s1"

                ran <- state world (reviveOf run)

                (ran.code, printed "title" ran)
                    `shouldBe` (0, Just ("Name the successor · restart 0" :: Text))

            it "titles one by its run where tmux would refuse its launch's title" $ \world -> do
                _ <- briefed world
                launchedBy world "s7"
                -- As a kernel before the title rule logged it.
                editLog world . map $ \row ->
                    row {payload = Text.replace "\"fix it\"" "\"fix it;\"" row.payload}
                run <- deadAtOther world

                ran <- state world (reviveOf run)

                (ran.code, printed "title" ran)
                    `shouldBe` (0, Just ("theirs · restart 0" :: Text))

            it "refuses a gone worktree without --repo" $ \world -> do
                run <- briefedDead world
                deleteWorktreeDir world "/other"

                refusesRevive
                    world
                    run
                    []
                    "its worktree is gone: name a directory of its repository with --repo"

            it "refuses a gone worktree with something else at its path" $ \world -> do
                run <- briefedDead world
                deleteWorktreeDir world "/other"
                putFile world "/other/mine" "mine"

                refusesRevive
                    world
                    run
                    fromWork
                    "something that is no worktree is at its worktree's path: move it away"

            it "refuses a --repo of another repository" $ \world -> do
                run <- briefedDead world
                withOrigin world "https://github.com/acme/api.git"

                refusesRevive
                    world
                    run
                    fromWork
                    "it is of acme/widget, not of --repo's repository: name a directory of its own"

            it "refuses a --repo of another repository once the worktree is gone" $ \world -> do
                run <- briefedDead world
                deleteWorktreeDir world "/other"
                withOrigin world "https://github.com/acme/api.git"

                refusesRevive
                    world
                    run
                    fromWork
                    "it is of acme/widget, not of --repo's repository: name a directory of its own"

            it "refuses a launch's branch that is nowhere" $ \world -> do
                run <- launchedDead world
                removeWorktree world "/other"

                refusesRevive
                    world
                    run
                    fromWork
                    "its worktree is gone, and its branch fix/a is neither here nor on origin: restore it, as its work may be lost"

            it "refuses a launch's branch in another worktree that stands" $ \world -> do
                run <- launchedDead world
                removeWorktree world "/other"
                addWorktree world "/third"
                onBranchAt world "/third" "fix/a"

                refusesRevive
                    world
                    run
                    fromWork
                    "its worktree is gone, and its branch fix/a is checked out in the worktree /third: switch that to another branch"

            it "refuses chief's own run" $ \world -> do
                brief <- briefed world
                let own = Text.takeWhile (/= ':') brief

                refusesRevive world own [] "it is this session's own"

            it "refuses a run that is not there" $ \world -> do
                _ <- briefed world
                before' <- made world

                ran <- state world (reviveOf "ffffffff")

                ran.code `shouldBe` 2
                made world `shouldReturn` before'

            it "refuses a stopped run, which only the user reopens" $ \world -> do
                run <- briefedDead world
                atOther world $ succeeds world ["stop", "failed", "no access"]

                (said, fixes) <- refusal world "" (reviveOf run)

                (Text.isInfixOf "it stopped: " said, fixes)
                    `shouldBe` ( True
                               ,
                                   [ "state init --resume "
                                        <> run
                                        <> " --reopen \"<why>\"  # only the user reopens it: ask first"
                                   ]
                               )

            it "reopens a run chief closed, its questions open again, and logs nothing else" $ \world -> do
                _ <- briefed world
                (run, pending) <- closedAtOther world
                before' <- loggedEventsIn world "/theirs"

                (ran, on) <- revived world run

                gained <- theirsGained world before'
                again <- pendingAtOther world
                (gained, again, printed "prompt" ran)
                    `shouldBe` (["reopened"], pending, Just ("/engineer resume " <> run))
                on `shouldBe` (["/other"], Nothing, Just (LockReason "chief"))

            it "leaves a closed run closed when its worktree is gone and no --repo names it" $ \world -> do
                _ <- briefed world
                (run, _) <- closedAtOther world
                deleteWorktreeDir world "/other"
                rows <- logRowsIn world "/theirs"

                refusesRevive
                    world
                    run
                    []
                    "its worktree is gone: name a directory of its repository with --repo"

                logRowsIn world "/theirs" `shouldReturn` rows

            it
                "leaves a closed run closed, and git as it was, when another live run works in its worktree"
                $ \world -> do
                    _ <- briefed world
                    (run, _) <- closedAtOther world
                    cdInto world "/other"
                    -- Past the bytes that made the closed run's id.
                    entropySpent world 32
                    holder <- startedIn world ["--notes", "/holder"]
                    cdInto world "/work"
                    rows <- logRowsIn world "/theirs"
                    before' <- made world

                    (said, _) <- refusal world "" (reviveOf run)

                    said `shouldSatisfy` Text.isInfixOf holder
                    made world `shouldReturn` before'
                    logRowsIn world "/theirs" `shouldReturn` rows

            it "refuses a finished run" $ \world -> do
                _ <- briefed world
                run <- drivenAtOther world [Override "gaps", Record ["gaps.done"]]

                refusesMakingNothing
                    world
                    (reviveOf run)
                    ( "state chief: run " <> run <> " - it finished: start a new agent"
                    ,
                        [ "chief start round --help  # a round if its PR is open, else chief start new"
                        ]
                    )

            it "refuses a run whose log does not read, making nothing" $ \world -> do
                run <- briefedDead world
                editLogIn world "/theirs" newerStart

                refusesMakingNothing
                    world
                    (reviveOf run)
                    ( "state chief: run "
                        <> run
                        <> " has an event this state cannot read - seq 1, type started (schema_version 2)"
                    , ["upgrade state"]
                    )

            it "refuses a child run, naming its root" $ \world -> do
                root <- briefedDead world
                cdInto world "/other"
                -- Past the bytes that made the root's id.
                entropySpent world 32
                child <-
                    startedIn
                        world
                        ["--notes", "/review", "--parent", root, "--flow", "review", "--pr", roundUrl]
                cdInto world "/work"

                (_, fixes) <- refusal world "" (reviveOf child)

                fixes `shouldBe` ["chief start revive " <> root]

            it "refuses a caller that is not chief as check does, making nothing" $ \world -> do
                run <- briefedDead world

                refusesOtherThanChief world (reviveOf run)

            it "starts a 10x whose start names a repository in its own worktree" $ \world -> do
                _ <- briefed world
                run <- deadAt world ownRepo ["--flow", "10x"]
                launchedFrom world "/work" run

                revivesIn world run ownRepo

            describe "of a run of no known repository, its worktree a repo of its own" $ do
                it "starts a 10x in the repository it was launched in, locked" $ \world -> do
                    addWorktree world "/launch"
                    run <- deadLaunchedFrom world "10x" "/launch"

                    revivesIn world run "/launch"

                it "starts a 10x launched in a bridge in its relay worktree, added and locked" $ \world -> do
                    addWorktree world "/work/.claude/worktrees/bridge-x"
                    run <- deadLaunchedFrom world "10x" "/work/.claude/worktrees/bridge-x"

                    revivesIn world run (Text.unpack (relayDir run))

                it
                    "starts a 10x in its own worktree when the relay's cannot be added, and says why"
                    $ \world -> do
                        run <- deadLaunchedFrom world "10x" ownRepo
                        modifyIORef' world (\w -> w {origin = Nothing})

                        ran <- state world (reviveOf run)

                        (ran.code, printed "worktree" ran) `shouldBe` (0, Just (ownRepo :: Text))
                        Text.unlines ran.err
                            `shouldSatisfy` saysAll [relayDir run, "not added: "]

                it "starts an architect in its own worktree" $ \world -> do
                    run <- deadLaunchedFrom world "architect" "/work"

                    revivesIn world run ownRepo

                it "adds no relay worktree for a 10x moved to another worktree meanwhile" $ \world -> do
                    run <- deadLaunchedFrom world "10x" ownRepo

                    ran <- revivedAsLocked world (movedTo "/third") run

                    (tops, _) <- made world
                    (ran.code, tops) `shouldBe` (2, [ownRepo])

                it "leaves no lock once the revived 10x is archived" $ \world -> do
                    addWorktree world "/launch"
                    run <- deadLaunchedFrom world "10x" "/launch"
                    revivesIn world run "/launch"
                    exported world "STATE_SESSION" "s8"
                    cdInto world "/launch"
                    resumed <- called world ["init", "--resume", run]
                    boundIn world "s8" "/launch" (Text.unlines resumed)
                    cdInto world ownRepo
                    succeeds world ["stop", "failed", "no access"]
                    exported world "STATE_SESSION" "s1"
                    cdInto world "/work"

                    succeeds world ["chief", "archive", run, "--ended", "gone", "--session", "s8"]

                    (_, checkouts) <- made world
                    checkouts.locks `shouldBe` Map.empty

                it "starts a 10x where its relay would start its successor" $ \_ -> hedgehog $ do
                    launch <- forAll Gen.enumBounded
                    name <- forAll (Gen.string (Range.linear 1 8) Gen.lower)
                    cover 5 "a root" (launch == AtRoot)
                    cover 5 "a subfolder" (launch == InSubfolder)
                    cover 5 "a bridge" (launch == InBridge)
                    cover 5 "a removed worktree" (launch == InRemovedWorktree)

                    revivedAt <- evalIO $ do
                        world <- newWorld
                        run <- deadTenXFrom world launch name
                        printed "worktree" <$> state world (reviveOf run)

                    relayedAt <- evalIO $ do
                        world <- newWorld
                        _ <- deadTenXFrom world launch name
                        relayedDirs world
                    cover 50 "another folder than the run's own" (relayedAt /= [ownRepo])
                    map Just relayedAt === [revivedAt]

        describe "its help"
            $ for_
                [ ["start", "--help"]
                , ["start", "new", "--help"]
                , ["start", "round", "--help"]
                , ["start", "revive", "--help"]
                ]
            $ \asked ->
                it ("prints on stdout, exit 0: " <> Text.unpack (Text.unwords asked)) $ \world -> do
                    ran <- state world ("chief" : asked)

                    ( ran.code
                        , map (Text.isPrefixOf "Usage: state chief start") (take 1 ran.out)
                        , ran.err
                        )
                        `shouldBe` (0, [True], [])

    describe "the engineer's prompt" $
        it "gives_its_shell_the_goal_word_for_word" . hedgehog $ do
            words' <-
                forAll
                    ( Gen.text
                        (Range.linear 0 20)
                        (Gen.choice [Gen.unicode, Gen.element ("\n'\"\\$; " :: String)])
                    )
            brief <- forAll genEventRef
            let goal = "a" <> words'
                prompt =
                    newPrompt
                        (SessionId firstSession)
                        (Repo "acme" "widget")
                        (Branch "main")
                        (Branch "fix/a")
                        (either (error . show) id (leadOf EngineerRole Nothing))
                        brief
                        (fromJust (parseVerbatim goal))
                initLines =
                    filter ("state init " `Text.isPrefixOf`) $
                        foldMap (Text.lines . promptText) prompt
            annotateShow initLines
            map (fmap (map (.tokens)) . segments) initLines
                === [ Just
                        [
                            [ "state"
                            , "init"
                            , "--notes"
                            , "/tmp/engineer-acme-widget-fix-a-00010203/"
                            , "--goal"
                            , goal
                            ]
                        ]
                    ]

-- | A call refused, exit 2, with these words and fixes, that git made nothing for.
refusesMakingNothing :: IORef World -> [Text] -> (Text, [Text]) -> IO ()
refusesMakingNothing world argv why = do
    before' <- made world
    refusal world "" argv `shouldReturn` why
    made world `shouldReturn` before'

-- | A call by a session other than chief's refused as @chief check@ refuses it, that git made nothing for.
refusesOtherThanChief :: IORef World -> [Text] -> IO ()
refusesOtherThanChief world argv = do
    exported world "STATE_SESSION" "s2"
    refusesMakingNothing world argv =<< refusal world "" ["chief", "check"]

{- | The start this names for a brief that is an event of the good brief's
run but no artifact, refused with exit 4, making nothing.
-}
refusesNoArtifact :: IORef World -> Text -> (Text -> [Text]) -> IO ()
refusesNoArtifact world brief startOf = do
    before' <- made world
    let started = Text.takeWhile (/= ':') brief <> ":1"

    refused <- state world (startOf started)

    after' <- made world
    (refused.code, take 1 refused.err, after')
        `shouldBe` ( 4
                   , ["state chief: artifact " <> started <> " - it is a started line"]
                   , before'
                   )

-- | A new agent refused with these words, that git made nothing for.
refusesNew :: IORef World -> [Text] -> Text -> IO ()
refusesNew world argv said =
    refusesMakingNothing
        world
        argv
        ("state chief: " <> said, ["chief start new --help"])

-- | A refusal's words about the worktree at 'leftover'.
onLeftover :: Text -> Text
onLeftover why = "worktree " <> leftover <> " - " <> why

-- | 'onLeftover' for the run that started there.
ranThere :: Text -> Text
ranThere run = onLeftover $ "run " <> run <> " started there: name another branch"

{- | Session @s1@ leading a fleet run in acme/widget with its brief registered:
the brief's @<run>:<seq>@. 'mintsFirstSession' holds.
-}
briefed :: IORef World -> IO Text
briefed world = do
    withOrigin world "https://github.com/acme/widget.git"
    _ <- chiefOf world
    putFile world "/work/brief.md" "the brief\n"
    said <-
        called world ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    mintsFirstSession world
    case Text.words (Text.unlines said) of
        "artifact" : brief : _ -> pure brief
        _ -> fail ("no artifact line: " <> show said)

-- | The next session minted is 'firstSession'.
mintsFirstSession :: IORef World -> IO ()
mintsFirstSession world = modifyIORef' world (\w -> w {entropy = cycle [0 .. 255]})

-- | This many bytes of entropy are used up, so an id made of them is not made again.
entropySpent :: IORef World -> Int -> IO ()
entropySpent world bytes = modifyIORef' world (\w -> w {entropy = drop bytes w.entropy})

-- | 'briefed', with 'roundUrl' open and its head in its own repository.
briefedForRound :: IORef World -> IO Text
briefedForRound world = briefed world <* showsRoundPr world "OPEN" "acme/widget"

-- | A version 4 UUID of the world's first 16 bytes of entropy.
firstSession :: Text
firstSession = "00010203-0405-4607-8809-0a0b0c0d0e0f"

-- | Where 'newOf' places its worktree.
leftover :: Text
leftover = "/work/.claude/worktrees/chief-fix-a"

leftoverTop :: FilePath
leftoverTop = Text.unpack leftover

newOf :: Text -> [Text]
newOf brief =
    [ "chief"
    , "start"
    , "new"
    , "--repo"
    , "/work"
    , "--base"
    , "main"
    , "--branch"
    , "fix/a"
    ]
        <> ["--role", "engineer", "--title", "fix it", "--brief", brief]
        <> ["--goal", "fix the parser", "--fuel", "low"]

roundUrl :: Text
roundUrl = "https://github.com/acme/widget/pull/7"

-- | A refusal's words about 'roundUrl'.
onPr :: Text -> Text
onPr why = "state chief: --pr " <> roundUrl <> " - " <> why

roundOf :: Text -> [Text]
roundOf brief =
    ["chief", "start", "round", "--repo", "/work", "--pr", roundUrl]
        <> ["--title", "fix it", "--brief", brief, "--goal", "fix the parser"]

-- | 'roundOf' refused, exit 2, with these words about its PR and this fix, that git made nothing for.
refusesRound :: IORef World -> Text -> Text -> Text -> IO ()
refusesRound world brief why fix =
    refusesMakingNothing world (roundOf brief) (onPr why, [fix])

-- | 'refusesRound' as this run, not over, has the PR or its head.
refusesRoundOfLive :: IORef World -> Text -> Text -> IO ()
refusesRoundOfLive world brief run =
    refusesRound
        world
        brief
        ("run " <> run <> " has it and is not over: message its session")
        (reviveWhenDead run)

-- | The fix that revives this run.
reviveWhenDead :: Text -> Text
reviveWhenDead run = "chief start revive " <> run <> "  # when its session is dead"

reviveOf :: Text -> [Text]
reviveOf run = ["chief", "start", "revive", run]

-- | The option that names the main checkout as the run's repository.
fromWork :: [Text]
fromWork = ["--repo", "/work"]

-- | A run started in a worktree of its own, @/other@, where later calls run.
startedAtOther :: IORef World -> [Text] -> IO Text
startedAtOther world = startedAt world "/other"

-- | A run started in a worktree of its own at this top, where later calls run.
startedAt :: IORef World -> FilePath -> [Text] -> IO Text
startedAt world top argv = do
    addWorktree world top
    cdInto world top
    -- Past the bytes that made the id of the run 'briefed' started.
    entropySpent world 16
    startedIn world (["--notes", "/theirs"] <> argv)

-- | A run session @s7@ started in @/other@; calls run at @/work@ as chief's again.
deadAtOther :: IORef World -> IO Text
deadAtOther world = deadAt world "/other" []

-- | 'deadAtOther', at this top and started with these options.
deadAt :: IORef World -> FilePath -> [Text] -> IO Text
deadAt world top options = do
    exported world "STATE_SESSION" "s7"
    run <- startedAt world top options
    exported world "STATE_SESSION" "s1"
    cdInto world "/work"
    run <$ mintsFirstSession world

{- | A run of this flow at 'ownRepo', which names no repository, its dead
session @s7@ launched in this folder. Chief is 'briefed', and origin answers again.
-}
deadLaunchedFrom :: IORef World -> Text -> FilePath -> IO Text
deadLaunchedFrom world flow folder = do
    _ <- briefed world
    before' <- (.origin) <$> readIORef world
    modifyIORef' world (\w -> w {origin = Nothing})
    run <- deadAt world ownRepo ["--flow", flow]
    launchedFrom world folder run
    run <$ modifyIORef' world (\w -> w {origin = before'})

{- | Where a run is as in a repo of its own, as @~/.10x/<run>@ is: the doubles
have one repo, and the relay's folder rule takes no bridge for the run's place in it.
-}
ownRepo :: (IsString s) => s
ownRepo = "/work/.claude/worktrees/bridge-run_own"

-- | The run bound to session @s7@, launched in this folder.
launchedFrom :: IORef World -> FilePath -> Text -> IO ()
launchedFrom world folder run = boundIn world "s7" folder (initPrinted run)

-- | This session, launched in this folder, bound to the run its @state init@ printed.
boundIn :: IORef World -> Text -> FilePath -> Text -> IO ()
boundIn world session folder =
    hookSucceeds world "bind" . asSession session . leadInitRanIn folder

-- | A revive of the run starts here, says nothing beside it, and leaves this and 'ownRepo' alone locked, by chief.
revivesIn :: IORef World -> Text -> FilePath -> IO ()
revivesIn world run top = do
    ran <- state world (reviveOf run)

    (_, checkouts) <- made world
    (ran.code, printed "worktree" ran, ran.err, checkouts.locks)
        `shouldBe` ( 0
                   , Just top
                   , []
                   , Map.fromList [(at, Just (LockReason "chief")) | at <- [ownRepo, top]]
                   )

-- | Where a 10x's lead was launched.
data LaunchedIn
    = AtRoot
    | InSubfolder
    | InBridge
    | InRemovedWorktree
    | InNoRepository
    deriving stock (Bounded, Enum, Eq, Show)

-- | A dead 10x of no known repository launched so, in a folder of this name.
deadTenXFrom :: IORef World -> LaunchedIn -> FilePath -> IO Text
deadTenXFrom world launch name =
    deadLaunchedFrom world "10x" =<< case launch of
        AtRoot -> pure "/work"
        InSubfolder -> ("/work/" <> name) <$ putFile world ("/work/" <> name <> "/file") "text"
        InBridge -> bridge <$ addWorktree world bridge
        InRemovedWorktree -> pure ("/work/.claude/worktrees/" <> name)
        InNoRepository -> pure ("/elsewhere/" <> name)
  where
    bridge = "/work/.claude/worktrees/bridge-" <> name

-- | Every folder the relay names for the successor of the run at 'ownRepo', once handed over.
relayedDirs :: IORef World -> IO [Text]
relayedDirs world = do
    exported world "STATE_SESSION" "s7"
    cdInto world ownRepo
    succeeds world ["record", "instructed", "goal", "build it"]
    succeeds world userHandover
    mapMaybe (Text.stripPrefix "successor dir: ") <$> called world relaySuccessor

-- | 'deadAtOther' once chief is 'briefed'.
briefedDead :: IORef World -> IO Text
briefedDead world = briefed world *> deadAtOther world

-- | 'briefedDead', its session's launch logged by chief first.
launchedDead :: IORef World -> IO Text
launchedDead world = briefed world *> launchedBy world "s7" *> deadAtOther world

-- | This done at @/other@; calls run at @/work@ again.
atOther :: IORef World -> IO a -> IO a
atOther world act = cdInto world "/other" *> act <* cdInto world "/work"

-- | A successor's launch in tmux session @theirs-1@, as a relay logs it.
successorLaunched :: Event
successorLaunched =
    SelfResumed
        ( SuccessorLaunched
            ( Launch
                (Successor (titled "theirs · restart 1") (titled "theirs-1") (titled "linux"))
                1
            )
        )

-- | 'deadAtOther', its run driven through these acts before its session died.
drivenAtOther :: IORef World -> [Act] -> IO Text
drivenAtOther world acts = do
    run <- deadAtOther world
    run <$ atOther world (driveOn world acts)

-- | 'deadAtOther', its run closed by chief with a question open: its id, and what was pending.
closedAtOther :: IORef World -> IO (Text, [Text])
closedAtOther world = do
    run <- deadAtOther world
    _ <- atOther world $ askedToUser world
    pending <- pendingAtOther world
    pending `shouldSatisfy` any (Text.isInfixOf "which store?")
    (run, pending) <$ closedByChiefIn world "/theirs"

-- | What the run at @/other@ awaits an answer to, as @state pending@ lists it.
pendingAtOther :: IORef World -> IO [Text]
pendingAtOther world = atOther world $ called world ["pending"]

-- | The worktree at this top is on this branch, which this repository has at the main checkout's HEAD.
onBranchAt :: IORef World -> FilePath -> Text -> IO ()
onBranchAt world top name = do
    headAt world top (OnBranch (Branch name))
    modifyIORef' world $ \w ->
        w
            { checkouts =
                w.checkouts {branches = (Branch name, headOf w.commits) : w.checkouts.branches}
            }

-- | The worktree at this top is on this.
headAt :: IORef World -> FilePath -> HeadAt -> IO ()
headAt world top at = modifyIORef' world $ \w ->
    w {checkouts = w.checkouts {heads = Map.insert top at w.checkouts.heads}}

-- | Origin has these branches too.
onOrigin :: IORef World -> [Text] -> IO ()
onOrigin world names = modifyIORef' world $ \w ->
    w {originBranches = w.originBranches <> map Branch names}

-- | Origin's only known tip: this branch, after this many commits.
tipOnOrigin :: IORef World -> Text -> Int -> IO ()
tipOnOrigin world name commits =
    modifyIORef' world (\w -> w {originTips = [(Branch name, headOf commits)]})

-- | Git's worktrees, and what @/other@ is on and locked by.
type Placed = ([FilePath], Maybe HeadAt, Maybe LockReason)

-- | @/other@ alone, on this, locked by chief.
otherOn :: HeadAt -> Placed
otherOn at = (["/other"], Just at, Just (LockReason "chief"))

-- | The events the run at @/other@ logged after these.
theirsGained :: IORef World -> [Text] -> IO [Text]
theirsGained world earlier = loggedEventsIn world "/theirs" `gainedSince` earlier

-- | The run revived from @/work@: what it printed, git's worktrees, and what @/other@ is on and locked by.
revived ::
    IORef World -> Text -> IO (Ran, Placed)
revived world run = do
    ran <- state world (reviveOf run <> fromWork)
    _ <- succeeded ran
    (tops, checkouts) <- made world
    pure
        ( ran
        ,
            ( tops
            , Map.lookup "/other" checkouts.heads
            , join (Map.lookup "/other" checkouts.locks)
            )
        )

{- | A revive is refused when this is done to its run while git locks the
worktree, and the run's log holds the event of that alone.
-}
refusesChanged ::
    IORef World -> (forall es. (Log :> es) => RunId -> Eff es ()) -> Text -> IO ()
refusesChanged world change logs = do
    run <- briefedDead world
    atOther world $ takenOverBy world "s7" Null run
    before' <- loggedEventsIn world "/theirs"

    ran <- revivedAsLocked world change run

    (ran.code, ran.out, ran.err)
        `shouldBe` ( 2
                   , []
                   ,
                       [ "state chief: run "
                            <> run
                            <> " - it changed while this revived it, so its agent may be alive"
                       , "fix: " <> reviveWhenDead run
                       ]
                   )
    theirsGained world before' `shouldReturn` [logs]

-- | What a revive of the run prints when this is done to it while git locks the worktree.
revivedAsLocked ::
    IORef World -> (forall es. (Log :> es) => RunId -> Eff es ()) -> Text -> IO Ran
revivedAsLocked world change run =
    ranProgram world $
        asGitIsAsked
            (\case WorktreeLock _ _ -> True; _ -> False)
            (traverse_ change (parseRunId run))
            (Shell.main (reviveOf run))

-- | The run's own session opens it again, then stops it for a reason of its own.
reopenedThenStopped :: (Log :> es) => RunId -> Eff es ()
reopenedThenStopped run = Log.locked run ((,()) . foldMap added)
  where
    added stored =
        [ newest {seq = newest.seq + after, source = Cli, event}
        | newest <- take 1 (reverse stored.events)
        , (after, event) <-
            [ (1, OfEngine (Reopened "the user came back"))
            , (2, OfEngine (Stopped (Stop (Gave Failed) "no access")))
            ]
        ]

-- | A revive of this run with these options refused with these words about it, that git made nothing for.
refusesRevive :: IORef World -> Text -> [Text] -> Text -> IO ()
refusesRevive world run options why =
    refusesMakingNothing
        world
        (reviveOf run <> options)
        ("state chief: run " <> run <> " - " <> why, ["chief start revive --help"])

-- | GitHub shows 'roundUrl' in this state, its head @fix/a@ in this repository, and origin has that branch.
showsRoundPr :: IORef World -> Text -> Text -> IO ()
showsRoundPr world =
    gitHubShowsPr world (fromJust (parsePrAddress roundUrl)) (Branch "fix/a")

-- | What 'made' reads once this worktree alone is git's: on @fix/a@, locked by chief.
onHead :: FilePath -> ([FilePath], Checkouts)
onHead top =
    ( [top]
    , Checkouts
        { heads = Map.singleton top (OnBranch (Branch "fix/a"))
        , locks = Map.singleton top (Just (LockReason "chief"))
        , branches = [(Branch "fix/a", headOf 0)]
        }
    )

-- | The launch of 'newOf' logged as this session's.
launchedBy :: IORef World -> Text -> IO ()
launchedBy world session = succeeds world launch
  where
    launch =
        replacing "--session" session
            . replacing "--worktree" leftover
            . replacing "--branch" "fix/a"
            $ launchOf "fix it"
