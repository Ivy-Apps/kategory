module App.RouteSpec (spec) where

import App.Route
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Hooks.Api (
    Agent (..),
    Caller (..),
    Gate (..),
    LeadSkill (..),
 )
import Run.Table (Steps)
import Run.Testlib.RunGen (loadSteps)
import Shared.Stored.FlowName (FlowName (..))
import Shared.Stored.Id (RunId, runIdText)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "routing a shell command's state calls" $ do
    steps <- runIO loadSteps
    let calls = stateCalls steps "/work"
        subs = map (.sub) . calls
        at = StateCall

    describe "the state calls of a command" $ do
        it "finds a call in the hook's directory" $
            calls "state next" `shouldBe` [at "/work" "next" "state next"]

        it "moves the calls after a cd, absolute or relative to the directory before" $
            [calls "cd /wt && state next", calls "cd wt && state pending; state next"]
                `shouldBe` [ [at "/wt" "next" "state next"]
                           , [at "/work/wt" "pending" "state pending", at "/work/wt" "next" "state next"]
                           ]

        it "splits at every list and pipe operator" $
            map
                subs
                [ "state next || state pending"
                , "state next | tail -5"
                , "state next & state pending"
                , "state next\nstate pending"
                ]
                `shouldBe` [["next", "pending"], ["next"], ["next", "pending"], ["next", "pending"]]

        it "reads quotes, so an operator in an argument splits nothing" $
            calls "state ask --kind Design 'a && b; c' \"d | e\""
                `shouldBe` [at "/work" "ask" "state ask --kind Design 'a && b; c' \"d | e\""]

        it "reads a line continuation as nothing" $
            calls "cd /wt \\\n  && state next" `shouldBe` [at "/wt" "next" "state next"]

        it
            "reads a here-document's body as no command, its delimiter kept in the call's text"
            $ calls "state next <<'EOF'\nstate pending\nEOF\nstate next"
                `shouldBe` [at "/work" "next" "state next <<'EOF'", at "/work" "next" "state next"]

        it "drops a redirection from the call's argv but keeps it in its text" $
            calls "state next 2>&1 | tail -3"
                `shouldBe` [at "/work" "next" "state next 2>&1"]

        it "reads a quoted redirection target as one word, spaces and all" $
            calls "state next < \"/notes/plan one.md\" && state pending"
                `shouldBe` [ at "/work" "next" "state next < \"/notes/plan one.md\""
                           , at "/work" "pending" "state pending"
                           ]

        it
            "routes no call that reads no run: init, help, render, or argv state refuses (#468)"
            $ map
                calls
                [ "state init --notes /n"
                , "state help"
                , "state next --help"
                , "state render stop-rule"
                , "state nope"
                ]
                `shouldBe` replicate 5 []

        it
            "routes no show, which names its run, but routes next, pending and a write (#468)"
            $ map
                subs
                ["state show", "state next", "state pending", "state void 3 --why typo"]
                `shouldBe` [[], ["next"], ["pending"], ["void"]]

        it "routes no need's close, which names its run, but routes a need's record" $
            map
                subs
                [ "state record user_needed 0a1b2c3d:5 --done"
                , "state record user_needed 'log in to the console'"
                ]
                `shouldBe` [[], ["record"]]

        it
            "routes nothing it cannot read: a subshell, a substitution, a heredoc, an open quote"
            $ map
                calls
                [ "(cd /wt && state next)"
                , "state record x --note \"$(date)\""
                , "state ask <<EOF\nhi\nEOF"
                , "state next 'open"
                ]
                `shouldBe` replicate 4 []

        it "routes no call after a cd to a directory it cannot name" $
            map
                calls
                [ "cd $WT && state next"
                , "cd ~/wt && state next"
                , "cd - && state next"
                , "cd && state next"
                ]
                `shouldBe` replicate 4 []

        it "ignores a comment and a command that is not state" $
            calls "git status # state next" `shouldBe` []

        it "a_call_after_cd_runs_in_that_directory" . hedgehog $ do
            dir <- forAll genDir
            sub <- forAll (Gen.element ["next", "pending"])
            calls ("cd " <> Text.pack dir <> " && state " <> sub)
                === [at dir sub ("state " <> sub)]

        it "a_single_quoted_directory_reads_back_whole" . hedgehog $ do
            dir <-
                forAll (Gen.string (Range.linear 1 20) (Gen.filter (/= '\'') Gen.unicode))
            map
                (.dir)
                (stateCalls steps "/" ("cd '/" <> Text.pack dir <> "' && state next"))
                === ["/" <> dir]

    describe "whether a command calls state"
        $ it
            "finds a state call in any simple command, never as another command's argument"
        $ map
            callsState
            ["state next", "cd /x && state next", "state nonsense", "ls", "echo state"]
            `shouldBe` [True, True, True, False, False]

    describe "the verdict" $ do
        let bound = runId "0a1b2c3d"
            routed = route bound "/repo/.claude/worktrees/child"
            next = at "/repo" "next" "state next"
            own = Just (Target "/repo/.claude/worktrees/child" Nothing)
            other = Just (Target "/repo" Nothing)
            childOf parent = Just (Target "/repo/.claude/worktrees/grandchild" (Just (runId parent)))
            inChild = at "/repo/.claude/worktrees/grandchild"
            green = inChild "record" "state record await_ci.green"
            answer = inChild "answer" "state answer 0e0e0e0e:1 postgres"
            nextInChild = inChild "next" "state next"
        it "allows a call in the bound worktree" $
            routed [(next, own)] `shouldBe` Nothing

        it
            "allows a record and an answer in the worktree of the bound run's child (#489)"
            $ routed [(green, childOf "0a1b2c3d"), (answer, childOf "0a1b2c3d")]
                `shouldBe` Nothing

        it "allows a stop in the worktree of the bound run's child (#588)" $
            routed [(inChild "stop" "state stop failed died", childOf "0a1b2c3d")]
                `shouldBe` Nothing

        it
            "allows a next in the worktree of the bound run's child, as a review-lead drives its review run (#660)"
            $ routed [(nextInChild, childOf "0a1b2c3d")] `shouldBe` Nothing

        it "denies a record in the worktree of another run's child, naming the fix" $
            routed [(green, childOf "0f0f0f0f")]
                `shouldBe` Just
                    ( "state record: the run at /repo/.claude/worktrees/grandchild is not this agent's - this agent is bound to run 0a1b2c3d at /repo/.claude/worktrees/child\n"
                        <> "fix: cd /repo/.claude/worktrees/child && state record await_ci.green\n"
                    )

        it
            "denies a next in the worktree of another run's child, as of a grandchild or a sibling's child"
            $ routed [(nextInChild, childOf "0f0f0f0f")]
                `shouldSatisfy` deniedWithEnd "fix: cd /repo/.claude/worktrees/child && state next\n"

        it "denies a record in a worktree whose run is no child" $
            routed
                [(green, Just (Target "/repo/.claude/worktrees/grandchild" Nothing))]
                `shouldSatisfy` deniedWithStart "state record:"

        it "denies a child's call in its parent's worktree" $
            route
                (runId "0e0e0e0e")
                "/repo/.claude/worktrees/grandchild"
                [(next, own)]
                `shouldSatisfy` deniedWithStart
                    "state next: the run at /repo/.claude/worktrees/child is not this agent's"

        it
            "denies a call in another worktree, even the one the bound worktree sits in, naming the fix (#411)"
            $ routed [(next, other)]
                `shouldBe` Just
                    ( "state next: the run at /repo is not this agent's - this agent is bound to run 0a1b2c3d at /repo/.claude/worktrees/child\n"
                        <> "fix: cd /repo/.claude/worktrees/child && state next\n"
                    )

        it
            "compares a call to the worktree the run store places the bound run at (#608)"
            $ map
                ( \target ->
                    route bound "/state/worktrees/0a1b2c3d" [(next, Just (Target target Nothing))]
                )
                ["/state/worktrees/0a1b2c3d", "/repo/.claude/worktrees/child"]
                `shouldBe` [ Nothing
                           , Just
                                ( "state next: the run at /repo/.claude/worktrees/child is not this agent's - this agent is bound to run 0a1b2c3d at /state/worktrees/0a1b2c3d\n"
                                    <> "fix: cd /state/worktrees/0a1b2c3d && state next\n"
                                )
                           ]

        it "denies a call in no worktree" $
            routed [(at "/tmp" "pending" "state pending", Nothing)]
                `shouldSatisfy` deniedWithStart "state pending: /tmp is in no git worktree"

        it "denies by the first call at another run" $
            routed [(next, own), (at "/repo" "pending" "state pending", other)]
                `shouldSatisfy` deniedWithStart "state pending:"

        it "quotes a bound worktree a shell would split" $
            route bound "/home/me/my repo" [(next, other)]
                `shouldSatisfy` deniedWithEnd "fix: cd '/home/me/my repo' && state next\n"

        it "a_call_in_the_bound_or_a_direct_child_worktree_goes_on" . hedgehog $ do
            run <- forAll genRunId
            target <-
                forAll
                    ( Gen.element
                        [ Target "/bound" Nothing
                        , Target "/bound" (Just run)
                        , Target "/child" (Just run)
                        ]
                    )
            call <- forAll genRoutedCall
            route run "/bound" [(call, Just target)] === Nothing

        it "a_call_in_any_other_worktree_is_denied" . hedgehog $ do
            run <- forAll genRunId
            parent <- forAll (Gen.maybe (Gen.filter (/= run) genRunId))
            call <- forAll genRoutedCall
            assert . isJust $ route run "/bound" [(call, Just (Target "/other" parent))]

    chiefSpec steps

    ownChildSpec steps

    initSpec

    gateSpec

chiefSpec :: Steps -> Spec
chiefSpec steps = describe "a subagent's chief command" $ do
    it "denies it, naming what to do instead" $
        chiefOnly steps "cd /p && chief merge 7"
            `shouldBe` Just
                ( "state chief: a subagent may not run chief merge 7 - chief's commands are its lead's alone\n"
                    <> "fix: hand back to your caller what it should run\n"
                )

    for_
        [ "chief"
        , "state chief merge 7"
        , "state chief admin --order 3 '/deploy web'"
        , "git status; chief list | tail -3"
        , "X=1 chief list"
        , "X=1 Y_2='a b' state chief list"
        , "timeout 30 chief merge 7"
        , "timeout -k 5 30s chief merge 7"
        , "timeout --signal=KILL --foreground 30 state chief list"
        , "nohup chief list &"
        , "nice -n 5 chief list"
        , "nice -5 chief list"
        , "command chief list"
        , "command -p -- chief list"
        , "time -p chief list"
        , "stdbuf -oL chief list"
        , "stdbuf -o L chief list"
        , "echo 7 | xargs chief merge"
        , "echo 7 | xargs -n 1 chief merge"
        , "echo 7 | xargs -r -I {} -P 4 chief merge {}"
        , "xargs --arg-file ids --max-args 1 state chief merge"
        , "echo 7 | xargs -n1 --max-procs=4 chief merge"
        , "echo 7 | xargs --max-lines chief merge"
        , "X=1 timeout 30 nice -n 5 chief list"
        , "state answer \"K52 A, N7 3\" --said 'K52 A, N7 3'"
        , "timeout 30 state answer r1:1 A --said A"
        , "state answer \"K52 A\" --quote 'We use sqlite'"
        , "state answer r1:1 A --quote=sqlite --file docs/rules.md"
        , "chief merge -h 7"
        , "chief merge 7 help"
        , "state chief roadmap park x --needs-user --help"
        , "chief say 7 -- --help"
        , "chief tell 7 -- --help"
        , "echo 7 | xargs chief merge --help"
        , "chief --help && chief merge 7"
        ]
        $ \command ->
            it ("denies: " <> Text.unpack command) $
                chiefOnly steps command `shouldSatisfy` isJust

    for_
        [ "echo chief"
        , "state answer r1:1 A"
        , "rg chief"
        , "git commit -m \"chief list && chief merge\""
        , "cat chief/SKILL.md"
        , "chief-foo"
        , "state next"
        , "state slice chief"
        , "state init --notes chief"
        , "timeout 30 rg chief"
        , "timeout chief"
        , "ls | xargs -n 1 rg chief"
        , "ls | xargs -I chief cat chief/SKILL.md"
        , "command -v chief"
        , "X=chief env"
        , "ls # chief list"
        , "cat <<'EOF'\nchief list\nEOF"
        , "chief --help"
        , "chief -h"
        , "state chief merge --help"
        , "chief roadmap leave-open --help"
        , "chief \"--help\""
        , "chief --help 2>&1 | head"
        , "X=1 timeout 30 chief merge -h && ls"
        ]
        $ \command ->
            it ("allows: " <> Text.unpack command) $
                chiefOnly steps command `shouldBe` Nothing

    it "a_command_with_no_chief_word_is_never_denied" . hedgehog $ do
        found <-
            forAll
                ( Gen.list
                    (Range.linear 0 12)
                    ( Gen.element
                        ( [ "state"
                          , "echo"
                          , "30"
                          , "-k"
                          , "-n"
                          , "X=chief"
                          , "chief-foo"
                          , "chief/x"
                          , "&&"
                          , "|"
                          , "\n"
                          ]
                            <> prefixes
                        )
                    )
                )
        chiefOnly steps (Text.unwords found) === Nothing

    it "no_shell_prefix_hides_a_chief_command" . hedgehog $ do
        before <- forAll (Gen.element ["", "cd /wt && ", "git status; ", "ls | "])
        leading <- forAll (Gen.list (Range.linear 0 5) (Gen.element prefixes))
        called <- forAll (Gen.element ["chief", "chief merge 7", "state chief list"])
        after <- forAll (Gen.element ["", " && ls", " | tail -3", " 2>&1"])
        assert . isJust . chiefOnly steps $
            before <> Text.unwords (leading <> [called]) <> after

    it "a_chief_call_that_does_not_end_in_a_lone_help_flag_is_denied" . hedgehog $ do
        called <- forAll (Gen.element ["chief", "state chief"])
        let plain = Gen.element ["merge", "7", "roadmap", "leave-open", "help", "h"]
            dashed = Gen.element ["--", "-", "-h", "--help", "--needs-user", "--said=x", "-n"]
            wordsOf = Gen.list (Range.linear 0 4)
        argv <-
            forAll . Gen.choice $
                [ (<>) <$> wordsOf (Gen.choice [plain, dashed]) <*> (pure <$> plain)
                , do
                    start <- wordsOf plain
                    flag <- dashed
                    end <- wordsOf plain
                    asked <- Gen.element ["--help", "-h"]
                    pure (start <> [flag] <> end <> [asked])
                ]
        assert . isJust . chiefOnly steps . Text.unwords $ called : argv
  where
    prefixes =
        [ "X=1"
        , "timeout 30"
        , "timeout -k 5 30s"
        , "nohup"
        , "nice -n 5"
        , "command"
        , "time"
        , "stdbuf -oL"
        , "xargs"
        , "xargs -n 1"
        ]

ownChildSpec :: Steps -> Spec
ownChildSpec steps = describe "a root session's init of its own run's child" $ do
    it "denies it, naming the spawn that starts the child instead" $
        ownChildInit
            steps
            (runId "0a1b2c3d")
            "cd /p && state init --notes /n --flow review --parent 0a1b2c3d --pr https://github.com/o/r/pull/7"
            `shouldBe` Just
                ( "state init: state init --notes /n --flow review --parent 0a1b2c3d --pr https://github.com/o/r/pull/7 starts a child of run 0a1b2c3d, which this session leads - the init would bind this session to the child, and leave its own run with no lead\n"
                    <> "fix: spawn the child's role with that line as its brief; if no spawn is due, run state next\n"
                )

    it "allows a user's run, a --child run and a resume" $
        map
            (ownChildInit steps (runId "0a1b2c3d"))
            [ "state init --notes /n"
            , "state init --notes /n --child"
            , "state init --resume 0a1b2c3d"
            ]
            `shouldBe` replicate 3 Nothing

    it "an_init_under_the_bound_run_is_denied_whatever_its_shape" . hedgehog $ do
        bound <- forAll genHexRunId
        child <- forAll (genChildInit bound)
        assert . isJust $ ownChildInit steps bound child

    it "an_init_under_any_other_run_goes_on" . hedgehog $ do
        bound <- forAll genHexRunId
        other <- forAll (Gen.filter (/= bound) genHexRunId)
        child <- forAll (genChildInit other)
        ownChildInit steps bound child === Nothing

initSpec :: Spec
initSpec = describe "a state init with a command after it" $ do
    it "denies the review-lead's chained init, naming the fix" $
        initNotLast
            "cd /p && state init --flow review --parent 0a1b2c3d --pr https://github.com/o/r/pull/7 && state record fuel.set max && state next"
            `shouldBe` Just
                ( "state init: state init --flow review --parent 0a1b2c3d --pr https://github.com/o/r/pull/7 is followed by another command - a later command can fail the call or cut the run line init prints\n"
                    <> "fix: cd /p && state init --flow review --parent 0a1b2c3d --pr https://github.com/o/r/pull/7  # run state init alone: it binds you only when its call succeeds; then follow the lines it prints\n"
                )

    it "denies a piped init, a listed one and a chained resume" $
        map
            initNotLast
            [ "state init --notes /n | tail -3"
            , "state init --notes /n; state next"
            , "state init --resume 0a1b2c3d && state next"
            ]
            `shouldSatisfy` all isJust

    it "allows an init alone, after a cd, or with its output redirected" $
        map
            initNotLast
            [ "state init --notes /n"
            , "cd /wt && state init --notes /n"
            , "state init --resume 0a1b2c3d 2>&1"
            ]
            `shouldBe` replicate 3 Nothing

    it "an_init_followed_by_any_command_is_denied" . hedgehog $ do
        initLine <- forAll genInit
        operator <- forAll (Gen.element ["&&", "||", ";", "&", "|", "\n"])
        later <-
            forAll
                (Gen.element ["state next", "state record fuel.set max", "tail -5", "echo done"])
        assert . isJust . initNotLast $ initLine <> " " <> operator <> " " <> later

    it "an_init_last_is_never_denied" . hedgehog $ do
        before <-
            forAll (Gen.element ["", "cd /wt && ", "git status; ", "state pending || "])
        initLine <- forAll genInit
        assert . isNothing . initNotLast $ before <> initLine

gateSpec :: Spec
gateSpec = describe "the gate of an agent bound to no run" $ do
    let denied lead = map (gate lead Nothing)
        writes =
            [Edits (Just "/w/a.hs"), Writes (Just "/w/b.md"), Spawns Nothing Nothing]
                <> map RunsShell recordedCommands
        initFix = "fix: state init --notes \"/tmp/engineer-<owner>-<repo>-<slug>/\"\n"
    it "denies a typed /engineer's edit, naming the init that starts its run" $
        gate engineer Nothing (Edits (Just "/w/a.hs"))
            `shouldBe` Just
                ( "state init: this lead has no run, so its edit waits - a lead's writes go in its run's record, which `state init` starts\n"
                    <> initFix
                )

    it "names the init that takes the worktree's live run over, then a new run's" $
        gate engineer (Just (runId "0a1b2c3d")) (Edits (Just "/w/a.hs"))
            `shouldSatisfy` deniedWithEnd
                "fix: state init --resume 0a1b2c3d  # takes run 0a1b2c3d over and binds this session; run state init alone: it binds you only when its call succeeds, and a piped or filtered init binds none\nfix: state init --notes \"/tmp/engineer-<owner>-<repo>-<slug>/\"  # a new run\n"

    it "points a spawned lead at its prompt's init even where a run lives" $
        gate RoleLead (Just (runId "0a1b2c3d")) (Spawns Nothing Nothing)
            `shouldSatisfy` deniedWithEnd
                "fix: run the `state init` line in your prompt, as written\n"

    it
        "denies a skill lead's every write, spawn, commit, push and PR opened or merged"
        $ denied engineer writes
            `shouldSatisfy` all (deniedWithEnd initFix)

    it "points a typed /10x-engineer at the init its run directory takes" $
        denied (SkillLead TenXSkill) writes
            `shouldSatisfy` all
                ( deniedWithEnd
                    "fix: state init --notes \"$PWD\" --flow 10x  # in the run directory Intake or Resume names\n"
                )

    it "points a typed /architect at the architect's init" $
        denied (SkillLead ArchitectSkill) writes
            `shouldSatisfy` all
                ( deniedWithEnd
                    "fix: state init --notes \"/tmp/architect-<owner>-<repo>-<slug>/\" --flow architect\n"
                )

    it "points a typed /upgrader at the upgrader's init" $
        denied (SkillLead UpgraderSkill) writes
            `shouldSatisfy` all
                ( deniedWithEnd
                    "fix: state init --notes \"/tmp/upgrader-<owner>-<repo>-<slug>/\" --flow upgrader\n"
                )

    it "points a spawned lead at the init line in its prompt" $
        denied RoleLead writes
            `shouldSatisfy` all
                (deniedWithEnd "fix: run the `state init` line in your prompt, as written\n")

    it "points a root session started as review-lead at each review flow's init" $
        denied (RootLead (ReviewFlow :| [PrReviewFlow])) writes
            `shouldSatisfy` all
                ( deniedWithEnd $
                    Text.unlines
                        [ "fix: state init --notes \"/tmp/review-<owner>-<repo>-<slug>/\" --flow review --pr \"<pr-url>\""
                        , "fix: state init --notes \"/tmp/review-<owner>-<repo>-<slug>/\" --flow pr-review --pr \"<pr-url>\""
                        ]
                )

    it "names the command it denies, found among a compound's simple commands" $
        gate engineer Nothing (RunsShell "git add . && git commit -m x")
            `shouldSatisfy` deniedWithStart
                "state init: this lead has no run, so `git commit -m x` waits"

    it "lets a lead read, research and run state" $
        denied engineer (map RunsShell readCommands)
            `shouldBe` map (const Nothing) readCommands

    it "lets a command it cannot read go on" $
        denied
            RoleLead
            ( map
                RunsShell
                ["(git commit -m x)", "echo \"$(git push)\"", "git commit -m 'open"]
            )
            `shouldBe` replicate 3 Nothing

    it "never_gates_an_agent_that_leads_nothing" . hedgehog $ do
        call <- forAll (Gen.element (writes <> map RunsShell readCommands))
        gate NotLead Nothing call === Nothing

    it "leads by a role that leads a flow, else by a lead skill begun" $
        [ leadOf (spawned "engineer") (Just TenXSkill)
        , leadOf (spawned "10x") Nothing
        , leadOf (spawned "implementer") Nothing
        , leadOf (Root Nothing) Nothing
        , leadOf (Root Nothing) (Just TenXSkill)
        ]
            `shouldBe` [RoleLead, RoleLead, NotLead, NotLead, SkillLead TenXSkill]

    it "leads a root session by the flow its role leads, a review-lead's too" $
        [ leadOf (root "review-lead") Nothing
        , leadOf (root "engineer") (Just TenXSkill)
        , leadOf (root "build") Nothing
        , leadOf (root "build") (Just ArchitectSkill)
        , leadOf (spawned "review-lead") Nothing
        ]
            `shouldBe` [ RootLead (ReviewFlow :| [PrReviewFlow])
                       , RootLead (pure EngineerFlow)
                       , NotLead
                       , SkillLead ArchitectSkill
                       , NotLead
                       ]
  where
    engineer = SkillLead EngineerSkill
    spawned role = SpawnedAgent (Agent Nothing (Just (AgentRole role)) Nothing)
    root = Root . Just . AgentRole
    recordedCommands =
        [ "git commit -m x"
        , "git push"
        , "git -C /wt push -u origin HEAD"
        , "gh pr create --draft"
        , "gh pr merge 7 --squash"
        , "git add . && git commit -m x"
        ]
    readCommands =
        [ "git status"
        , "git log --oneline -3"
        , "gh pr view 7"
        , "state next"
        , "state init --notes /tmp/n --task t"
        , "echo git commit"
        ]

-- | A denial whose text starts so.
deniedWithStart :: Text -> Maybe Text -> Bool
deniedWithStart start = any (start `Text.isPrefixOf`)

-- | A denial whose text ends so, as its fix lines do.
deniedWithEnd :: Text -> Maybe Text -> Bool
deniedWithEnd end = any (end `Text.isSuffixOf`)

-- | A run id as the kernel makes one, so a shell line can name it.
genHexRunId :: Gen RunId
genHexRunId = runId <$> Gen.text (Range.singleton 8) Gen.hexit

-- | An init line of a child of this run: a fan-out's task, a direct child or a review.
genChildInit :: RunId -> Gen Text
genChildInit parent = do
    before <- Gen.element ["", "cd /wt && ", "git status; "]
    shape <-
        Gen.element
            [ ""
            , " --task t1"
            , " --flow review --pr https://github.com/o/r/pull/7"
            ]
    pure (before <> "state init --notes /n --parent " <> runIdText parent <> shape)

-- | A new or resumed init line.
genInit :: Gen Text
genInit =
    Gen.element
        [ "state init --notes /n"
        , "state init --flow review --parent 0a1b2c3d --pr https://github.com/o/r/pull/7"
        , "state init --resume 0a1b2c3d"
        ]

-- | A routed call, some reaching a child run before #660 and some not.
genRoutedCall :: Gen StateCall
genRoutedCall =
    Gen.element
        [ StateCall "/d" "next" "state next"
        , StateCall "/d" "record" "state record await_ci.green"
        , StateCall "/d" "stop" "state stop failed why"
        , StateCall "/d" "pending" "state pending"
        ]

-- | An absolute directory of plain path words, which a shell reads as written.
genDir :: Gen FilePath
genDir =
    foldMap ('/' :)
        <$> Gen.list
            (Range.linear 1 4)
            ( Gen.string
                (Range.linear 1 8)
                (Gen.element (['a' .. 'z'] <> ['0' .. '9'] <> "._-"))
            )
