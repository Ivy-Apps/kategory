{- | @state chief check@ and @state chief launched@ over the doubles: the run
a session leads as chief, each reason it is not, and a launch logged to it.
-}
module App.Shell.ChiefSpec (spec) where

import App.Shell qualified as Shell
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Hooks.Logic.Route (stateCalls)
import Run.Testlib.RunGen (loadSteps)
import System.Exit (ExitCode (..))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
 )

spec :: Spec
spec = describe "state chief over the doubles" $ before newWorld $ do
    describe "state chief check" $ do
        it
            "prints the run its session leads, alone, from any directory, logging nothing"
            $ \world -> do
                run <- chiefOf world
                addWorktree world "/other"
                cdInto world "/other"

                checked <- loggingNothing world $ state world ["chief", "check"]

                (checked.code, checked.out, checked.err) `shouldBe` (0, [run], [])

        it "refuses a call that names no session" $ \world -> do
            _ <- startedFleet world

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: no session - STATE_SESSION names none, so no run is known to be this session's"
                           , ["run it from the agent session that leads the fleet run"]
                           )

        it "refuses a session of no fleet run, naming the runs it has" $ \world -> do
            sessionExported world
            none <- checkRefusal world
            run <- boundRun world

            other <- checkRefusal world

            let fixes =
                    [ "state init --resume \"<run>\"  # run alone, when this session was cleared while it led one: "
                        <> "find its id with state sql \"SELECT id, notes_dir FROM runs LEFT JOIN run_states ON run_id = id WHERE flow = 'fleet' AND coalesce(status, 'active') = 'active' ORDER BY created_at DESC\""
                    , "/chief  # starts a fleet run"
                    ]
            (none, other)
                `shouldBe` ( ("state chief: session s1 - it started or took over no fleet run", fixes)
                           ,
                               ( "state chief: session s1 - it started or took over no fleet run, only "
                                    <> run
                                    <> " (engineer)"
                               , fixes
                               )
                           )

        it "refuses a fleet run a caller started" $ \world -> do
            sessionExported world
            run <- startedIn world ["--flow", "fleet", "--child"]

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: run "
                                <> run
                                <> " - another run or a caller started it, not the user"
                           , ["/chief  # starts a fleet run"]
                           )

        it "refuses a stopped run, to be reopened" $ \world -> do
            run <- chiefOf world
            succeeds world ["stop", "failed", "no", "access"]

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: run " <> run <> " - it stopped: failed no access"
                           , ["state init --resume " <> run <> " --reopen \"<why>\"  # run alone"]
                           )

        it "refuses a finished run" $ \world -> do
            run <- chiefOf world
            traverse_
                (\event -> called world ("record" : event))
                [["fuel.set", "max"], ["fleet.enough"], ["fleet/notes.done"]]

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: run " <> run <> " - it finished"
                           , ["/chief  # starts a fleet run"]
                           )

        it "refuses a run its session started but never took over" $ \world -> do
            sessionExported world
            run <- startedFleet world

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: run " <> run <> " - no session took it over"
                           , ["state init --resume " <> run <> "  # run alone"]
                           )

        it "refuses a run another session took over" $ \world -> do
            run <- chiefOf world
            takenOverBy world "s2" Null run

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: run " <> run <> " - session s2 leads it"
                           ,
                               [ "state init --resume "
                                    <> run
                                    <> "  # run alone, to take it over from that session"
                               ]
                           )

        it "refuses a run a subagent of its session took over" $ \world -> do
            sessionExported world
            run <- startedFleet world
            takenOverBy world "s1" (subagentOf "researcher" "a9") run

            refused <- checkRefusal world

            refused
                `shouldBe` ( "state chief: run " <> run <> " - subagent a9 of this session took it over"
                           ,
                               [ "state init --resume "
                                    <> run
                                    <> "  # run alone in a new session: in this one it changes nothing"
                               ]
                           )

        it "refuses a fleet run it cannot read, as any command does" $ \world -> do
            run <- chiefOf world
            editLog world appendUnread

            (said, fixes) <- checkRefusal world

            (Text.takeWhile (/= '-') said, fixes)
                `shouldBe` ( "state chief: run " <> run <> " has an event this state cannot read "
                           , ["upgrade state"]
                           )

    describe "state chief launched" $ do
        it
            "logs one launch to chief's run from another run's worktree, the same again none"
            $ \world -> do
                run <- chiefOf world
                before' <- loggedEvents world

                (first', again, others) <- inOtherRun world $ do
                    first' <- state world (launchOf "main work")
                    again <- state world (launchOf "main work")
                    others <- loggedEventsIn world otherNotes
                    pure (first', again, others)

                gained <- loggedEvents world `gainedSince` before'
                let said = (0, ["launch of session s9 is in run " <> run])
                ( [(ran.code, ran.out) | ran <- [first', again]]
                    , gained
                    , others
                    )
                    `shouldBe` ([said, said], ["launched"], ["started"])

        it "refuses other facts for a session already launched, logging nothing" $ \world -> do
            run <- chiefOf world
            succeeds world (launchOf "main work")

            refused <- loggingNothing world $ refusal world "" (launchOf "other work")

            refused
                `shouldBe` ( "state chief: session s9 - run " <> run <> " logged its launch with other facts"
                           ,
                               [ "state dump "
                                    <> run
                                    <> "  # its launched line, and its roadmap_item_building line if it has one: repeat those facts, or name the session launched now"
                               ]
                           )

        it
            "logs the start of the roadmap item it builds with the launch, the same again none" $ \world -> do
            _ <- chiefWithItems world
            before' <- loggedEvents world

            succeeds world (buildingUpper ["lower"])
            succeeds world (buildingUpper ["lower"])

            gained <- loggedEvents world `gainedSince` before'
            gained `shouldBe` ["launched", "roadmap_item_building"]

        it "logs neither where the roadmap refuses the item's start" $ \world -> do
            _ <- chiefWithItems world

            (said, _) <- loggingNothing world $ refusal world "" (buildingUpper ["other"])

            Text.isInfixOf "upper" said `shouldBe` True

        for_
            [ ("another item", launchOf "main work" <> ["--roadmap-item", "lower"])
            , ("other bases", buildingUpper [])
            , ("no item", launchOf "main work")
            ]
            $ \(other, again) ->
                it
                    ( "refuses a session launched for an item again with "
                        <> other
                        <> ", logging nothing"
                    ) $ \world -> do
                    run <- chiefWithItems world
                    succeeds world (buildingUpper ["lower"])

                    (said, _) <- loggingNothing world $ refusal world "" again

                    said
                        `shouldBe` ("state chief: session s9 - run " <> run <> " logged its launch with other facts")

        it "refuses chief's own session as the launched one, logging nothing" $ \world -> do
            _ <- chiefOf world

            refused <- loggingNothing world $ refusal world "" ownLaunch

            refused
                `shouldBe` ( "state chief: session s1 - it is this session, chief's own, not the launched agent's"
                           ,
                               [ "state chief launched --repo acme/widget --worktree '/wt/a' --branch feat-a "
                                    <> "--title 'chief'\\''s work' --session \"<id>\"  # the launched agent's session id"
                               ]
                           )

        it "logs the launch and its item as the refusal of chief's own session says to" $ \world -> do
            _ <- chiefWithItems world
            before' <- loggedEvents world
            (_, fixes) <-
                refusal world "" (replacing "--session" "s1" (buildingUpper ["lower"]))

            for_ fixes (ranAsWritten world)

            gained <- loggedEvents world `gainedSince` before'
            gained `shouldBe` ["launched", "roadmap_item_building"]

        it "refuses what check refuses, logging nothing" $ \world -> do
            run <- chiefOf world
            takenOverBy world "s2" Null run

            (checked, refused) <-
                loggingNothing world $
                    (,) <$> checkRefusal world <*> refusal world "" (launchOf "main work")

            refused `shouldBe` checked

        it "logs nothing once another session takes the run over before the lock" $ \world -> do
            run <- parsedRunId =<< chiefOf world

            code <- inWorld world (takenOverFirst run (Shell.main (launchOf "main work")))

            events <- loggedEvents world
            (code, "launched" `elem` events) `shouldBe` (ExitFailure 2, False)

    describe "state chief close-issue" $
        it "refuses once another session takes the run over before the lock" $ \world -> do
            run <- parsedRunId =<< chiefOf world
            succeeds world ["record", "instructed", "permission", "acme/widget"]

            code <- inWorld world (takenOverFirst run (Shell.main closeCall))

            -- Past the lock GitHub's outage would exit 1.
            code `shouldBe` ExitFailure 2

    describe "the state chief grammar" $ do
        for_
            [ ("--repo", "acme", "--repo acme - a repo is <owner>/<name>, as gh names it")
            ,
                ( "--worktree"
                , "wt/a"
                , "--worktree wt/a - a worktree is an absolute path, such as /work/p3-parser"
                )
            , ("--branch", " ", "--branch   - one line, not blank")
            ,
                ( "--title"
                , "a\nb"
                , "--title a\nb - a title is one line, not blank, with no - at its start and no ; at its end"
                )
            ,
                ( "--title"
                , "fix it;"
                , "--title fix it; - a title is one line, not blank, with no - at its start and no ; at its end"
                )
            , ("--session", "", "--session - a session's id is not empty")
            ,
                ( "--roadmap-item"
                , "a b"
                , "--roadmap-item a b - a item id is one word with no comma"
                )
            , ("--base", "a,b", "--base a,b - a item id is one word with no comma")
            ]
            $ \(option, bad, said) ->
                it ("refuses " <> Text.unpack option <> " " <> show bad <> ", logging nothing") $ \world -> do
                    _ <- chiefOf world

                    ran <-
                        loggingNothing world . state world . replacing option bad $
                            buildingUpper ["lower"]

                    ran
                        `shouldRefuseWith` ( Text.lines ("state chief: " <> said)
                                                <> ["fix: state chief launched --help"]
                                           )

        it "prints its own usage on a bad call, as on a base of no item" $ \world -> do
            bad <-
                traverse
                    (state world)
                    [ ["chief"]
                    , ["chief", "nope"]
                    , ["chief", "launched"]
                    , launchOf "main work" <> ["--base", "lower"]
                    ]

            [(ran.code, any ("Usage: state chief" `Text.isPrefixOf`) ran.err) | ran <- bad]
                `shouldBe` replicate 4 (2, True)

        it "is left out of state help" $ \world -> do
            help <- called world ["help"]

            filter ("chief " `Text.isInfixOf`) help `shouldBe` []

        it "is not routed to the worktree it runs in" $ \_ -> do
            steps <- loadSteps
            foldMap
                (stateCalls steps "/work")
                ["state chief check", Text.unwords ("state" : launchOf "t")]
                `shouldBe` []

-- | How @state chief check@ refuses this session.
checkRefusal :: IORef World -> IO (Text, [Text])
checkRefusal world = refusal world "" ["chief", "check"]

-- | Chief's run, its id, with the items @lower@, @other@ and @upper@, which needs @lower@.
chiefWithItems :: IORef World -> IO Text
chiefWithItems world = do
    run <- chiefOf world
    brief <- briefStored world "/work" notes run
    for_ ["lower", "other"] $ \item -> succeeds world (adding item brief)
    run <$ succeeds world (adding "upper" brief <> ["--after", "lower"])

-- | The launch of an agent that builds @upper@ on the branches of these items.
buildingUpper :: [Text] -> [Text]
buildingUpper bases =
    launchOf "main work"
        <> ["--roadmap-item", "upper"]
        <> foldMap (\base -> ["--base", base]) bases

closeCall :: [Text]
closeCall =
    [ "chief"
    , "close-issue"
    , "acme/widget#1"
    , "--reason"
    , "completed"
    , "--why"
    , "done"
    ]

-- | A launch naming chief's own session, its title one the shell must quote.
ownLaunch :: [Text]
ownLaunch = replacing "--session" "s1" (launchOf "chief's work")
