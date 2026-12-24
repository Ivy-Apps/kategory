{- | @state chief check@ and @state chief launched@ over the doubles: the run
a session leads as chief, each reason it is not, and a launch logged to it.
-}
module State.Cli.Shell.ChiefSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effects.Clock (Clock (..))
import Effects.Log (Log)
import Effects.Log qualified as Log
import State.Cli.Route (stateCalls)
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.World
import State.Run.Event (
    Envelope (..),
    Event (SessionStarted),
    RunId,
    SessionId (..),
    Source (Cli),
    parseRunId,
 )
import State.Run.RunGen (loadSteps)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief over the doubles" $ before newWorld $ do
    describe "state chief check" $ do
        it
            "prints the run its session leads, alone, from any directory, logging nothing"
            $ \world -> do
                run <- chiefOf world
                before' <- loggedEvents world
                addWorktree world "/other"
                cdInto world "/other"

                checked <- state world ["chief", "check"]

                after' <- loggedEvents world
                ((checked.code, checked.out, checked.err), after')
                    `shouldBe` ((0, [run], []), before')

        it "refuses a call that names no session" $ \world -> do
            _ <- startedFleet world

            refused <- refusal world "" ["chief", "check"]

            refused
                `shouldBe` ( "state chief: no session - STATE_SESSION names none, so no run is known to be this session's"
                           , ["run it from the agent session that leads the fleet run"]
                           )

        it "refuses a session of no fleet run, naming the runs it has" $ \world -> do
            sessionExported world
            none <- refusal world "" ["chief", "check"]
            run <- boundRun world

            other <- refusal world "" ["chief", "check"]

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

            refused <- refusal world "" ["chief", "check"]

            refused
                `shouldBe` ( "state chief: run "
                                <> run
                                <> " - another run or a caller started it, not the user"
                           , ["/chief  # starts a fleet run"]
                           )

        it "refuses a stopped run, to be reopened" $ \world -> do
            run <- chiefOf world
            _ <- succeeded =<< state world ["stop", "failed", "no", "access"]

            refused <- refusal world "" ["chief", "check"]

            refused
                `shouldBe` ( "state chief: run " <> run <> " - it stopped: failed no access"
                           , ["state init --resume " <> run <> " --reopen \"<why>\"  # run alone"]
                           )

        it "refuses a finished run" $ \world -> do
            run <- chiefOf world
            mapM_
                (\event -> succeeded =<< state world ("record" : event))
                [["fuel.set", "max"], ["fleet.enough"], ["fleet/notes.done"]]

            refused <- refusal world "" ["chief", "check"]

            refused
                `shouldBe` ( "state chief: run " <> run <> " - it finished"
                           , ["/chief  # starts a fleet run"]
                           )

        it "refuses a run its session started but never took over" $ \world -> do
            sessionExported world
            run <- startedFleet world

            refused <- refusal world "" ["chief", "check"]

            refused
                `shouldBe` ( "state chief: run " <> run <> " - no session took it over"
                           , ["state init --resume " <> run <> "  # run alone"]
                           )

        it "refuses a run another session took over" $ \world -> do
            run <- chiefOf world
            takenOverBy world "s2" Null run

            refused <- refusal world "" ["chief", "check"]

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

            refused <- refusal world "" ["chief", "check"]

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

            (said, fixes) <- refusal world "" ["chief", "check"]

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

                after' <- loggedEvents world
                let said = (0, ["launch of session s9 is in run " <> run])
                ( [(ran.code, ran.out) | ran <- [first', again]]
                    , drop (length before') after'
                    , others
                    )
                    `shouldBe` ([said, said], ["launched"], ["started"])

        it "refuses other facts for a session already launched, logging nothing" $ \world -> do
            run <- chiefOf world
            _ <- succeeded =<< state world (launchOf "main work")
            before' <- loggedEvents world

            refused <- refusal world "" (launchOf "other work")

            after' <- loggedEvents world
            (refused, after')
                `shouldBe` (
                               ( "state chief: session s9 - run " <> run <> " logged its launch with other facts"
                               ,
                                   [ "state dump "
                                        <> run
                                        <> "  # its launched line: repeat those facts, or name the session launched now"
                                   ]
                               )
                           , before'
                           )

        it "refuses chief's own session as the launched one, logging nothing" $ \world -> do
            _ <- chiefOf world
            before' <- loggedEvents world

            refused <- refusal world "" ownLaunch

            after' <- loggedEvents world
            (refused, after')
                `shouldBe` (
                               ( "state chief: session s1 - it is this session, chief's own, not the launched agent's"
                               ,
                                   [ "state chief launched --repo acme/widget --worktree '/wt/a' --branch feat-a "
                                        <> "--title 'chief'\\''s work' --session \"<id>\"  # the launched agent's session id"
                                   ]
                               )
                           , before'
                           )

        it "logs the launch as the refusal of chief's own session says to" $ \world -> do
            _ <- chiefOf world
            before' <- loggedEvents world
            (_, fixes) <- refusal world "" ownLaunch

            for_ fixes (ranAsWritten world)

            after' <- loggedEvents world
            drop (length before') after' `shouldBe` ["launched"]

        it "refuses what check refuses, logging nothing" $ \world -> do
            run <- chiefOf world
            takenOverBy world "s2" Null run
            before' <- loggedEvents world

            checked <- refusal world "" ["chief", "check"]
            refused <- refusal world "" (launchOf "main work")

            after' <- loggedEvents world
            (refused, after') `shouldBe` (checked, before')

        it "logs nothing once another session takes the run over before the lock" $ \world -> do
            run <- maybe (fail "no run id") pure . parseRunId =<< chiefOf world

            code <- inWorld world (takenOverFirst run (Shell.main (launchOf "main work")))

            events <- loggedEvents world
            (code, "launched" `elem` events) `shouldBe` (ExitFailure 2, False)

    describe "state chief close-issue" $
        it "refuses once another session takes the run over before the lock" $ \world -> do
            run <- maybe (fail "no run id") pure . parseRunId =<< chiefOf world
            _ <-
                succeeded =<< state world ["record", "instructed", "permission", "acme/widget"]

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
            , ("--title", "a\nb", "title a\nb - a title is one line, not blank")
            , ("--session", "", "--session - a session's id is not empty")
            ]
            $ \(option, bad, said) ->
                it ("refuses a bad " <> Text.unpack option <> ", logging nothing") $ \world -> do
                    _ <- chiefOf world
                    before' <- loggedEvents world

                    ran <- state world (replacing option bad (launchOf "main work"))

                    after' <- loggedEvents world
                    (ran.code, ran.err, after')
                        `shouldBe` ( 2
                                   , Text.lines ("state chief: " <> said) <> ["fix: state chief launched --help"]
                                   , before'
                                   )

        it "prints its own usage on a bad call" $ \world -> do
            bad <-
                traverse (state world) [["chief"], ["chief", "nope"], ["chief", "launched"]]

            [(ran.code, any ("Usage: state chief" `Text.isPrefixOf`) ran.err) | ran <- bad]
                `shouldBe` replicate 3 (2, True)

        it "is left out of state help" $ \world -> do
            help <- succeeded =<< state world ["help"]

            filter ("chief " `Text.isInfixOf`) help `shouldBe` []

        it "is not routed to the worktree it runs in" $ \_ -> do
            steps <- loadSteps
            concatMap
                (stateCalls steps "/work")
                ["state chief check", Text.unwords ("state" : launchOf "t")]
                `shouldBe` []

-- | These arguments with this option's value replaced.
replacing :: Text -> Text -> [Text] -> [Text]
replacing option value argv = case break (== option) argv of
    (kept, _ : _ : rest) -> kept <> [option, value] <> rest
    _ -> argv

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

launchOf :: Text -> [Text]
launchOf title =
    [ "chief"
    , "launched"
    , "--repo"
    , "acme/widget"
    , "--worktree"
    , "/wt/a"
    , "--branch"
    , "feat-a"
    ]
        <> ["--title", title, "--session", "s9"]

{- | Session @s2@ takes the run over as the program reads the clock: after its
unlocked read of the run, before its lock.
-}
takenOverFirst ::
    (Clock :> es, Log :> es) => RunId -> Eff es a -> Eff es a
takenOverFirst run = interpose $ \env -> \case
    Now -> Log.locked run ((,()) . foldMap bindOf) >> passthrough env Now
    other -> passthrough env other
  where
    bindOf before' =
        [ bound
            { session = Just (SessionId "s2")
            , seq = (NonEmpty.last events).seq + 1
            , source = Cli
            }
        | Just events <- [NonEmpty.nonEmpty before'.events]
        , bound@Envelope {event = SessionStarted _} <- take 1 (reverse before'.events)
        ]
