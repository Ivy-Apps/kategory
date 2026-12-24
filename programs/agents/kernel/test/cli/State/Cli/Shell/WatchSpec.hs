-- | @state chief watch@ over the doubles: what ends it, when, and how.
module State.Cli.Shell.WatchSpec (spec) where

import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, addUTCTime, diffUTCTime)
import Doubles.GitHubPulls (GitHub (..))
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.Exception (throwIO)
import Effects.Clock (Clock (..), sleep)
import Effects.Gh (RateLimit (..))
import Effects.Log (Log (Roots))
import Effects.Sessions (SessionState (..))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.Protocol.Pull
import State.Protocol.PullGen (
    agent,
    approvable,
    approval,
    approver,
    at,
    blocked,
    check,
    headSha,
    mainSha,
    says,
 )
import State.Run.Event (
    Branch (..),
    RunId,
    SessionId (..),
    parseRunId,
 )
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief watch over the doubles" $ before newWorld $ do
    describe "with no digest" $ do
        it "prints at once each PR handed over, its state and the digest" $ \world -> do
            _ <- handedOver world

            watched <- state world ["chief", "watch"]

            (watched.code, map Text.unwords (Text.splitOn "\t" <$> watched.out))
                `shouldBe` ( 0
                           ,
                               [ "approved 04050607 engineer \\N s2 " <> prUrl <> " aaaaaaa bbbbbbb"
                               , "finished 04050607 engineer \\N s2"
                               , "snapshot 94669a5bf6b95d8b"
                               ]
                           )

        it "holds an approved PR unless its session is idle or proven dead" $ \world -> do
            _ <- handedOver world
            for_
                [ (Idle, "approved")
                , (Dead, "approved")
                , (AtWork "busy", "held")
                , (CannotTell "gone", "held")
                ]
                $ \(sessionIs, kind) -> do
                    modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", sessionIs)]}
                    watched <- state world ["chief", "watch"]
                    kinds watched.out `shouldBe` [kind, "snapshot"]

        it "holds it while its run has a turn, though the session is idle" $ \world -> do
            _ <- handedOverThen world []

            watched <- state world ["chief", "watch"]

            kinds watched.out `shouldBe` ["held", "snapshot"]

        it "names a PR that GitHub does not show" $ \world -> do
            _ <- handedOver world
            change world (\hub -> hub {pulls = Map.empty})

            watched <- state world ["chief", "watch"]

            kinds watched.out `shouldBe` ["not_found", "snapshot"]

        for_
            [ ("missing", Nothing, "not named")
            , ("empty", Just " \n", "not named")
            , ("malformed", Just "a/b\n", "not one login")
            , ("of two logins", Just "ana\nbob\n", "not one login")
            , ("the agents' own login", Just "Acme-Agent\n", "is the agents' own account")
            ]
            $ \(name, text, why) ->
                it ("approves nothing with an approver file that is " <> name) $ \world -> do
                    _ <- handedOver world
                    maybe (removeFile world approverFile) (putFile world approverFile) text

                    watched <- state world ["chief", "watch"]

                    (take 1 watched.out, kinds watched.out)
                        `shouldBe` (["approver\tnone\t" <> why], ["approver", "ready", "snapshot"])

        it "leaves out a PR into an epic's branch" $ \world -> do
            _ <- handedOver world
            change world (onPull (BasedOn (Branch "epic/x")))

            watched <- state world ["chief", "watch"]

            kinds watched.out `shouldBe` ["snapshot"]

    describe "with the digest it has seen" $ do
        for_
            [ ("a merge", "merged", onPull (MergedAt (addUTCTime (366 * 86400) (at 0))))
            , ("a conflict", "conflicting", onOpen (\o -> o {mergeability = Conflicted}))
            , ("a red check", "red", onOpen (blocked [check "ci-ok" Failed]))
            , ("a rule", "blocked", onOpen (\o -> o {mergeability = Barred ByRule}))
            , ("a push", "approved", onHead mainSha)
            ,
                ( "an approval, without words, of the head pushed since the last"
                , "approved"
                , onOpen
                    (\o -> o {opinions = [Opinion (Just approver) Approves (at 200) (Just headSha)]})
                )
            ,
                ( "changes requested"
                , "changes_requested"
                , onOpen (\o -> o {opinions = [approval {verdict = WantsChanges}]})
                )
            , ("a dismissed approval", "ready", onOpen (\o -> o {opinions = []}))
            ,
                ( "words of the approver"
                , "commented"
                , onOpen (\o -> o {said = [Said (Just approver) (at 200) Nothing ["Why?"]]})
                )
            ]
            $ \(name, kind, changed) ->
                it ("prints " <> name <> " once a second read finds it too") $ \world -> do
                    _ <- handedOver world
                    seen <- digestNow world
                    plan world [(90, changed)]

                    (watched, took) <- timed world (state world ["chief", "watch", seen])

                    (watched.code, kinds watched.out, took) `shouldBe` (0, [kind, "snapshot"], 135)

        for_
            [ ("a comment", "commented", \o -> o {said = [says approver 200]})
            ,
                ( "a request for changes"
                , "changes_requested"
                , \o -> o {opinions = [approval {verdict = WantsChanges}]}
                )
            ]
            $ \(name, kind, waits) ->
                it
                    ("prints more words of the approver, " <> name <> " of theirs still unanswered")
                    $ \world -> do
                        _ <- handedOver world
                        change world (onOpen waits)
                        seen <- digestNow world
                        plan world [(90, onOpen (\o -> o {said = says approver 300 : o.said}))]

                        watched <- state world ["chief", "watch", seen]

                        kinds watched.out `shouldBe` [kind, "snapshot"]

        it
            "prints more words of the approver on an approved PR, an agent having answered them all"
            $ \world -> do
                _ <- handedOver world
                let answeredAt time o = o {said = says approver time : says agent (time + 1) : o.said}
                change world (onOpen (answeredAt 200))
                seen <- digestNow world
                plan world [(90, onOpen (answeredAt 300))]

                watched <- state world ["chief", "watch", seen]

                kinds watched.out `shouldBe` ["approved", "snapshot"]

        it "prints a red default branch, which holds back no approved PR" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan
                world
                [(90, \hub -> hub {facts = hub.facts {mainChecks = [check "ci-ok" Failed]}})]

            watched <- state world ["chief", "watch", seen]
            whole <- state world ["chief", "watch"]

            map (kinds . (.out)) [watched, whole]
                `shouldBe` [["main_red", "snapshot"], ["approved", "main_red", "snapshot"]]

        it "prints a new line alone, and the next watch one that this did not confirm" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan
                world
                [ (90, onOpen (\o -> o {mergeability = Conflicted}))
                , (130, \hub -> hub {facts = hub.facts {mainChecks = [check "ci-ok" Failed]}})
                ]

            first' <- state world ["chief", "watch", seen]
            second <- state world ["chief", "watch", digestIn first'.out]

            map (map (Text.takeWhile (/= '\t')) . (.out)) [first', second]
                `shouldBe` [["conflicting", "snapshot"], ["main_red", "snapshot"]]

        it "goes on when a PR is closed, and prints it again when it is back" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan world [(90, onPull ClosedUnmerged)]

            (closed, took) <- timed world (state world ["chief", "watch", seen])
            change world (onPull (UpForMerge approvable))
            back <- state world ["chief", "watch", digestIn (init closed.out)]

            (last closed.out, took) `shouldBe` ("watch: time", 6600)
            (kinds back.out, digestIn back.out) `shouldBe` (["approved", "snapshot"], seen)

        it "reads the runs again once one moved" $ \world -> do
            _ <- handedOver world
            run <- otherRun world
            seen <- digestNow world

            ended <-
                timed
                    world
                    (inWorld world (takenOverAsleep run (Shell.main ["chief", "watch", seen])))

            ended `shouldBe` (ExitSuccess, 75)

        it "prints nothing for an answer that chief itself gave" $ \world -> do
            _ <- chiefOf world
            (_, qid) <- inOtherRun world (askedHere world)
            asked <- digestNow world
            _ <- succeeded =<< state world ["answer", qid <> " 3", "--said", "3"]

            (answered, took) <- timed world (state world ["chief", "watch", asked])

            (kinds answered.out, took) `shouldBe` (["snapshot", "watch: time"], 6600)

        it
            "prints nothing for a change that is gone 15 s later, and ends after 110 minutes"
            $ \world -> do
                _ <- handedOver world
                let elsewhere = onPull (BasedOn (Branch "epic/x"))
                change world elsewhere
                seen <- digestNow world
                plan world [(90, onPull (UpForMerge approvable)), (130, elsewhere)]

                (watched, took) <- timed world (state world ["chief", "watch", seen])

                (watched.code, watched.out, took)
                    `shouldBe` (0, ["snapshot\t" <> seen, "watch: time"], 6600)

        it "reads the runs once while the store stands still" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan world [(90, onOpen (\o -> o {opinions = []}))]

            (_, took) <-
                timed world (inWorld world (slowRoots (Shell.main ["chief", "watch", seen])))

            -- 135 for the change to settle, and one read of the runs, which lists the roots twice.
            took `shouldBe` 137

    describe "a read that fails" $ do
        it "is tried again after 1, 2, 4 and 5 minutes, and the fifth in a row ends it" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan world [(0, \hub -> hub {down = Just "HTTP 502"})]

            (watched, took) <- timed world (state world ["chief", "watch", seen])

            readAt <- (.github.reads) <$> readIORef world
            (watched.code, watched.err, took)
                `shouldBe` (1, ["o/r: HTTP 502", "snapshot\t" <> seen, "watch: error"], 720)
            -- The newest first, back to the read that gave the digest.
            zipWith diffUTCTime readAt (drop 1 readAt) `shouldBe` [300, 240, 120, 60, 0]

        it "ends it at once when the store fails, with the digest for the next" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world

            (watched, took) <-
                timed
                    world
                    (ranProgram world (brokenStore (Shell.main ["chief", "watch", seen])))

            (watched.code, drop 1 (dropWhile (/= "snapshot\t" <> seen) watched.err), took)
                `shouldBe` (1, ["watch: error"], 0)

        it "waits for the reset when the rate limit is spent" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            now' <- (.clock) <$> readIORef world
            let limited' left hub = hub {limit = RateLimit left (addUTCTime 3000 now')}
            plan
                world
                [ (0, \hub -> limited' 0 hub {down = Just "API rate limit exceeded"})
                ,
                    ( 3000
                    , \hub -> onOpen (\o -> o {opinions = []}) (limited' 5000 hub {down = Nothing})
                    )
                ]

            (watched, took) <- timed world (state world ["chief", "watch", seen])

            (watched.code, kinds watched.out, took)
                `shouldBe` (0, ["ready", "snapshot"], 3015)

    describe "a session that is not chief" $ do
        it "is told so, with the reason" $ \world -> do
            sessionExported world

            watched <- state world ["chief", "watch"]

            (watched.code, last watched.err) `shouldBe` (2, "watch: not chief")

        it "is one whose run another session took over while it watched" $ \world -> do
            run <- maybe (fail "no run id") pure . parseRunId =<< handedOver world
            seen <- digestNow world

            ended <-
                timed
                    world
                    (inWorld world (takenOverAsleep run (Shell.main ["chief", "watch", seen])))

            ended `shouldBe` (ExitFailure 2, 60)

    it "refuses a digest that is none" $ \world -> do
        refused <- refusal world "" ["chief", "watch", "nope"]
        fst refused
            `shouldBe` "state chief: digest nope - a digest is the last cell of a `snapshot` line: 8 hex digits per line seen, or `none`"

-- | What the calls give, and how long they took on the world's clock.
timed :: IORef World -> IO a -> IO (a, NominalDiffTime)
timed world calls = do
    before' <- (.clock) <$> readIORef world
    done <- calls
    after' <- (.clock) <$> readIORef world
    pure (done, diffUTCTime after' before')

-- | Each list of the root runs takes a second.
slowRoots :: (Clock :> es, Log :> es) => Eff es a -> Eff es a
slowRoots = interpose $ \env -> \case
    Roots -> sleep 1 *> passthrough env Roots
    other -> passthrough env other

-- | The disk fails each list of the root runs.
brokenStore :: (Log :> es) => Eff es a -> Eff es a
brokenStore = interpose $ \env -> \case
    Roots -> throwIO (userError "disk I/O error")
    other -> passthrough env other

-- | Session @s3@ takes the run over in each sleep.
takenOverAsleep :: (Clock :> es, Log :> es) => RunId -> Eff es a -> Eff es a
takenOverAsleep run = interpose $ \env -> \case
    Sleep wait -> takenOver "s3" run *> passthrough env (Sleep wait)
    other -> passthrough env other
