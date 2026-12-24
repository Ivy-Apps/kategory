-- | @state chief watch@ over the doubles: what ends it, when, and how.
module State.Cli.Shell.WatchSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, addUTCTime, diffUTCTime)
import Doubles.GitHubPulls (GitHub (..))
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effects.Clock (Clock (..), sleep)
import Effects.Gh (RateLimit (..))
import Effects.Log (Log (Roots))
import Effects.Sessions (SessionState (..))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.World
import State.Protocol.Pull
import State.Protocol.PullGen (approvable, approver, at, check, pull)
import State.Run.Event (Branch (..), RunId, SessionId (..), parseRunId)
import System.Exit (ExitCode (..))
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state chief watch over the doubles" $ before newWorld $ do
    describe "with no digest" $ do
        it "prints at once each PR handed over, its state and the digest" $ \world -> do
            _ <- handedOver world

            watched <- state world ["chief", "watch"]

            (watched.code, kinds watched.out) `shouldBe` (0, ["approved", "snapshot"])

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
            modifyIORef' world $ \w ->
                w {github = onPull (BasedOn (Branch "epic/x")) w.github}

            watched <- state world ["chief", "watch"]

            kinds watched.out `shouldBe` ["snapshot"]

    describe "with the digest it has seen" $ do
        for_
            [ ("a merge", "merged", onPull (MergedAt (addUTCTime (366 * 86400) (at 0))))
            , ("a conflict", "conflicting", onOpen (\o -> o {mergeability = Conflicted}))
            , ("a red check", "red", onOpen (\o -> o {checks = [check "ci-ok" Failed]}))
            , ("a dismissed approval", "ready", onOpen (\o -> o {opinions = []}))
            ,
                ( "words of the approver"
                , "commented"
                , onOpen (\o -> o {said = [Said (Just approver) (at 200) Nothing ["Why?"]]})
                )
            ]
            $ \(name, kind, change) ->
                it ("prints " <> name <> " once a second read finds it too") $ \world -> do
                    _ <- handedOver world
                    seen <- digestNow world
                    plan world [(90, change)]

                    (watched, took) <- timed world (state world ["chief", "watch", seen])

                    (watched.code, kinds watched.out, took) `shouldBe` (0, [kind, "snapshot"], 135)

        it "prints nothing for a change that is gone 15 s later, and ends after 110 minutes" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan
                world
                [ (90, onOpen (\o -> o {checks = [check "ci-ok" Failed]}))
                , (130, onOpen (const approvable))
                ]

            (watched, took) <- timed world (state world ["chief", "watch", seen])

            (watched.code, watched.out, took) `shouldBe` (0, ["watch: time"], 6600)

        it "reads the runs once while the store stands still" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan world [(90, onOpen (\o -> o {opinions = []}))]

            (_, took) <-
                timed world (inWorld world (slowRoots (Shell.main ["chief", "watch", seen])))

            took `shouldBe` 136

    describe "a read that fails" $ do
        it "is tried again after 1, 2, 4 and 5 minutes, and the fifth in a row ends it" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            plan world [(0, \hub -> hub {down = Just "HTTP 502"})]

            (watched, took) <- timed world (state world ["chief", "watch", seen])

            (watched.code, watched.err, took)
                `shouldBe` (1, ["o/r: HTTP 502", "watch: error"], 60 + 120 + 240 + 300)

        it "waits for the reset when the rate limit is spent" $ \world -> do
            _ <- handedOver world
            seen <- digestNow world
            now' <- (.clock) <$> readIORef world
            let limited' left hub = hub {limit = RateLimit left (addUTCTime 3000 now')}
            plan
                world
                [ (0, \hub -> limited' 0 hub {down = Just "API rate limit exceeded"})
                , (3000, \hub -> onOpen (\o -> o {opinions = []}) (limited' 5000 hub {down = Nothing}))
                ]

            (watched, took) <- timed world (state world ["chief", "watch", seen])

            (watched.code, kinds watched.out, took) `shouldBe` (0, ["ready", "snapshot"], 3015)

    describe "a session that is not chief" $ do
        it "is told so, with the reason" $ \world -> do
            sessionExported world

            watched <- state world ["chief", "watch"]

            (watched.code, last watched.err) `shouldBe` (2, "watch: not chief")

        it "is one whose run another session took over while it watched" $ \world -> do
            run <- maybe (fail "no run id") pure . parseRunId =<< handedOver world
            seen <- digestNow world

            code <- inWorld world (takenOverAsleep run (Shell.main ["chief", "watch", seen]))

            code `shouldBe` ExitFailure 2

    it "refuses a digest that is none" $ \world -> do
        refused <- refusal world "" ["chief", "watch", "nope"]
        fst refused
            `shouldBe` "state chief: digest nope - a digest is the 16 hex digits of a snapshot's last line"

-- | A fleet run session @s1@ leads, and a run of session @s2@, idle, that handed over an approved PR.
handedOver :: IORef World -> IO Text
handedOver world = do
    sessionExported world
    chief <- startedIn world ["--flow", "fleet"]
    takenOverBy world "s1" Null chief
    inOtherRun world $ do
        _ <- succeeded =<< state world ["record", "fuel.set", "max"]
        _ <- succeeded =<< state world ["override", "ready", "to", "hand", "over"]
        _ <- succeeded =<< state world ["record", "ready.done", prUrl]
        takenOverBy world "s2" Null =<< runOf world
    exported world "STATE_APPROVER_FILE" approverFile
    putFile world approverFile "ana\n"
    modifyIORef' world $ \w ->
        w
            { sessions = [(SessionId "s2", Idle)]
            , github = w.github {pulls = Map.singleton 1 (pull (UpForMerge approvable))}
            }
    pure chief

approverFile :: FilePath
approverFile = "/etc/approver"

kinds :: [Text] -> [Text]
kinds = map (Text.takeWhile (/= '\t'))

-- | The digest of what a watch prints now.
digestNow :: IORef World -> IO Text
digestNow world = do
    out <- succeeded =<< state world ["chief", "watch"]
    pure (Text.takeWhileEnd (/= '\t') (Text.concat (take 1 (reverse out))))

-- | GitHub changes so, this long from now.
plan :: IORef World -> [(NominalDiffTime, GitHub -> GitHub)] -> IO ()
plan world changes = modifyIORef' world $ \w ->
    w {github = w.github {planned = [(addUTCTime after w.clock, change) | (after, change) <- changes]}}

-- | The one PR at another stage.
onPull :: Stage -> GitHub -> GitHub
onPull stage hub = hub {pulls = Map.map (\pr -> pr {stage}) hub.pulls}

-- | The one PR open, with these facts of 'approvable' changed.
onOpen :: (OpenFacts -> OpenFacts) -> GitHub -> GitHub
onOpen change = onPull (UpForMerge (change approvable))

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

-- | Session @s3@ takes the run over in each sleep.
takenOverAsleep :: (Clock :> es, Log :> es) => RunId -> Eff es a -> Eff es a
takenOverAsleep run = interpose $ \env -> \case
    Sleep wait -> takenOver "s3" run *> passthrough env (Sleep wait)
    other -> passthrough env other
