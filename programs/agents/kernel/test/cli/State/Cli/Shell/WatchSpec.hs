-- | @state chief watch@ over the doubles: what ends it, when, and how.
module State.Cli.Shell.WatchSpec (spec) where

import Control.Monad (replicateM)
import Data.IORef (IORef, readIORef)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, diffUTCTime)
import Doubles.GitHubPulls (GitHub (..))
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpose, passthrough)
import Effectful.Exception (throwIO)
import Effects.Log (Log (Roots))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "state chief watch over the doubles" $ before newWorld $ do
    it
        "prints an open question at once, whole, with its item, though GitHub is down"
        $ \world -> do
            _ <- chiefOf world
            (_, qid) <- inOtherRun world (askedHere world)
            change world (\hub -> hub {down = Just "HTTP 502"})

            (watched, took) <- timed world (state world ["chief", "watch"])

            (watched.code, took) `shouldBe` (0, 0)
            take 1 watched.out
                `shouldBe` [ "an agent asks a question: answer it if it is small and you have proof, else show the user"
                           ]
            filter (qid `Text.isInfixOf`) watched.out `shouldSatisfy` (not . null)

    it
        "prints the same bytes again until chief acts, and from the third time sends it to the user"
        $ \world -> do
            _ <- chiefOf world
            _ <- inOtherRun world (askedHere world)

            prints <- replicateM 3 ((.out) <$> state world ["chief", "watch"])

            case prints of
                [first', second, third] -> do
                    second `shouldBe` first'
                    take 1 third `shouldBe` ["an agent asks a question: show the user"]
                _ -> fail "not three prints"

    it "counts what GitHub tells once a second read, a minute later, tells it too" $ \world -> do
        _ <- handedOver world

        (watched, took) <- timed world (state world ["chief", "watch"])

        (watched.code, filter ("a PR" `Text.isPrefixOf`) watched.out)
            `shouldBe` (0, ["a PR is approved: merge it: chief merge " <> prUrl])
        took `shouldSatisfy` (\t -> t >= 60 && t <= 130)

    it "asks GitHub at most once a minute, and keeps what it told while it fails" $ \world -> do
        _ <- handedOver world
        plan
            world
            [(5, \hub -> hub {down = Just "HTTP 502"}), (300, \hub -> hub {down = Nothing})]

        (watched, _) <- timed world (state world ["chief", "watch"])

        readAt <- (.github.reads) <$> readIORef world
        watched.code `shouldBe` 0
        zipWith diffUTCTime readAt (drop 1 readAt) `shouldSatisfy` all (>= 60)

    it "ends with exit 1 when the store fails" $ \world -> do
        _ <- handedOver world

        watched <- ranProgram world (brokenStore (Shell.main ["chief", "watch"]))

        (watched.code, last watched.err) `shouldBe` (1, "watch: error")

    it "tells a session that is not chief so" $ \world -> do
        sessionExported world

        watched <- state world ["chief", "watch"]

        (watched.code, last watched.err) `shouldBe` (2, "watch: not chief")

    it "refuses an old digest, naming the new form" $ \world -> do
        refused <- refusal world "" ["chief", "watch", "94669a5bf6b95d8b"]
        fst refused
            `shouldSatisfy` ("a watch takes no digest any more" `Text.isInfixOf`)

-- | What the calls give, and how long they took on the world's clock.
timed :: IORef World -> IO a -> IO (a, NominalDiffTime)
timed world calls = do
    before' <- (.clock) <$> readIORef world
    done <- calls
    after' <- (.clock) <$> readIORef world
    pure (done, diffUTCTime after' before')

-- | The disk fails each list of the root runs.
brokenStore :: (Log :> es) => Eff es a -> Eff es a
brokenStore = interpose $ \env -> \case
    Roots -> throwIO (userError "disk I/O error")
    other -> passthrough env other
