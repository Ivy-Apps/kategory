-- | A real store, copied and cut.
module StoreSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Traversable (for)
import Database.SQLite.Simple (execute_, withConnection)
import Harness (aCase, makeStore, ran, withFixture)
import SameKernel.Command (Command (..))
import SameKernel.Fixture (Fixture)
import SameKernel.Hook (Place (..), hooks)
import SameKernel.Moment (Event (..), Moment (..), momentEvent, moments)
import SameKernel.Sandbox
import SameKernel.Store
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, around, describe, it, shouldBe)

spec :: Spec
spec = describe "a store of the real state" . around withFixture $ do
    it "is folded anew from its log, whatever its tables held" $ \fixture ->
        withRefolded fixture $ \real whole -> do
            before <- tableStreams pure real
            after <- tableStreams pure whole

            Map.keys after `shouldBe` Map.keys before
            (after == before) `shouldBe` True

    it "lets the command of an event write it again" $ \fixture ->
        withRefolded fixture $ \_ whole -> do
            events <- loggedEvents whole
            let chosen = moments (== "fuel.set") events
                written = [event | JustBefore event <- chosen]
                file = whole <> ".cut"

            started <- traverse (startAt (ran fixture) whole file) (drop 1 chosen)
            again <- case started of
                [Right at] ->
                    ran
                        fixture
                        (aCase recordFuel)
                            { start = StoreFile at.stored
                            , clock = at.clock
                            }
                        (loggedEvents . storeIn . (.home))
                _ -> fail "expected one cut"

            length written `shouldBe` 1
            fmap (map (.kind)) again `shouldBe` Right (map (.kind) events)
            fmap (map (.position)) again
                `shouldBe` Right (map (.position) events)

    it "has a moment whose every hook the kernel takes" $ \fixture ->
        withRefolded fixture $ \_ whole -> do
            chosen <- moments (const False) <$> loggedEvents whole
            started <- traverse (startAt (ran fixture) whole (whole <> ".cut")) chosen
            (at, run) <- case (started, chosen) of
                ([Right at], [moment]) -> pure (at, (momentEvent moment).run)
                _ -> fail "expected one run"
            let place =
                    Place
                        { session = at.stored.session
                        , worktree = at.stored.worktree
                        , clock = at.clock
                        }
                told = hooks place run "implementer" "READY x"

            exits <- for told $ \(name, command) ->
                (name,)
                    <$> ran
                        fixture
                        (aCase command.argv)
                            { start = StoreFile at.stored
                            , clock = at.clock
                            , stdin = command.stdin
                            }
                        (pure . (.exit))

            exits `shouldBe` [(name, Right 0) | (name, _) <- told]

-- | Hands on a store with one run, and its copy as the kernel refolded it.
withRefolded :: Fixture -> (FilePath -> FilePath -> IO ()) -> IO ()
withRefolded fixture use = withSystemTempDirectory "store" $ \work -> do
    let real = work </> "real.db"
        whole = work </> "whole.db"
    makeStore fixture "g" real
    copyStore real whole
    -- A kernel that folds nothing would leave this.
    withConnection whole (`execute_` "update run_states set step = 'wrong'")
    refold <- refoldCase "refold" whole
    refolded <- ran fixture refold $ \left -> left.exit <$ keepStore left whole
    refolded `shouldBe` Right 0
    use real whole

recordFuel :: NonEmpty String
recordFuel = "state" :| ["record", "fuel.set", "Low"]
