-- | A real store, copied and cut.
module StoreSpec (spec) where

import Data.Either (isRight)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Harness (aCase, ran, withFixture)
import SameKernel.Fixture (Fixture)
import SameKernel.Moment (Event (..), Moment (..), moments)
import SameKernel.Sandbox
import SameKernel.Store
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, around, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "a store of the real state" . around withFixture $ do
    it "refolds to the tables it had" $ \fixture ->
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

-- | Hands on a store with one run, and its copy as the kernel refolded it.
withRefolded :: Fixture -> (FilePath -> FilePath -> IO ()) -> IO ()
withRefolded fixture use = withSystemTempDirectory "store" $ \work -> do
    let real = work </> "real.db"
        whole = work </> "whole.db"
        script = "state init --notes /tmp/notes --goal g && state record fuel.set Low"
    made <- ran fixture (aCase ("sh" :| ["-c", script])) (`keepStore` real)
    made `shouldSatisfy` isRight
    copyStore real whole
    refold <- refoldCase "refold" whole
    refolded <- ran fixture refold $ \left -> left.exit <$ keepStore left whole
    refolded `shouldBe` Right 0
    use real whole

recordFuel :: NonEmpty String
recordFuel = "state" :| ["record", "fuel.set", "Low"]
