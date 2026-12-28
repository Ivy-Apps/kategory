-- | @state record title@ over the test doubles.
module App.Shell.TitleSpec (spec) where

import App.Testlib.World
import Data.Foldable (for_)
import Engine.Run.Stored.Event (EngineEvent (Titled))
import Run.Event (Envelope (..), Event (OfEngine))
import Shared.Testlib.Spelled (oneLine)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "the run's title over the doubles" $ before newWorld $ do
    for_ [("a live run", []), ("a finished run", balancedPath)] $ \(name, acts) ->
        it ("logs it on " <> name) $ \world -> do
            _ <- driveOut world acts
            _ <- called world ["record", "title", "Add the title event"]
            events <- map (.event) <$> logged world
            take 1 (reverse events)
                `shouldBe` [OfEngine (Titled (oneLine "Add the title event"))]

    it "logs nothing for a refused title" $ \world -> do
        _ <- startedRun world
        ran <- loggingNothing world $ state world ["record", "title", "Add\nit"]
        ran.code `shouldBe` 2
