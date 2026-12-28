-- | Opening a store on the real disk: who may enter the folder it is created in.
module Engine.Store.Effects.Impl.ConnectionSpec (spec) where

import Run.Testlib.Store.Fixtures (opened, shippedProjections)
import Shared.Testlib.Files (modeOf)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldReturn)

spec :: Spec
spec = describe "Engine.Store.Effects.Impl.Connection" $
    it "creates a new store's folder and its missing parents for the user only" $
        withSystemTempDirectory "state-store" $ \dir -> do
            let root = dir </> "home"

            opened (root </> "state") shippedProjections (const (pure ()))

            traverse modeOf [root, root </> "state"] `shouldReturn` [0o700, 0o700]
