-- | Opening a store on the real disk: who may enter the folder it is created in.
module Engine.Store.Effects.Impl.ConnectionSpec (spec) where

import Engine.Store.Effects.Impl.Connection (
    Durability (Unsynced),
    OnStale (Refresh),
    patience,
    withStore,
 )
import Engine.Store.Projection (Projections (..))
import Shared.Testlib.Files (modeOf)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = describe "Engine.Store.Effects.Impl.Connection" $
    it "creates a new store's folder and its missing parents for the user only" $
        withSystemTempDirectory "state-store" $ \dir -> do
            let root = dir </> "home"
                store = root </> "state"

            made <-
                withStore patience Refresh Unsynced (store </> "kernel-v2.db") noProjections $
                    const (pure ())

            made `shouldBe` Right ()
            traverse modeOf [root, store] `shouldReturn` [0o700, 0o700]
  where
    noProjections = Projections {projections = [], views = [], refold = const [], kept = []}
