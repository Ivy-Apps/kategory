module Shared.Effects.Impl.PrivateDirectorySpec (spec) where

import Control.Exception (try)
import Data.Foldable (for_)
import Shared.Effects.Impl.PrivateDirectory (createPrivateDirectory)
import Shared.Testlib.Concurrently (allAtOnce)
import Shared.Testlib.Files (modeOf)
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.IO.Error (isAlreadyExistsError)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import Test.Hspec (Spec, around, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = describe "Shared.Effects.Impl.PrivateDirectory" $
    around (withSystemTempDirectory "state-private") $ do
        it "creates a directory and its missing parents for the user only" $ \dir -> do
            let parent = dir </> "a"
                deep = parent </> "b"

            createPrivateDirectory deep

            traverse modeOf [parent, deep] `shouldReturn` [0o700, 0o700]

        it "leaves the mode of one already there" $ \dir -> do
            let shared = dir </> "shared"
            createDirectory shared
            setFileMode shared 0o755

            createPrivateDirectory shared

            modeOf shared `shouldReturn` 0o755

        it "throws where a file holds the path" $ \dir -> do
            let file = dir </> "file"
            writeFile file "x"

            made <- try (createPrivateDirectory file)

            either isAlreadyExistsError (const False) made `shouldBe` True

        -- Many rounds, as one race may end without two creators meeting.
        it "succeeds for every creator of the same one at once" $ \dir ->
            for_ [1 .. 50 :: Int] $ \n -> do
                let deep = dir </> show n </> "a" </> "b"
                _ <- allAtOnce (replicate 16 (createPrivateDirectory deep))
                modeOf deep `shouldReturn` 0o700
