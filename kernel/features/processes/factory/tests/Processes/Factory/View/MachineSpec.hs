module Processes.Factory.View.MachineSpec (spec) where

import Data.Foldable (for_)
import Data.Text qualified as Text
import Processes.Factory.Api
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "what the system says of this computer" $ do
    it "is the free disk space, whatever the disk is called"
        $ for_
            [
                ( "Filesystem 1024-blocks Used Available Capacity  Mounted on\n/dev/disk3s5 971350180 683274952 264123456    73%    /System/Volumes/Data\n"
                , "270 GB"
                )
            ,
                ( "Filesystem 1024-blocks Used Available Capacity  Mounted on\nmap auto_home 100 90 0 100% /My Disk\n"
                , "0 GB"
                )
            , ("", "unknown")
            , ("Filesystem\n/dev/disk3s5 what\n", "unknown")
            ]
        $ \(answer, said) -> Text.drop 22 (freeText answer) `shouldBe` said

    it "is whether it runs on its battery"
        $ for_
            [ ("Now drawing from 'Battery Power'\n -InternalBattery-0\t96%\n", True)
            , ("Now drawing from 'AC Power'\n -InternalBattery-0\t96%\n", False)
            , ("", False)
            ]
        $ \(answer, battery) -> onBattery answer `shouldBe` battery

    it "is whether macOS updates itself" $
        for_ [("1\n", True), ("0\n", False), ("", False)] $
            \(answer, itself) -> updatesItself answer `shouldBe` itself
