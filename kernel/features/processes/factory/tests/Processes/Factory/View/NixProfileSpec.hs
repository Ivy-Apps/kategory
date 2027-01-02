module Processes.Factory.View.NixProfileSpec (spec) where

import Data.Map.Strict qualified as Map
import Processes.Factory.Api
import Shared.Testlib.Spelled (absolutePath)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the list of a Nix profile" $ do
    it "names each entry from a flake and its store paths" $
        readProfile
            "{\"elements\":{\"kategory\":{\"active\":true,\"attrPath\":\"packages.aarch64-darwin.default\",\"originalUrl\":\"github:Ivy-Apps/kategory\",\"outputs\":null,\"priority\":5,\"storePaths\":[\"/nix/store/a\"],\"url\":\"github:Ivy-Apps/kategory/abc\"},\"own\":{\"active\":true,\"originalUrl\":\"path:/own\",\"priority\":5,\"storePaths\":[\"/nix/store/b\",\"/nix/store/c\"]}},\"version\":3}"
            `shouldBe` Just
                ( Map.fromList
                    [ (EntryName "kategory", [absolutePath "/nix/store/a"])
                    , (EntryName "own", map absolutePath ["/nix/store/b", "/nix/store/c"])
                    ]
                )

    it "leaves out an entry from no flake, as Nix cannot upgrade it" $
        readProfile
            "{\"elements\":{\"home-manager-path\":{\"active\":true,\"priority\":5,\"storePaths\":[\"/nix/store/a\"]}},\"version\":3}"
            `shouldBe` Just mempty

    it "may be empty" $
        readProfile "{\"elements\":{},\"version\":3}" `shouldBe` Just mempty

    it "is refused from a Nix that gives its entries no names" $
        readProfile "{\"elements\":[{\"storePaths\":[\"/nix/store/a\"]}],\"version\":2}"
            `shouldBe` Nothing
