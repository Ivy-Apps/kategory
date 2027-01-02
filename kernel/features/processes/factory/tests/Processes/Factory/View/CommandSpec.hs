module Processes.Factory.View.CommandSpec (spec) where

import Data.Foldable (for_)
import Processes.Factory.Api
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "the arguments of kategory-factory" $ do
    it "are a command and its folders"
        $ for_
            [ (["start"], AskStart [])
            , (["start", "a", "../b"], AskStart ["a", "../b"])
            , (["stop", "a"], AskStop ["a"])
            , (["restart", "a"], AskRestart SpareNobody ["a"])
            , (["restart", "--spare-admin"], AskRestart SpareAdmin [])
            , (["status"], AskStatus)
            , (["add", "git@host:a/b"], AskAdd "git@host:a/b")
            , (["update"], AskUpdate)
            ]
        $ \(typed, asks) -> readAsks typed `shouldBe` Just asks

    it "are refused when one is unknown, rather than taken for a folder"
        $ for_
            [ []
            , ["open"]
            , ["start", "--all"]
            , ["stop", "-a"]
            , ["start", ""]
            , ["status", "a"]
            , ["add"]
            , ["add", "a", "b"]
            , ["add", "--depth=1"]
            , ["update", "a"]
            ]
        $ \typed ->
            readAsks typed `shouldBe` Nothing
