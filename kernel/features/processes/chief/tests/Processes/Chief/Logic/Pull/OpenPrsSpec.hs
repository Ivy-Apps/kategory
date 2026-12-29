-- | The query for the open PRs of many repositories.
module Processes.Chief.Logic.Pull.OpenPrsSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Processes.Chief.Logic.Pull.OpenPrs
import Processes.Chief.Testlib.PullGen (api, web)
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Processes.Chief.Logic.Pull.OpenPrs" $ do
    describe "the query" $ do
        it "asks for all repositories in one request, each named in variables" $ do
            let query = openPrsQuery (api :| [web])
            Text.count ": repository(" query.document `shouldBe` 2
            map snd query.variables
                `shouldBe` map StringVariable ["acme", "api", "acme", "web"]
        it "declares and uses each variable it sends" $ do
            let query = openPrsQuery (api :| [web])
            [Text.count ("$" <> name) query.document | (name, _) <- query.variables]
                `shouldBe` [2, 2, 2, 2]
