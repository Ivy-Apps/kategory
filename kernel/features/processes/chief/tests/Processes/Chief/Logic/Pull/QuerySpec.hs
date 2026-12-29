-- | The query for a repository's PRs.
module Processes.Chief.Logic.Pull.QuerySpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text qualified as Text
import Processes.Chief.Logic.Pull.Query
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Stored.StepArtifact (Repo (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Processes.Chief.Logic.Pull.Query" $ do
    describe "the query" $ do
        it "asks for each PR by its number, 20 at most in one request" $ do
            let queries = pullsQueries (Repo "acme" "api") (1 :| [2 .. 120])
            fmap (length . (.numbers)) queries `shouldBe` 20 :| [20, 20, 20, 20, 20]
            foldMap (NonEmpty.toList . (.numbers)) queries `shouldBe` [1 .. 120]
            for_ queries $ \query ->
                Text.count ": pullRequest(number: " query.request.document
                    `shouldBe` length query.numbers
        it "names the repository in variables" $
            (NonEmpty.head (pullsQueries (Repo "acme" "api") (7 :| []))).request.variables
                `shouldBe` [("owner", StringVariable "acme"), ("name", StringVariable "api")]
