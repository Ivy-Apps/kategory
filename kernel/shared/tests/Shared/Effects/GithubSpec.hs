module Shared.Effects.GithubSpec (spec) where

import Data.Text (Text)
import Effectful (runPureEff)
import Effectful.State.Static.Local (evalState)
import Shared.Effects.Github (prView)
import Shared.Github.PrView (PrRef (..), PrView (..))
import Shared.Stored.StepArtifact (Url (..))
import Shared.Testlib.Doubles.Github (noTracker, runGhScripted)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Shared.Testlib.Doubles.Github" $ do
    it "gives a read by URL the PR of that URL" $
        readAt (pull "1") printed `shouldBe` printed

    it "finds no PR at another URL" $
        readAt (pull "2") printed
            `shouldBe` PrViewFailed
                "GraphQL: Could not resolve to a PullRequest with the number of 2. (repository.pullRequest)\n"

    it "gives any read by URL the failure of a view that names no PR" $
        readAt (pull "2") (PrViewTimedOut 10) `shouldBe` PrViewTimedOut 10
  where
    readAt url view =
        runPureEff . evalState noTracker . runGhScripted Nothing view (\_ _ -> Nothing) $
            prView (PrAt url)
    printed = PrViewPrinted "{\"url\": \"https://github.com/o/r/pull/1\"}"

pull :: Text -> Url
pull number = Url ("https://github.com/o/r/pull/" <> number)
