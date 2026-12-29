-- | What chief reads in GitHub's reply about a PR of the session it archives.
module Processes.Chief.View.ChiefArchiveSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Logic.ChiefArchive (PrState (..))
import Processes.Chief.View.ChiefArchive
import Shared.Stored.StepArtifact (Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "Processes.Chief.View.ChiefArchive" $ do
    describe "parsePrState" $ do
        it "reads each state, a merged PR with its head" $
            map
                (parsePrState . pullRequest)
                [ ["state" .= String "OPEN", "headRefOid" .= commit]
                , ["state" .= String "CLOSED", "headRefOid" .= commit]
                , ["state" .= String "MERGED", "headRefOid" .= commit]
                ]
                `shouldBe` [PrOpen, PrClosed, PrMergedAt (Sha commit)]

        it "knows no state from a reply that shows none"
            $ for_
                [ Null
                , object ["data" .= object ["repository" .= Null]]
                , object ["data" .= object ["repository" .= object ["pullRequest" .= Null]]]
                , pullRequest ["state" .= String "QUEUED", "headRefOid" .= commit]
                , pullRequest ["state" .= String "MERGED"]
                , pullRequest ["state" .= String "MERGED", "headRefOid" .= String "main"]
                ]
            $ \reply ->
                parsePrState reply `shouldSatisfy` \case
                    PrUnknown why -> "its reply shows no PR: " `Text.isPrefixOf` why
                    _ -> False

-- | A commit as GitHub writes it, in full.
commit :: Text
commit = Text.replicate 40 "a"

-- | GitHub's reply to 'prStateQuery' with these fields of the PR.
pullRequest :: [Pair] -> Value
pullRequest fields =
    object
        ["data" .= object ["repository" .= object ["pullRequest" .= object fields]]]
