-- | A pull request as gh prints it, which "App.Next" reads back.
module App.Testlib.PrintedPr (printedPr) where

import App.Next (PullRequest (..))
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Facts.Delivery.Api (Readiness (..))
import Shared.Github.PrView (PrView (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    Url (..),
    shaText,
 )

-- | What @gh pr view --json url,baseRefName,baseRefOid,headRefName,isDraft,state@ prints for this PR.
printedPr :: PullRequest -> PrView
printedPr pr =
    PrViewPrinted . decodeUtf8 . LBS.toStrict . encode $
        object
            [ "url" .= url
            , "baseRefName" .= base
            , "baseRefOid" .= shaText pr.baseOid
            , "headRefName" .= branch
            , "isDraft" .= (pr.readiness == IsDraft)
            , "state" .= prState
            ]
  where
    Url url = pr.draft.url
    Branch base = pr.draft.base
    Branch branch = pr.draft.branch
    prState :: Text
    prState = case pr.readiness of
        IsDraft -> "OPEN"
        IsReady -> "OPEN"
        IsMerged -> "MERGED"
        IsClosed -> "CLOSED"
