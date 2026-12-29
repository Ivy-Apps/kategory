module Processes.Chief.View.CloseIssueSpec (spec) where

import Data.Aeson (Key, Value (Null), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Text (Text)
import Processes.Chief.Logic.CloseIssue (
    CloseReply (..),
    Issue (..),
    IssueRef (..),
    Standing (..),
    Unusable (..),
 )
import Processes.Chief.View.CloseIssue
import Shared.Stored.StepArtifact (Repo (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "closing an issue" $ do
    describe "GitHub's reply for the issue" $ do
        it "gives an open issue the account may close" $
            standing (replyWith False (issueJson "OPEN" True "A/B"))
                `shouldBe` Right CanClose
        it "gives an open issue the account may not close" $
            standing (replyWith False (issueJson "OPEN" False "a/b"))
                `shouldBe` Right NoRightToClose
        it "gives an open issue of an archived repository" $
            standing (replyWith True (issueJson "OPEN" True "a/b"))
                `shouldBe` Right InArchivedRepo
        it "gives a closed issue as closed, whatever the rights" $
            standing (replyWith True (issueJson "CLOSED" False "a/b"))
                `shouldBe` Right IsClosed
        it "refuses an issue that moved to another repository" $
            standing (replyWith False (issueJson "OPEN" True "a/c"))
                `shouldBe` Left (MovedTo (Repo "a" "c"))
        it "refuses a pull request" $
            standing (replyWith False (object ["__typename" .= ("PullRequest" :: Text)]))
                `shouldBe` Left IsPullRequest
        it "refuses a missing number" $
            standing (failed "NOT_FOUND" (repository False Null))
                `shouldBe` Left NoSuchNumber
        it "refuses a missing repository" $
            standing (failed "NOT_FOUND" Null) `shouldBe` Left NoSuchRepo
        it "does not take another error for a missing issue" $
            standing (failed "FORBIDDEN" (repository False Null))
                `shouldBe` Left (Unread "GitHub's words")

    describe "GitHub's reply to the close" $ do
        it "closed it only when the issue shows as closed" $
            [ parseCloseReply (closeReply (object ["issue" .= object ["state" .= state]]))
            | state <- ["CLOSED", "OPEN" :: Text]
            ]
                `shouldBe` [Closed, NotClosed "GitHub left it OPEN"]
        it "tells GitHub's words when it refused" $
            parseCloseReply
                (object [answered "closeIssue" Null, "errors" .= [errorOf "FORBIDDEN"]])
                `shouldBe` NotClosed "GitHub's words"

standing :: Value -> Either Unusable Standing
standing = fmap (.standing) . parseIssue (IssueRef (Repo "a" "b") 12)

replyWith :: Bool -> Value -> Value
replyWith archived issue = object [answered "repository" (repository archived issue)]

repository :: Bool -> Value -> Value
repository archived issue = object ["isArchived" .= archived, "issueOrPullRequest" .= issue]

failed :: Text -> Value -> Value
failed kind repo = object [answered "repository" repo, "errors" .= [errorOf kind]]

errorOf :: Text -> Value
errorOf kind = object ["type" .= kind, "message" .= ("GitHub's words" :: Text)]

issueJson :: Text -> Bool -> Text -> Value
issueJson state canClose home =
    object
        [ "__typename" .= ("Issue" :: Text)
        , "id" .= ("I_1" :: Text)
        , "state" .= state
        , "viewerCanClose" .= canClose
        , "repository" .= object ["nameWithOwner" .= home]
        ]

closeReply :: Value -> Value
closeReply closed = object [answered "closeIssue" closed]

-- | The data of a reply, all of it this one field.
answered :: Key -> Value -> Pair
answered field value = "data" .= object [field .= value]
