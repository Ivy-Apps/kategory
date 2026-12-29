module Processes.RoadmapStart.View.GithubSpec (spec) where

import Data.Aeson (Value, decodeStrict, object, (.=))
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Maybe (fromJust)
import Facts.Roadmap.Api (Item (..))
import Facts.Roadmap.Testlib.Fixtures (itemId, itemOf, otherSha, sha)
import Processes.RoadmapStart.Api
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Github.PullRequest (PrState (..))
import Shared.Github.Rest (ApiPath (..), RestResponse (..), headers)
import Shared.Stored.MergedTree (TreeId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Repo (..),
    Url (..),
 )
import Shared.Testlib.Spelled (httpStatus, text)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
    describe "reading an item's branch" $ do
        it "asks for the ref by its full name and the pull requests by the short one" $
            (shownQuery (Repo "acme" "widgets") branch).variables
                `shouldBe` [ ("owner", StringVariable "acme")
                           , ("name", StringVariable "widgets")
                           , ("ref", StringVariable "refs/heads/roadmap-fixes")
                           , ("branch", StringVariable "roadmap-fixes")
                           ]

        it "gives the default branch, the branch's commit and its pull requests" $
            parseShown (reply (Just tipJson) [pullJson])
                `shouldBe` Right
                    shown
                        { tip = Just (BranchTip "Build it" mainTree [Parent olderTree])
                        , pulls = [BranchPull 7 MergedPr (Branch "main") True]
                        }

        it "gives no commit for a branch that does not exist" $
            parseShown (reply Nothing []) `shouldBe` Right shown

        it "says GitHub's error for a repository it does not show" $
            parseShown
                ( json
                    "{\"data\":{\"repository\":null},\"errors\":[{\"type\":\"NOT_FOUND\",\"path\":[\"repository\"],\"message\":\"Could not resolve to a Repository\"}]}"
                )
                `shouldBe` Left
                    "Error in $: an error outside the optional sources: Could not resolve to a Repository"

    describe "opening an item's draft" $ do
        it "commits the default branch's tree and names the item and its issues" $
            postOf item branch shown MakeCommit
                `shouldBe` ( ApiPath "repos/acme/widgets/git/commits"
                           , object
                                [ "message"
                                    .= text
                                        "Roadmap item fixes\n\nIssues:\n- https://github.com/acme/widgets/issues/3\n- https://github.com/acme/widgets/issues/4\n\nRoadmap-Item: fixes"
                                , "tree" .= text "89abcdef0123456789abcdef0123456789abcdef"
                                , "parents" .= [text "0123456789abcdef0123456789abcdef01234567"]
                                ]
                           )

        it "names no issues for an item that has none" $
            postOf item {issues = []} branch shown OpenPull
                `shouldBe` pullRequest
                    "The draft of the roadmap item `fixes`. It is empty until its build starts."

        it "cuts the branch at the commit made" $
            postOf item branch shown (CutBranch otherSha)
                `shouldBe` ( ApiPath "repos/acme/widgets/git/refs"
                           , object
                                [ "ref" .= text "refs/heads/roadmap-fixes"
                                , "sha" .= text "89abcdef0123456789abcdef0123456789abcdef"
                                ]
                           )

        it "opens a draft to the default branch that names the item and its issues" $
            postOf item branch shown OpenPull
                `shouldBe` pullRequest
                    "The draft of the roadmap item `fixes`. It is empty until its build starts.\n\nIssues:\n- https://github.com/acme/widgets/issues/3\n- https://github.com/acme/widgets/issues/4"

    describe "the step after a POST that GitHub took" $ do
        it "is the branch, at the commit GitHub names" $
            after MakeCommit "{\"sha\":\"0123456789abcdef0123456789abcdef01234567\"}"
                `shouldBe` Right (Send (CutBranch sha))

        it "is the pull request, once the branch is cut" $
            after (CutBranch sha) "{}" `shouldBe` Right (Send OpenPull)

        it "is to log the pull request GitHub names" $
            after OpenPull "{\"number\":12}"
                `shouldBe` Right (LogPull (PrAddress (Repo "acme" "widgets") 12))

        it "is none when GitHub names no commit" $
            after MakeCommit "{\"sha\":\"short\"}" `shouldSatisfy` isLeft

    describe "merging a head into the item's branch" $
        it "names the branch as the base and the head by its commit" $
            mergeOf (Repo "acme" "widgets") branch otherSha
                `shouldBe` ( ApiPath "repos/acme/widgets/merges"
                           , object
                                [ "base" .= text "roadmap-fixes"
                                , "head" .= text "89abcdef0123456789abcdef0123456789abcdef"
                                ]
                           )
  where
    after post = stepAfter shown.repo post . RestResponse (httpStatus 201) (headers [])
    pullRequest body =
        ( ApiPath "repos/acme/widgets/pulls"
        , object
            [ "title" .= text "Roadmap item fixes"
            , "body" .= text body
            , "head" .= text "roadmap-fixes"
            , "base" .= text "main"
            , "draft" .= True
            ]
        )

-- | Its id is a word by which GitHub closes the issue named right after it.
item :: Item
item =
    (itemOf (itemId "fixes"))
        { issues = map (Url . ("https://github.com/acme/widgets/issues/" <>)) ["3", "4"]
        }

branch :: Branch
branch = Branch "roadmap-fixes"

shown :: Shown
shown =
    Shown
        { repo = Repo "acme" "widgets"
        , main = DefaultBranch {name = Branch "main", sha, tree = mainTree}
        , tip = Nothing
        , pulls = []
        }

mainTree, olderTree :: TreeId
mainTree = TreeId "89abcdef0123456789abcdef0123456789abcdef"
olderTree = TreeId "0123456789abcdef0123456789abcdef01234567"

-- | GitHub's reply for a repository whose default branch is at 'sha'.
reply :: Maybe Value -> [Value] -> Value
reply ref pulls =
    object
        [ "data"
            .= object
                [ "repository"
                    .= object
                        [ "nameWithOwner" .= text "acme/widgets"
                        , "defaultBranchRef"
                            .= json
                                "{\"name\":\"main\",\"target\":{\"oid\":\"0123456789abcdef0123456789abcdef01234567\",\"tree\":{\"oid\":\"89abcdef0123456789abcdef0123456789abcdef\"}}}"
                        , "ref" .= ref
                        , "pullRequests" .= object ["nodes" .= pulls]
                        ]
                ]
        ]

tipJson, pullJson :: Value
tipJson =
    json
        "{\"target\":{\"message\":\"Build it\",\"tree\":{\"oid\":\"89abcdef0123456789abcdef0123456789abcdef\"},\"parents\":{\"nodes\":[{\"tree\":{\"oid\":\"0123456789abcdef0123456789abcdef01234567\"}}]}}}"
pullJson =
    json
        "{\"number\":7,\"state\":\"MERGED\",\"baseRefName\":\"main\",\"isCrossRepository\":true}"

json :: ByteString -> Value
json = fromJust . decodeStrict
