{- | What a draft and a start say to GitHub and hear from it: the read of a
branch, the three POSTs that open an item's draft pull request, and the merge
of a head into its branch.
-}
module Processes.RoadmapStart.View.Github (
    shownQuery,
    parseShown,
    postOf,
    stepAfter,
    mergeOf,
) where

import Control.Monad (void, (>=>))
import Data.Aeson (
    Object,
    Value,
    eitherDecodeStrict,
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (Item (..), itemIdText)
import Processes.RoadmapStart.Logic.Draft
import Shared.Github.GraphQl (
    GraphQl (..),
    Variable (..),
    objectAt,
    optionalErrors,
    repoVariables,
 )
import Shared.Github.Rest (ApiPath (..), RestResponse (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Repo,
    Sha,
    branchText,
    named,
    parseRepo,
    parseSha,
    repoText,
    shaText,
    unknownCase,
    urlText,
 )

{- | The repository's default branch, and this branch with its pull requests. A
hundred of one branch are far more than an item ever has: older ones go unseen.
-}
shownQuery :: Repo -> Branch -> GraphQl
shownQuery repo branch =
    GraphQl
        { document =
            Text.unlines
                [ "query ItemBranch($owner: String!, $name: String!, $ref: String!, $branch: String!) {"
                , "  repository(owner: $owner, name: $name) {"
                , "    nameWithOwner"
                , "    defaultBranchRef { name target { ... on Commit { oid tree { oid } } } }"
                , "    ref(qualifiedName: $ref) { target { ... on Commit {"
                , "      message tree { oid } parents(first: 2) { nodes { tree { oid } } } } } }"
                , "    pullRequests(headRefName: $branch, first: 100, orderBy: {field: CREATED_AT, direction: DESC}) {"
                , "      nodes { number state baseRefName isCrossRepository } }"
                , "  }"
                , "}"
                ]
        , variables =
            repoVariables repo
                <> [ ("ref", StringVariable (qualified branch))
                   , ("branch", StringVariable (branchText branch))
                   ]
        }

-- | The reply to 'shownQuery'. One with an error, or cut short, is refused, never guessed at.
parseShown :: Value -> Either String Shown
parseShown value = do
    void (optionalErrors [] value)
    flip parseEither value . withObject "reply" $ \reply -> do
        repository <- objectAt ["data", "repository"] reply
        Shown
            <$> (repository .: "nameWithOwner" >>= named "repo" parseRepo)
            <*> (objectAt ["defaultBranchRef"] repository >>= defaultBranch)
            <*> (repository .:? "ref" >>= traverse (.: "target") >>= traverse branchTip)
            <*> (objectAt ["pullRequests"] repository >>= (.: "nodes") >>= traverse branchPull)
  where
    defaultBranch ref = do
        target <- ref .: "target"
        DefaultBranch . Branch <$> ref .: "name" <*> shaAt target <*> treeOf target
    branchTip target = do
        parents <- objectAt ["parents"] target >>= (.: "nodes")
        BranchTip
            <$> target .: "message"
            <*> treeOf target
            <*> traverse (fmap Parent . treeOf) parents
    branchPull pull =
        BranchPull
            <$> pull .: "number"
            <*> (pull .: "state" >>= pullStage)
            <*> (Branch <$> pull .: "baseRefName")
            <*> pull .: "isCrossRepository"
    pullStage = \case
        "OPEN" -> pure PullOpen
        "CLOSED" -> pure PullClosed
        "MERGED" -> pure PullMerged
        other -> unknownCase "PR state" other
    treeOf commit = objectAt ["tree"] commit >>= shaAt
    shaAt :: Object -> Parser Sha
    shaAt o = o .: "oid" >>= named "commit sha" parseSha

-- | Where to POST and the body, for the item's draft on this branch.
postOf :: Item -> Branch -> Shown -> Post -> (ApiPath, Value)
postOf item branch shown = \case
    MakeCommit ->
        ( at "git/commits"
        , object
            [ "message" .= commitMessage item
            , "tree" .= shaText shown.main.tree
            , "parents" .= [shaText shown.main.sha]
            ]
        )
    CutBranch commit ->
        ( at "git/refs"
        , object ["ref" .= qualified branch, "sha" .= shaText commit]
        )
    OpenPull ->
        ( at "pulls"
        , object
            [ "title" .= title item
            , "body" .= pullBody item
            , "head" .= branchText branch
            , "base" .= branchText shown.main.name
            , "draft" .= True
            ]
        )
  where
    at = inRepo shown.repo

{- | The step after a POST that GitHub took, by its response: a read right after
a write may not show it yet.
-}
stepAfter :: Repo -> Post -> RestResponse -> Either Text Step
stepAfter repo post response = case post of
    MakeCommit -> Send . CutBranch <$> reading ((.: "sha") >=> named "commit sha" parseSha)
    CutBranch _ -> Right (Send OpenPull)
    OpenPull -> LogPull . PrAddress repo <$> reading (.: "number")
  where
    reading :: (Object -> Parser a) -> Either Text a
    reading fields =
        first (("GitHub's response is not understood: " <>) . Text.pack) $
            eitherDecodeStrict response.body >>= parseEither (withObject "response" fields)

-- | Where to POST and the body, to merge this head into the branch.
mergeOf :: Repo -> Branch -> Sha -> (ApiPath, Value)
mergeOf repo branch head' =
    ( inRepo repo "merges"
    , object ["base" .= branchText branch, "head" .= shaText head']
    )

inRepo :: Repo -> Text -> ApiPath
inRepo repo endpoint = ApiPath ("repos/" <> repoText repo <> "/" <> endpoint)

title :: Item -> Text
title item = "Roadmap item " <> itemIdText item.id

{- | The issues come before the trailer, each on a line of its own: right after
an item named @fixes@ GitHub would close them.
-}
commitMessage :: Item -> Text
commitMessage item =
    paragraphs $ [title item] <> issueList item <> [itemTrailer item.id]

pullBody :: Item -> Text
pullBody item =
    paragraphs $
        [ "The draft of the roadmap item `"
            <> itemIdText item.id
            <> "`. It is empty until its build starts."
        ]
            <> issueList item

-- | The item's issues, if it has any, by plain urls and no word that closes one.
issueList :: Item -> [Text]
issueList item =
    [ Text.intercalate "\n" ("Issues:" : map (("- " <>) . urlText) item.issues)
    | not (null item.issues)
    ]

paragraphs :: [Text] -> Text
paragraphs = Text.intercalate "\n\n"

qualified :: Branch -> Text
qualified branch = "refs/heads/" <> branchText branch
