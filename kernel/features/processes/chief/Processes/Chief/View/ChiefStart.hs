{- | The JSON of an agent's start for chief: the one object the launcher acts on,
and GitHub's reply about the PR of a round.
-}
module Processes.Chief.View.ChiefStart (
    startingJson,
    parsePullRequest,
    launchText,
    startText,
) where

import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.Text (Text)
import Facts.Review.Api (repoNamed)
import Processes.Chief.Data.Stored.Event (ItemKey (..))
import Processes.Chief.Logic.ChiefStart (
    Building (..),
    Case (..),
    PullRequest (..),
    Starting (..),
    promptText,
 )
import Processes.Chief.Logic.ChiefStart qualified as ChiefStart
import Processes.Handover.Api (titleText)
import Processes.Handover.Api qualified as Relay
import Shared.Github.PullRequest (parsePrState)
import Shared.Show (jsonText)
import Shared.Stored.Artifact (AbsPath, absPathText)
import Shared.Stored.Codec (named)
import Shared.Stored.Id (Digest (..), SessionId (..), runIdText, sessionText)
import Shared.Stored.ItemId (itemIdText)
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo,
    branchText,
    nonBlankText,
    repoText,
 )

-- | The start as the launcher reads it (@backends/claude-code/chief/chief.sh@), every key always there.
startingJson :: Starting -> Value
startingJson start =
    object
        [ "session" .= sessionText start.session
        , "title" .= nonBlankText (titleText start.title)
        , "worktree" .= absPathText start.worktree
        , "prompt" .= promptText start.prompt
        , "dead" .= map sessionText start.dead
        , "tmux_gone" .= tmuxGone
        , "item" .= ((\(ItemKey (Digest key)) -> key) <$> start.item)
        , "case" .= caseJson
        ]
  where
    (tmuxGone, caseJson) = case start.kind of
        Launch repo branch building ->
            ( []
            , object
                [ "kind" .= ("launch" :: Text)
                , "repo" .= repoText repo
                , "branch" .= branchText branch
                , "roadmap" .= (buildingJson <$> building)
                ]
            )
        TakesOver run successors ->
            ( map nonBlankText successors
            , object ["kind" .= ("revive" :: Text), "run" .= runIdText run]
            )
    buildingJson building =
        object
            [ "item" .= itemIdText building.item
            , "bases" .= map itemIdText (toList building.bases)
            ]

{- | 'Processes.Chief.Logic.ChiefStart.prQuery''s reply: 'Nothing' for a PR, or a repository, GitHub does not
show, which it says by a null beside its errors. Another shape is 'Left'.
-}
parsePullRequest :: Value -> Either String (Maybe PullRequest)
parsePullRequest = parseEither . withObject "reply" $ \reply -> do
    repository <- reply .: "data" >>= (.:? "repository")
    shown <- maybe (pure Nothing) (.:? "pullRequest") repository
    traverse pullRequest shown
  where
    pullRequest :: Value -> Parser PullRequest
    pullRequest = withObject "pull request" $ \pr ->
        PullRequest
            <$> (pr .: "state" >>= named "pull request state" parsePrState)
            <*> (Branch <$> pr .: "headRefName")
            <*> (Branch <$> pr .: "baseRefName")
            <*> ( pr .:? "headRepository"
                    >>= traverse (withObject "repository" repoNamed)
                )

-- | The start of a launch on this branch, as its launcher reads it, by the earlier launches there.
launchText ::
    SessionId ->
    Relay.Title ->
    Repo ->
    AbsPath ->
    ChiefStart.Prompt ->
    [ChiefStart.Launched] ->
    Branch ->
    Maybe ItemKey ->
    Maybe Building ->
    Text
launchText session title repo worktree prompt earlier branch item building =
    startText
        ChiefStart.Starting
            { session
            , title
            , worktree
            , prompt
            , dead = ChiefStart.maybeLive earlier
            , item
            , kind = ChiefStart.Launch repo branch building
            }

-- | The start as the one JSON line its launcher reads.
startText :: ChiefStart.Starting -> Text
startText start = jsonText (startingJson start) <> "\n"
