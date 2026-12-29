-- | An issue to close: GitHub's replies about it read back, and its one public line.
module Processes.Chief.View.CloseIssue (
    parseIssue,
    parseCloseReply,
    commentBody,
    commentByHand,
    repoNotNamed,
) where

import Control.Monad (join)
import Data.Aeson (Object, Value (Null), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (find, traverse_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Chief.Logic.CloseIssue (
    CloseReply (..),
    Closing (..),
    Issue (..),
    IssueId (..),
    IssueRef (..),
    Standing (..),
    Unusable (..),
    commentText,
 )
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Stored.Codec (named)
import Shared.Stored.Id (RunId, runIdText)
import Shared.Stored.StepArtifact (NonBlank, parseRepo, sameRepo, shellWord)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Words (tshow)

-- | 'Processes.Chief.Logic.CloseIssue.issueQuery''s reply to this reference.
parseIssue :: IssueRef -> Value -> Either Unusable Issue
parseIssue ref reply = do
    errors <- first unreadable (errorsOf reply)
    traverse_
        (Left . Unread . (.message))
        (find ((/= Just "NOT_FOUND") . (.kind)) errors)
    join (first unreadable (parseEither found reply))
  where
    unreadable = Unread . Text.pack
    found = withObject "reply" $ \o -> do
        repository <- o .: "data" >>= (.: "repository")
        case repository of
            Null -> pure (Left NoSuchRepo)
            _ -> withObject "repository" inRepo repository
    inRepo repository = do
        archived <- repository .: "isArchived"
        target <- repository .: "issueOrPullRequest"
        case target of
            Null -> pure (Left NoSuchNumber)
            _ -> withObject "issue" (issueIn archived) target
    issueIn archived o =
        (o .: "__typename") >>= \case
            "PullRequest" -> pure (Left IsPullRequest)
            "Issue" -> do
                home <- o .: "repository" >>= (.: "nameWithOwner") >>= named "repo" parseRepo
                issue <- Issue . IssueId <$> o .: "id" <*> standingOf archived o
                pure (if sameRepo home ref.repo then Right issue else Left (MovedTo home))
            other -> fail ("neither an issue nor a pull request: " <> Text.unpack other)

standingOf :: Bool -> Object -> Parser Standing
standingOf archived o = do
    state <- o .: "state"
    canClose <- o .: "viewerCanClose"
    case state :: Text of
        "CLOSED" -> pure IsClosed
        "OPEN"
            | archived -> pure InArchivedRepo
            | canClose -> pure CanClose
            | otherwise -> pure NoRightToClose
        other -> fail ("no issue state: " <> Text.unpack other)

-- | 'Processes.Chief.Logic.CloseIssue.closeMutation''s reply. Only an issue it shows as closed is closed.
parseCloseReply :: Value -> CloseReply
parseCloseReply reply = case (parseEither stateAfter reply, errorsOf reply) of
    (Right "CLOSED", _) -> Closed
    (_, Right (refused : _)) -> NotClosed refused.message
    (Right other, _) -> NotClosed ("GitHub left it " <> other)
    (Left why, _) -> NotClosed ("GitHub's reply shows no issue: " <> Text.pack why)
  where
    stateAfter =
        withObject "reply" $ \o ->
            o .: "data" >>= (.: "closeIssue") >>= (.: "issue") >>= (.: "state")

-- | An execution error of a GraphQL reply. GitHub names its kind at the top level.
data ReplyError = ReplyError {kind :: Maybe Text, message :: Text}

errorsOf :: Value -> Either String [ReplyError]
errorsOf = parseEither . withObject "reply" $ \o ->
    (o .:? "errors") >>= traverse replyError . fromMaybe []
  where
    replyError = withObject "error" $ \e -> ReplyError <$> e .:? "type" <*> e .: "message"

-- | The request that posts the closed issue's line.
commentBody :: NonBlank -> Value
commentBody why = object ["body" .= commentText why]

-- | The fix that posts the closed issue's line, and when to run it.
commentByHand :: Closing -> Text -> Text
commentByHand closing when' =
    Text.unwords
        [ "gh issue comment"
        , tshow closing.issue.number
        , "--repo " <> Artifact.repoText closing.issue.repo
        , "--body " <> shellWord (commentText closing.why)
        ]
        `commented` when'

-- | A repository no instruction in force names: only the user can name it.
repoNotNamed :: RunId -> Artifact.Repo -> Failure
repoNotNamed run repo =
    Failure
        BadInput
        ("repo " <> Artifact.repoText repo)
        ( "no instruction in force in run "
            <> runIdText run
            <> " names it: ask the user which repository, record the answer, then run this again"
        )
        ( pure
            ( "state record instructed permission '<the user's words, which name "
                <> Artifact.repoText repo
                <> ">'"
            )
        )
