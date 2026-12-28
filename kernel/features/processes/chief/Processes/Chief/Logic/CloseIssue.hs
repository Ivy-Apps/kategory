{- | @state chief close-issue@, its pure core: which repository the user's
words name, the GraphQL calls that read and close an issue with their replies
read back, and the one public line posted after. The shell runs the calls.

Closing comes before the comment, so a run killed between the two loses the
line and never posts it twice.
-}
module Processes.Chief.Logic.CloseIssue (
    -- * What to close
    Closing (issue, reason, why),
    closing,
    Reason (..),
    TargetlessReason (..),
    targetlessName,
    IssueRef (..),
    parseIssueRef,
    issueRefText,
    issueUrl,

    -- * Whether the user named its repository
    namedIn,

    -- * The issue as GitHub has it
    issueQuery,
    Issue (..),
    IssueId,
    Standing (..),
    Unusable (..),
    parseIssue,

    -- * Closing it
    closeMutation,
    CloseReply (..),
    parseCloseReply,

    -- * The public line
    commentText,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, join)
import Data.Aeson (Object, Value (Null), withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Char (isAlphaNum)
import Data.Foldable (find, traverse_)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Shared.Github.GraphQl (GraphQl (..), Variable (..), repoVariables)
import Shared.Stored.StepArtifact (
    NonBlank,
    Repo,
    Url (..),
    named,
    nonBlankText,
    parseRepo,
    repoText,
    sameRepo,
 )
import Shared.Stored.Words (parsePositive, tshow)

-- | One issue to close, why GitHub should record it closed, and why in public. Built by 'closing' alone.
data Closing = Closing
    { issue :: IssueRef
    , reason :: Reason Natural
    -- ^ A duplicate names an issue of the same repository, by number.
    , why :: NonBlank
    }
    deriving stock (Eq, Show)

-- | None for an issue closed as its own duplicate.
closing :: IssueRef -> Reason Natural -> NonBlank -> Maybe Closing
closing issue reason why =
    Closing {issue, reason, why} <$ guard (issue.number `notElem` reason)

-- | GitHub's reasons for a closed issue. A duplicate always has its target.
data Reason target = Targetless TargetlessReason | DuplicateOf target
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

-- | A reason with no target.
data TargetlessReason = Completed | NotPlanned
    deriving stock (Eq, Show, Enum, Bounded)

-- | As GitHub's REST API spells its @state_reason@.
targetlessName :: TargetlessReason -> Text
targetlessName = \case
    Completed -> "completed"
    NotPlanned -> "not_planned"

data IssueRef = IssueRef {repo :: Repo, number :: Natural}
    deriving stock (Eq, Show)

-- | @owner/name#number@, as GitHub links an issue.
parseIssueRef :: Text -> Maybe IssueRef
parseIssueRef raw = case Text.splitOn "#" raw of
    [repo, number] -> IssueRef <$> parseRepo repo <*> parsePositive number
    _ -> Nothing

issueRefText :: IssueRef -> Text
issueRefText ref = repoText ref.repo <> "#" <> tshow ref.number

issueUrl :: IssueRef -> Url
issueUrl ref =
    Url
        ("https://github.com/" <> repoText ref.repo <> "/issues/" <> tshow ref.number)

{- | Whether the text names this repository: as a whole @owner/name@, or in a
github.com URL of it or of anything in it. A longer name or a path that only
holds it does not. Naming is all it tells: "never close issues in a/b" names
a/b too, so the caller reads the words.
-}
namedIn :: Text -> Repo -> Bool
namedIn text repo = any (sameRepo repo) (mapMaybe repoOfToken (Text.split (not . inToken) text))
  where
    inToken c = isAlphaNum c || c `elem` ("-_./\\@~:" :: String)

-- | The repository one token names. Its case is lost, as GitHub ignores it.
repoOfToken :: Text -> Maybe Repo
repoOfToken token = case Text.splitOn "/" bare of
    "github.com" : owner : name : _ -> parseRepo (owner <> "/" <> name)
    _ -> parseRepo bare
  where
    bare = fromMaybe unpunctuated (Text.stripSuffix ".git" unpunctuated)
    unpunctuated = Text.dropWhileEnd (`elem` (".:" :: String)) address
    -- Only github.com's: another host, stripped of its scheme, could read as an owner.
    address = fromMaybe folded (githubUrl "https://" <|> githubUrl "http://")
    folded = Text.toCaseFold token
    githubUrl scheme = do
        rest <- Text.stripPrefix scheme folded
        rest <$ guard ("github.com/" `Text.isPrefixOf` rest)

{- | The issue, its repository's old names not followed: a renamed one is a
repository the user never named.
-}
issueQuery :: IssueRef -> GraphQl
issueQuery ref =
    GraphQl
        { document =
            Text.unlines
                [ "query IssueToClose($owner: String!, $name: String!, $number: Int!) {"
                , "  repository(owner: $owner, name: $name, followRenames: false) {"
                , "    isArchived"
                , "    issueOrPullRequest(number: $number) {"
                , "      __typename"
                , "      ... on Issue { id state viewerCanClose repository { nameWithOwner } }"
                , "    }"
                , "  }"
                , "}"
                ]
        , variables = repoVariables ref.repo <> [("number", IntVariable ref.number)]
        }

data Issue = Issue {id :: IssueId, standing :: Standing}
    deriving stock (Eq, Show)

-- | GitHub's node id of an issue.
newtype IssueId = IssueId Text
    deriving stock (Eq, Show)

-- | Whether the issue can be closed by this account. A closed one is closed whatever its rights.
data Standing = IsClosed | CanClose | InArchivedRepo | NoRightToClose
    deriving stock (Eq, Show)

-- | Why a reference gives no issue.
data Unusable
    = NoSuchRepo
    | NoSuchNumber
    | IsPullRequest
    | -- | The issue is in this repository now.
      MovedTo Repo
    | -- | GitHub refused to show it, or replied in another shape.
      Unread Text
    deriving stock (Eq, Show)

-- | 'issueQuery''s reply to this reference.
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

{- | Close the issue for this reason. The duplicate's variable is left out for
the other reasons, which GraphQL reads as the field left out.
-}
closeMutation :: IssueId -> Reason IssueId -> GraphQl
closeMutation (IssueId issue) reason =
    GraphQl
        { document =
            Text.unlines
                [ "mutation CloseIssue($issue: ID!, $reason: IssueClosedStateReason!, $duplicateOf: ID) {"
                , "  closeIssue(input: {issueId: $issue, stateReason: $reason, duplicateIssueId: $duplicateOf}) {"
                , "    issue { state }"
                , "  }"
                , "}"
                ]
        , variables =
            [("issue", StringVariable issue), ("reason", StringVariable spelled)]
                <> [ ("duplicateOf", StringVariable target)
                   | DuplicateOf (IssueId target) <- [reason]
                   ]
        }
  where
    spelled = case reason of
        Targetless Completed -> "COMPLETED"
        Targetless NotPlanned -> "NOT_PLANNED"
        DuplicateOf _ -> "DUPLICATE"

data CloseReply
    = Closed
    | -- | GitHub's words, or what its reply lacks.
      NotClosed Text
    deriving stock (Eq, Show)

-- | 'closeMutation''s reply. Only an issue it shows as closed is closed.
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

-- | The one public line: it opens by saying an AI wrote it.
commentText :: NonBlank -> Text
commentText why =
    "\x1F916 Posted by an AI agent. No human has read it yet. " <> nonBlankText why
