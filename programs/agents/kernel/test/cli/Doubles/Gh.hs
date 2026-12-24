{- | GitHub as scripted: what @gh pr view@ does, which the shell reads with the
real parser, and the replies to GraphQL queries. And one repository's issues,
which a close and a comment change.
-}
module Doubles.Gh (
    runGhScripted,
    printedPr,
    Tracker (..),
    Entry (..),
    Tracked (..),
    openIssue,
    OnClose (..),
    OnComment (..),
    noTracker,
) where

import Data.Aeson (Value (Null), encode, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as LBS
import Data.Functor (($>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, get, put)
import Effects.Gh (
    ApiPath (..),
    Gh (..),
    GhOutage (..),
    RestResponse (..),
    RestResult (..),
    headers,
 )
import Numeric.Natural (Natural)
import State.Protocol.Advice (
    PrRef (..),
    PrView (..),
    PullRequest (..),
    Readiness (..),
    pullRequestOf,
 )
import State.Review.Gather (GraphQl (..), Variable (..))
import State.Run.Event (Branch (..), DraftPr (..), Url (..))
import State.Run.Observation (parseHttpStatus)
import State.Show (tshow)
import State.Step.Artifact (Repo (..), repoText, shaText)

{- | GitHub holding this PR view, read in a worktree on this branch, or on a
detached HEAD for 'Nothing'. A branch read on a detached HEAD fails as gh
does. A read by URL gets the PR only when it is that PR's, else gh's
not-found; a view that names no PR (a failure, a timeout) is what any read
gets. A GraphQL query gets its scripted reply, or the tracker's for its
issues; any other is an outage. Of REST it has a comment on a tracker's issue.
It scripts no merge and no rate limit: such a call fails.
-}
runGhScripted ::
    (State Tracker :> es) =>
    Maybe Branch ->
    PrView ->
    [(GraphQl, Value)] ->
    Eff (Gh : es) a ->
    Eff es a
runGhScripted branch reply replies = interpret $ \_ -> \case
    GraphQlQuery query -> case lookup query replies of
        Just answer -> pure answer
        Nothing -> do
            tracker <- get
            case onTracker query tracker of
                Just (reply', after) ->
                    put after
                        *> maybe (throwIO (GhOutage "gh api graphql: no reply in 10 s")) pure reply'
                Nothing -> throwIO (GhOutage "gh api graphql: HTTP 502: Bad Gateway\n")
    PrView BranchPr -> pure $ case branch of
        Just _ -> reply
        Nothing ->
            PrViewFailed
                "could not determine current branch: failed to run git: not on any branch\n"
    PrView (PrAt url) -> pure $ case pullRequestOf reply of
        Right (Just pr) | pr.draft.url /= url -> notFound url
        _ -> reply
    RestPost path payload -> do
        tracker <- get
        case commentedOn path payload tracker of
            Just (result, after) -> put after $> result
            Nothing -> throwIO (GhOutage ("runGhScripted has no issue at POST " <> tshow path))
    RestList (ApiPath path) -> throwIO (GhOutage ("runGhScripted scripts no REST: list " <> path))
    PrMerge _ _ -> throwIO (GhOutage "runGhScripted scripts no merge")
    ReadRateLimit -> throwIO (GhOutage "runGhScripted scripts no rate limit")

-- | One repository's issues and PRs by number, and how GitHub takes the next writes.
data Tracker = Tracker
    { repo :: Repo
    , formerly :: [Repo]
    -- ^ Its names before a rename, which a query follows unless it says not to.
    , archived :: Bool
    , entries :: Map Natural Entry
    , onClose :: OnClose
    , onComment :: OnComment
    }

data Entry = AnIssue Tracked | APullRequest
    deriving stock (Eq, Show)

data Tracked = Tracked
    { closedAs :: Maybe (Text, Maybe Natural)
    -- ^ None while open, else its reason and the issue it duplicates.
    , mayClose :: Bool
    , home :: Repo
    -- ^ Another repository's once it was transferred.
    , comments :: [Text]
    }
    deriving stock (Eq, Show)

data OnClose
    = Closes
    | -- | An execution error with these words, the issue left open.
      RefusesClose Text
    | -- | It closes, and the reply is lost.
      ClosesUnheard

data OnComment
    = Posts
    | -- | HTTP 403, nothing posted.
      Forbids
    | -- | It posts, and the reply is lost.
      PostsUnheard

-- | An open issue of this repository with no comment, which the account may close.
openIssue :: Repo -> Entry
openIssue home = AnIssue Tracked {closedAs = Nothing, mayClose = True, home, comments = []}

-- | A repository no test names, with no issue.
noTracker :: Tracker
noTracker =
    Tracker
        { repo = Repo "no" "tracker"
        , formerly = []
        , archived = False
        , entries = Map.empty
        , onClose = Closes
        , onComment = Posts
        }

{- | The tracker's reply to a query for an issue or to a close, none when it
is lost, and the tracker after. Nothing for another query.
-}
onTracker :: GraphQl -> Tracker -> Maybe (Maybe Value, Tracker)
onTracker query tracker
    | says "issueOrPullRequest(number: $number)"
    , Just (StringVariable owner) <- lookup "owner" query.variables
    , Just (StringVariable name) <- lookup "name" query.variables
    , Just (IntVariable number) <- lookup "number" query.variables =
        Just (Just (shownTo (Repo owner name) number), tracker)
    | Just (StringVariable node) <- lookup "issue" query.variables
    , Just (StringVariable reason) <- lookup "reason" query.variables
    , Just (number, issue) <- issueOfNode node =
        let duplicateOf = case lookup "duplicateOf" query.variables of
                Just (StringVariable target)
                    | says "duplicateIssueId: $duplicateOf" -> fst <$> issueOfNode target
                _ -> Nothing
            after =
                tracker
                    { entries =
                        Map.insert
                            number
                            (AnIssue issue {closedAs = Just (reason, duplicateOf)})
                            tracker.entries
                    }
         in Just $ case tracker.onClose of
                Closes -> (Just closedReply, after)
                ClosesUnheard -> (Nothing, after)
                RefusesClose why -> (Just (failing "closeIssue" "FORBIDDEN" why), tracker)
    | otherwise = Nothing
  where
    says part = part `Text.isInfixOf` query.document
    closedReply =
        object
            [ "data"
                .= object ["closeIssue" .= object ["issue" .= object ["state" .= text "CLOSED"]]]
            ]
    issueOfNode node =
        case [(n, i) | (n, AnIssue i) <- Map.toList tracker.entries, nodeOf n == node] of
            found : _ -> Just found
            [] -> Nothing
    shownTo asked number
        | any (isNamed asked) names = case Map.lookup number tracker.entries of
            Nothing ->
                object
                    [ "data" .= object ["repository" .= repository Null]
                    , "errors"
                        .= [errorOf "NOT_FOUND" "Could not resolve to an issue or pull request"]
                    ]
            Just entry ->
                object ["data" .= object ["repository" .= repository (entryOf number entry)]]
        | otherwise =
            failing "repository" "NOT_FOUND" "Could not resolve to a Repository"
    names = tracker.repo : (if says "followRenames: false" then [] else tracker.formerly)
    isNamed asked known = Text.toLower (repoText asked) == Text.toLower (repoText known)
    repository entry = object ["isArchived" .= tracker.archived, "issueOrPullRequest" .= entry]
    entryOf number = \case
        APullRequest -> object ["__typename" .= text "PullRequest"]
        AnIssue issue ->
            object
                [ "__typename" .= text "Issue"
                , "id" .= nodeOf number
                , "state" .= maybe (text "OPEN") (const "CLOSED") issue.closedAs
                , "viewerCanClose" .= issue.mayClose
                , "repository" .= object ["nameWithOwner" .= repoText issue.home]
                ]
    nodeOf number = "I_" <> tshow number
    failing field kind why =
        object ["data" .= object [field .= Null], "errors" .= [errorOf kind why]]
    errorOf :: Text -> Text -> Value
    errorOf kind why = object ["type" .= kind, "message" .= why]
    text = id @Text

-- | A comment posted at this path, GitHub's response, and the tracker after. Nothing for no issue's path.
commentedOn :: ApiPath -> Value -> Tracker -> Maybe (RestResult, Tracker)
commentedOn path payload tracker = do
    body <- parseMaybe (withObject "comment" (.: "body")) payload
    (number, issue) <-
        lookup path [(pathOf n, (n, i)) | (n, AnIssue i) <- Map.toList tracker.entries]
    let after =
            tracker
                { entries =
                    Map.insert
                        number
                        (AnIssue issue {comments = issue.comments <> [body]})
                        tracker.entries
                }
    created <- parseHttpStatus 201
    forbidden <- parseHttpStatus 403
    pure $ case tracker.onComment of
        Posts -> (Responded (RestResponse created (headers []) "{}"), after)
        PostsUnheard -> (RestTimeout, after)
        Forbids -> (Responded (RestResponse forbidden (headers []) "{}"), tracker)
  where
    pathOf number =
        ApiPath
            ("repos/" <> repoText tracker.repo <> "/issues/" <> tshow number <> "/comments")

-- | What gh prints for a PR URL that names no PR.
notFound :: Url -> PrView
notFound (Url url) =
    PrViewFailed
        ( "GraphQL: Could not resolve to a PullRequest with the number of "
            <> Text.takeWhileEnd (/= '/') url
            <> ". (repository.pullRequest)\n"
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
