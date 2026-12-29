{- | GitHub as scripted: what @gh pr view@ does, which the shell reads with the
real parser, and the replies to GraphQL queries. And one repository's issues,
which a close and a comment change.
-}
module Shared.Testlib.Doubles.Github (
    runGhScripted,
    Tracker (..),
    Entry (..),
    Tracked (..),
    openIssue,
    OnClose (..),
    OnComment (..),
    noTracker,
    interceptingGh,
    reinterpretingGh,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (
    Key,
    Value (Null),
    decodeStrictText,
    object,
    withObject,
    (.:),
    (.=),
 )
import Data.Aeson.Types (parseMaybe)
import Data.Foldable (find)
import Data.Function (on)
import Data.Functor (($>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (
    interpose,
    interpret,
    passthrough,
    reinterpret,
 )
import Effectful.Exception (throwIO)
import Effectful.State.Static.Local (State, gets, put)
import Numeric.Natural (Natural)
import Shared.Effects.Github (Gh (..), GhOutage (..))
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Github.PrView (PrRef (..), PrView (..))
import Shared.Github.Rest (
    ApiPath (..),
    RestResponse (..),
    RestResult (..),
    headers,
 )
import Shared.Stored.Codec (urlOf)
import Shared.Stored.HttpStatus (parseHttpStatus)
import Shared.Stored.StepArtifact (Branch (..), Repo (..), Url (..), repoText)
import Shared.Stored.Words (tshow)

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
    GraphQlQuery query -> maybe (askTracker query) pure (lookup query replies)
    PrView BranchPr -> pure $ maybe onDetachedHead (const reply) branch
    PrView (PrAt url) -> pure $ if any (/= url) (printedUrl reply) then notFound url else reply
    RestPost path payload ->
        gets (commentedOn path payload) >>= \case
            Just (result, after) -> put after $> result
            Nothing -> outage $ "runGhScripted has no issue at POST " <> tshow path
    RestList (ApiPath path) -> outage $ "runGhScripted scripts no REST: list " <> path
    PrMerge _ _ -> outage "runGhScripted scripts no merge"
    ReadRateLimit -> outage "runGhScripted scripts no rate limit"
  where
    onDetachedHead =
        PrViewFailed
            "could not determine current branch: failed to run git: not on any branch\n"

-- | The tracker's reply, an outage when it is lost or the query is not one of its own.
askTracker :: (State Tracker :> es) => GraphQl -> Eff es Value
askTracker query =
    gets (onTracker query) >>= \case
        Just (reply, after) ->
            put after *> maybe (outage "gh api graphql: no reply in 10 s") pure reply
        Nothing -> outage "gh api graphql: HTTP 502: Bad Gateway\n"

outage :: Text -> Eff es a
outage = throwIO . GhOutage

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
onTracker query tracker =
    ((,tracker) . Just <$> shownIssue query tracker) <|> closedIssue query tracker

-- | The reply to a query for an issue by repository and number.
shownIssue :: GraphQl -> Tracker -> Maybe Value
shownIssue query tracker = do
    guard $ query `says` "issueOrPullRequest(number: $number)"
    owner <- stringIn query "owner"
    name <- stringIn query "name"
    IntVariable number <- lookup "number" query.variables
    pure $
        if any (isNamed (Repo owner name)) names
            then shownAt number
            else failing "repository" "NOT_FOUND" "Could not resolve to a Repository"
  where
    names =
        tracker.repo
            : (if query `says` "followRenames: false" then [] else tracker.formerly)
    isNamed = (==) `on` Text.toLower . repoText
    shownAt number = object $ case Map.lookup number tracker.entries of
        Nothing ->
            [ repository Null
            , "errors"
                .= [errorOf "NOT_FOUND" "Could not resolve to an issue or pull request"]
            ]
        Just entry -> [repository (entryJson number entry)]
    repository entry =
        "data"
            .= object
                [ "repository"
                    .= object ["isArchived" .= tracker.archived, "issueOrPullRequest" .= entry]
                ]

entryJson :: Natural -> Entry -> Value
entryJson number = \case
    APullRequest -> object ["__typename" .= text "PullRequest"]
    AnIssue issue ->
        object
            [ "__typename" .= text "Issue"
            , "id" .= nodeOf number
            , "state" .= maybe (text "OPEN") (const "CLOSED") issue.closedAs
            , "viewerCanClose" .= issue.mayClose
            , "repository" .= object ["nameWithOwner" .= repoText issue.home]
            ]

-- | The reply to a close of an issue by its node, as 'onTracker' gives it.
closedIssue :: GraphQl -> Tracker -> Maybe (Maybe Value, Tracker)
closedIssue query tracker = do
    node <- stringIn query "issue"
    reason <- stringIn query "reason"
    (number, issue) <- issueOfNode node
    let after = withIssue number issue {closedAs = Just (reason, duplicateOf)} tracker
    pure $ case tracker.onClose of
        Closes -> (Just closedReply, after)
        ClosesUnheard -> (Nothing, after)
        RefusesClose why -> (Just (failing "closeIssue" "FORBIDDEN" why), tracker)
  where
    duplicateOf = do
        guard $ query `says` "duplicateIssueId: $duplicateOf"
        target <- stringIn query "duplicateOf"
        fst <$> issueOfNode target
    issueOfNode node = find ((== node) . nodeOf . fst) (issuesOf tracker)
    closedReply =
        object
            [ "data"
                .= object ["closeIssue" .= object ["issue" .= object ["state" .= text "CLOSED"]]]
            ]

says :: GraphQl -> Text -> Bool
says query part = part `Text.isInfixOf` query.document

stringIn :: GraphQl -> Text -> Maybe Text
stringIn query name = do
    StringVariable value <- lookup name query.variables
    pure value

nodeOf :: Natural -> Text
nodeOf number = "I_" <> tshow number

-- | A reply whose one field failed so.
failing :: Key -> Text -> Text -> Value
failing field kind why =
    object ["data" .= object [field .= Null], "errors" .= [errorOf kind why]]

errorOf :: Text -> Text -> Value
errorOf kind why = object ["type" .= kind, "message" .= why]

text :: Text -> Text
text = id

-- | A comment posted at this path, GitHub's response, and the tracker after. Nothing for no issue's path.
commentedOn :: ApiPath -> Value -> Tracker -> Maybe (RestResult, Tracker)
commentedOn path payload tracker = do
    body <- parseMaybe (withObject "comment" (.: "body")) payload
    (number, issue) <- find ((== path) . pathOf . fst) (issuesOf tracker)
    let after = withIssue number issue {comments = issue.comments <> [body]} tracker
    created <- parseHttpStatus 201
    forbidden <- parseHttpStatus 403
    pure $ case tracker.onComment of
        Posts -> (emptyResponse created, after)
        PostsUnheard -> (RestTimeout, after)
        Forbids -> (emptyResponse forbidden, tracker)
  where
    pathOf number =
        ApiPath $
            "repos/" <> repoText tracker.repo <> "/issues/" <> tshow number <> "/comments"
    emptyResponse status = Responded (RestResponse status (headers []) "{}")

issuesOf :: Tracker -> [(Natural, Tracked)]
issuesOf tracker = [(number, issue) | (number, AnIssue issue) <- Map.toList tracker.entries]

withIssue :: Natural -> Tracked -> Tracker -> Tracker
withIssue number issue tracker =
    tracker {entries = Map.insert number (AnIssue issue) tracker.entries}

-- | The URL of the PR this view prints. Nothing for a view that names no PR.
printedUrl :: PrView -> Maybe Url
printedUrl = \case
    PrViewPrinted printed -> decodeStrictText printed >>= parseMaybe urlOf
    PrViewFailed _ -> Nothing
    PrViewTimedOut _ -> Nothing

-- | What gh prints for a PR URL that names no PR.
notFound :: Url -> PrView
notFound (Url url) =
    PrViewFailed
        ( "GraphQL: Could not resolve to a PullRequest with the number of "
            <> Text.takeWhileEnd (/= '/') url
            <> ". (repository.pullRequest)\n"
        )

{- | The GitHub as this handler answers: it takes each call, and the GitHub
below, to pass a call on to.
-}
interceptingGh ::
    (Gh :> es) =>
    (forall m b. (Gh m b -> Eff es b) -> Gh m b -> Eff es b) -> Eff es a -> Eff es a
interceptingGh handler = interpose $ \env -> handler (passthrough env)

{- | GitHub from this handler alone, over effects of its own that the first
argument runs.
-}
reinterpretingGh ::
    (Eff own a -> Eff es b) ->
    (forall m c. Gh m c -> Eff own c) ->
    Eff (Gh : es) a ->
    Eff es b
reinterpretingGh run handler = reinterpret run (const handler)
