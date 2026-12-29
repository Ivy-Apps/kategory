{- | GitHub as scripted: what @gh pr view@ does, which the shell reads with the
real parser, and the replies to GraphQL queries. And one repository: its issues,
PRs, branches and commits, which a close and the POSTs change.
-}
module Shared.Testlib.Doubles.Github (
    runGhScripted,
    Tracker (..),
    Entry (..),
    Tracked (..),
    openIssue,
    Pull (..),
    pullsOf,
    Commit (..),
    Tip (..),
    tipOf,
    isWithin,
    OnClose (..),
    Fault (..),
    noTracker,
    interceptingGh,
    reinterpretingGh,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard, join, unless, when)
import Data.Aeson (
    Key,
    Object,
    Value (Null),
    decodeStrictText,
    encode,
    object,
    withObject,
    (.!=),
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.Types (Pair, Parser, parseMaybe)
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (find)
import Data.Function (on)
import Data.Functor (($>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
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
import Shared.Github.PullRequest (PrState (..))
import Shared.Github.Rest (ApiPath (..), RestResult (..))
import Shared.Stored.Codec (urlOf)
import Shared.Stored.MergedTree (TreeId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Repo (..),
    Sha (..),
    Url (..),
    prUrl,
    repoText,
    shaText,
 )
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (responded, text)

{- | GitHub holding this PR view, read in a worktree on this branch, or on a
detached HEAD for 'Nothing'. A branch read on a detached HEAD fails as gh
does. A read by URL gets the PR only when it is that PR's, else gh's
not-found; a view that names no PR (a failure, a timeout) is what any read
gets. A GraphQL query gets its scripted reply, which may be read off the
tracker, or the tracker's for its issues; any other is an outage. Of REST it has the POSTs that change the
tracker: a comment on its issue, a commit, a branch, a PR and a merge.
It scripts no @gh pr merge@ and no rate limit: such a call fails.
-}
runGhScripted ::
    (State Tracker :> es) =>
    Maybe Branch ->
    PrView ->
    (Tracker -> GraphQl -> Maybe Value) ->
    Eff (Gh : es) a ->
    Eff es a
runGhScripted branch reply replies = interpret $ \_ -> \case
    GraphQlQuery query ->
        gets (`replies` query) >>= maybe (askTracker query) pure
    PrView BranchPr -> pure $ maybe onDetachedHead (const reply) branch
    PrView (PrAt url) -> pure $ if any (/= url) (printedUrl reply) then notFound url else reply
    RestPost path payload ->
        gets (posted path payload) >>= \case
            Just (result, after) -> put after $> result
            Nothing -> outage $ "runGhScripted knows no such POST: " <> tshow path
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

{- | One repository: its issues and PRs by number, its branches and commits,
and how GitHub takes the next writes.
-}
data Tracker = Tracker
    { repo :: Repo
    , formerly :: [Repo]
    -- ^ Its names before a rename, which a query follows unless it says not to.
    , archived :: Bool
    , entries :: Map Natural Entry
    , defaultBranch :: Branch
    , refs :: [(Branch, Sha)]
    -- ^ Each branch's tip.
    , commits :: [(Sha, Commit)]
    -- ^ Every commit, on a branch or not.
    , conflicts :: [(Branch, Sha)]
    -- ^ The heads that conflict with a branch they are merged into.
    , onClose :: OnClose
    , faults :: [Maybe Fault]
    -- ^ What the next POSTs meet, in order. None: GitHub takes it, as every one after them.
    }
    deriving stock (Eq, Show)

data Entry = AnIssue Tracked | APullRequest Pull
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

-- | A PR from a branch of the repository itself, never of a fork.
data Pull = Pull
    { state :: PrState
    , title :: Text
    , body :: Maybe Text
    , head :: Branch
    , base :: Branch
    , draft :: Bool
    -- ^ GitHub keeps it on a closed PR too.
    }
    deriving stock (Eq, Show)

data Commit = Commit
    { tree :: TreeId
    , parents :: [Sha]
    , message :: Text
    }
    deriving stock (Eq, Show)

-- | The commit a branch is at.
data Tip = Tip {sha :: Sha, commit :: Commit}
    deriving stock (Eq, Show)

data OnClose
    = Closes
    | -- | An execution error with these words, the issue left open.
      RefusesClose Text
    | -- | It closes, and the reply is lost.
      ClosesUnheard
    deriving stock (Eq, Show)

-- | What goes wrong at one POST.
data Fault
    = -- | GitHub answers with this, and nothing lands.
      AnswersWith RestResult
    | -- | GitHub does as it would, and its response is lost.
      LandsUnheard
    deriving stock (Eq, Show)

-- | An open issue of this repository with no comment, which the account may close.
openIssue :: Repo -> Entry
openIssue home = AnIssue Tracked {closedAs = Nothing, mayClose = True, home, comments = []}

-- | A repository no test names, with no issue and no commit.
noTracker :: Tracker
noTracker =
    Tracker
        { repo = Repo "no" "tracker"
        , formerly = []
        , archived = False
        , entries = Map.empty
        , defaultBranch = Branch "main"
        , refs = []
        , commits = []
        , conflicts = []
        , onClose = Closes
        , faults = []
        }

-- | Where this branch is. Nothing when it does not exist, or its commit does not.
tipOf :: Branch -> Tracker -> Maybe Tip
tipOf branch tracker = do
    sha <- lookup branch tracker.refs
    Tip sha <$> lookup sha tracker.commits

-- | The PRs from this branch with their numbers, newest first.
pullsOf :: Branch -> Tracker -> [(Natural, Pull)]
pullsOf branch tracker =
    [ (number, pull)
    | (number, APullRequest pull) <- Map.toDescList tracker.entries
    , pull.head == branch
    ]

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
    APullRequest _ -> object ["__typename" .= text "PullRequest"]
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

{- | GitHub's response to a POST at this path, or its scripted fault, and the
tracker after. Nothing for a path or a payload the double does not know.
-}
posted :: ApiPath -> Value -> Tracker -> Maybe (RestResult, Tracker)
posted (ApiPath path) payload tracker = do
    endpoint <- Text.stripPrefix ("repos/" <> repoText tracker.repo <> "/") path
    outcome <- case endpoint of
        "git/commits" -> commitMade payload tracker
        "git/refs" -> branchCut payload tracker
        "pulls" -> pullOpened payload tracker
        "merges" -> branchMerged payload tracker
        _ -> commentedOn endpoint payload tracker
    let (result, after) = met (join (listToMaybe tracker.faults)) outcome
    pure (result, after {faults = drop 1 tracker.faults})
  where
    met fault outcome = case fault of
        Nothing -> (heard, landed)
        Just LandsUnheard -> (RestTimeout, landed)
        Just (AnswersWith result) -> (result, tracker)
      where
        (heard, landed) = either (,tracker) id outcome

-- | GitHub's refusal, nothing landed, or its response and the tracker after.
type Outcome = Either RestResult (RestResult, Tracker)

-- | A comment posted at an issue's endpoint. Nothing for no issue's.
commentedOn :: Text -> Value -> Tracker -> Maybe Outcome
commentedOn endpoint payload tracker = do
    body <- sent payload (.: "body")
    (number, issue) <- find ((== endpoint) . commentsOf . fst) (issuesOf tracker)
    pure . Right $
        ( created []
        , withIssue number issue {comments = issue.comments <> [body]} tracker
        )
  where
    commentsOf number = "issues/" <> tshow number <> "/comments"

-- | @POST git/commits@: a commit on no branch yet, of a tree and parents GitHub has.
commitMade :: Value -> Tracker -> Maybe Outcome
commitMade payload tracker = judged <$> sent payload commitOf
  where
    commitOf fields =
        Commit . TreeId
            <$> fields .: "tree"
            <*> (map Sha <$> fields .:? "parents" .!= [])
            <*> fields .: "message"
    judged commit = do
        unless (commit.tree `elem` map ((.tree) . snd) tracker.commits) $
            refused 422 "Tree SHA does not exist"
        unless (all (`isCommitOf` tracker) commit.parents) $
            refused 422 "Parent SHA does not exist"
        pure (withCommit commit tracker)

-- | @POST git/refs@: a new branch at a commit GitHub has. The double holds no other ref.
branchCut :: Value -> Tracker -> Maybe Outcome
branchCut payload tracker = do
    (ref, sha) <- sent payload $ \fields -> (,) <$> fields .: "ref" <*> (Sha <$> fields .: "sha")
    branch <- Branch <$> Text.stripPrefix "refs/heads/" ref
    pure $ do
        when (isJust (lookup branch tracker.refs)) $
            refused 422 "Reference already exists"
        unless (sha `isCommitOf` tracker) $ refused 422 "Object does not exist"
        pure
            ( created ["ref" .= ref, "object" .= object ["sha" .= shaText sha]]
            , withRef branch sha tracker
            )

{- | @POST pulls@: a PR between two branches of this repository, whose head
has a commit its base lacks and no other open PR to that base.
-}
pullOpened :: Value -> Tracker -> Maybe Outcome
pullOpened payload tracker = judged <$> sent payload pullOf
  where
    pullOf fields =
        Pull OpenPr
            <$> fields .: "title"
            <*> fields .:? "body"
            <*> (Branch <$> fields .: "head")
            <*> (Branch <$> fields .: "base")
            <*> fields .:? "draft" .!= False
    judged pull = do
        headTip <- orRefused 422 "head is invalid" (tipOf pull.head tracker)
        baseTip <- orRefused 422 "base is invalid" (tipOf pull.base tracker)
        when (any (rivals pull . snd) (pullsOf pull.head tracker)) $
            refused 422 "A pull request already exists"
        when (headTip.sha `isWithin` baseTip.sha $ tracker) $
            refused 422 "No commits between base and head"
        pure
            ( created
                [ "number" .= number
                , "html_url" .= url
                , "state" .= text "open"
                , "draft" .= pull.draft
                ]
            , tracker {entries = Map.insert number (APullRequest pull) tracker.entries}
            )
    rivals pull other = other.state == OpenPr && other.base == pull.base
    -- Issues and PRs share their numbers.
    number = maybe 1 (succ . fst) (Map.lookupMax tracker.entries)
    Url url = prUrl (PrAddress tracker.repo number)

{- | @POST merges@: a branch's name or a commit, on a branch or not, merged into
a branch. No open PR is marked merged by it, which GitHub does.
-}
branchMerged :: Value -> Tracker -> Maybe Outcome
branchMerged payload tracker = judged <$> sent payload mergeOf
  where
    mergeOf fields =
        (,,) <$> fields .: "base" <*> fields .: "head" <*> fields .:? "commit_message"
    judged (into, name, message) = do
        let base = Branch into
        tip <- orRefused 404 "Base does not exist" (tipOf base tracker)
        new <- orRefused 404 "Head does not exist" (commitNamed name)
        if new `isWithin` tip.sha $ tracker
            then pure (responded 204 [] "", tracker)
            else do
                when ((base, new) `elem` tracker.conflicts) $
                    refused 409 "Merge conflict"
                let merge =
                        Commit
                            { tree = TreeId (unusedId 'e' tracker)
                            , parents = [tip.sha, new]
                            , message = fromMaybe ("Merge " <> name <> " into " <> into) message
                            }
                pure $ withRef base (nextCommit tracker) <$> withCommit merge tracker
    commitNamed name =
        lookup (Branch name) tracker.refs
            <|> (Sha name <$ guard (Sha name `isCommitOf` tracker))

-- | What a POST's JSON body holds, as this reads it.
sent :: Value -> (Object -> Parser a) -> Maybe a
sent payload fields = parseMaybe (withObject "payload" fields) payload

created :: [Pair] -> RestResult
created = responded 201 [] . Lazy.toStrict . encode . object

refused :: Natural -> Text -> Either RestResult a
refused status why =
    Left . responded status [] . Lazy.toStrict . encode $ object ["message" .= why]

orRefused :: Natural -> Text -> Maybe a -> Either RestResult a
orRefused status why = maybe (refused status why) Right

-- | The commit made, and GitHub's response to it.
withCommit :: Commit -> Tracker -> (RestResult, Tracker)
withCommit commit tracker =
    ( created
        [ "sha" .= shaText sha
        , "message" .= commit.message
        , "tree" .= object ["sha" .= tree]
        , "parents" .= [object ["sha" .= shaText parent] | parent <- commit.parents]
        ]
    , tracker {commits = (sha, commit) : tracker.commits}
    )
  where
    sha = nextCommit tracker
    TreeId tree = commit.tree

nextCommit :: Tracker -> Sha
nextCommit = Sha . unusedId 'c'

{- | The id of the next commit, or of its tree, by the hex digit it starts
with: each POST makes a new one, as GitHub's commits hold their time.
-}
unusedId :: Char -> Tracker -> Text
unusedId kind tracker =
    Text.cons kind . Text.justifyRight 39 '0' . tshow $ length tracker.commits

withRef :: Branch -> Sha -> Tracker -> Tracker
withRef branch sha tracker =
    tracker {refs = (branch, sha) : filter ((/= branch) . fst) tracker.refs}

isCommitOf :: Sha -> Tracker -> Bool
isCommitOf sha = isJust . lookup sha . (.commits)

-- | Whether the first commit is the second or an ancestor of it.
isWithin :: Sha -> Sha -> Tracker -> Bool
isWithin sha tip tracker = sha `elem` visited [] tip
  where
    visited seen at
        | at `elem` seen = seen
        | otherwise =
            foldl' visited (at : seen) (foldMap (.parents) (lookup at tracker.commits))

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
