{- | The pull requests of one repository, read from GitHub in one GraphQL
query: its document, and its reply as "Processes.Chief.Logic.Pull" facts. A reply
that is partial or not understood is 'Left', never a guess, but for one gap:
a review GitHub cut from it goes unnoticed ('pullsDocument').
-}
module Processes.Chief.Logic.Pull.Query (
    PullsQuery (..),
    pullsQueries,
    PullsReply (..),
    PullAnswer (..),
    ItemAnswer (..),
    parsePulls,
    parseItemPulls,

    -- * Shared with the query for open PRs
    statusOutcome,
    nodesOf,
) where

import Control.Monad (when, (>=>))
import Data.Aeson (Key, Object, Value (String))
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Traversable (for)
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull
import Shared.Github.GraphQl (
    ErrorType (..),
    GraphQl (..),
    OptionalError (..),
    objectAt,
    optionalErrors,
    optionalIn,
    repoVariables,
 )
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo,
    Sha,
    named,
    parseSha,
    unknownCase,
 )
import Shared.Stored.Words (tshow)

-- * The query

-- | One request, and the PRs it asks for: 'parsePulls' takes both.
data PullsQuery = PullsQuery {numbers :: NonEmpty Natural, request :: GraphQl}
    deriving stock (Eq, Show)

{- | The queries that read these PRs, 20 in each: GitHub stops a query at 10
seconds and is slow to compute @mergeStateStatus@. With it, 50 timed out in 3
of 4 busy repositories on 2026-12-24.
-}
pullsQueries :: Repo -> NonEmpty Natural -> NonEmpty PullsQuery
pullsQueries repo (first :| rest) =
    PullsQuery batch (GraphQl (pullsDocument batch) (repoVariables repo))
        :| foldMap (toList . pullsQueries repo) (NonEmpty.nonEmpty later)
  where
    batch = first :| now
    (now, later) = splitAt 19 rest

{- | One alias per PR. A page that GitHub cuts short says so: 'parsePulls'
refuses it, or marks which comments are not known. An edit can come at any
time, so comments are listed by their last one.

Known gap: reviews have no such order, so only the newest 30 are read, each
with 100 inline comments. An agent's reply in a thread is a review too: words
of the approver in a review with 30 newer ones are not seen.
-}
pullsDocument :: NonEmpty Natural -> Text
pullsDocument numbers =
    Text.unlines $
        [ "query Pulls($owner: String!, $name: String!) {"
        , "  viewer { login }"
        , "  repository(owner: $owner, name: $name) {"
        , "    defaultBranchRef {"
        , "      name"
        , "      refUpdateRule { requiredStatusCheckContexts }"
        , "      rules(first: 100) { pageInfo { hasNextPage } nodes { type parameters {"
        , "        ... on RequiredStatusChecksParameters { requiredStatusChecks { context integrationId } } } } }"
        , "      target { ... on Commit { oid statusCheckRollup { ...Rollup } } }"
        , "    }"
        ]
            <> [ "    "
                    <> alias number
                    <> ": pullRequest(number: "
                    <> tshow number
                    <> ") { ...Pull }"
               | number <- toList numbers
               ]
            <> [ "  }"
               , "}"
               , "fragment Pull on PullRequest {"
               , "  state isDraft baseRefName headRefName headRefOid mergeStateStatus mergedAt"
               , "  statusCheckRollup { ...Rollup }"
               , "  latestOpinionatedReviews(first: 50, writersOnly: true) { pageInfo { hasNextPage } nodes { author { login } state submittedAt commit { oid } } }"
               , "  reviews(last: 30, states: [COMMENTED, APPROVED, CHANGES_REQUESTED, DISMISSED]) { nodes {"
               , "    author { login } submittedAt lastEditedAt body"
               , "    comments(first: 100) { nodes { lastEditedAt body } } } }"
               , "  comments(last: 50, orderBy: {field: UPDATED_AT, direction: ASC}) { pageInfo { hasPreviousPage } nodes {"
               , "    author { login } createdAt updatedAt lastEditedAt body } }"
               , "  timelineItems(last: 1, itemTypes: [BASE_REF_CHANGED_EVENT, AUTOMATIC_BASE_CHANGE_SUCCEEDED_EVENT]) {"
               , "    nodes { ... on BaseRefChangedEvent { createdAt } ... on AutomaticBaseChangeSucceededEvent { createdAt } } }"
               , "  commits(last: 1) { nodes { commit { committedDate checkSuites(first: 10) { nodes { createdAt push { pusher { login } } } } } } }"
               , "}"
               , "fragment Rollup on StatusCheckRollup { contexts(first: 100) { pageInfo { hasNextPage } nodes {"
               , "  __typename"
               , "  ... on CheckRun { name status conclusion startedAt checkSuite { app { databaseId } workflowRun { event workflow { name } } } }"
               , "  ... on StatusContext { context state createdAt } } } }"
               ]

alias :: Natural -> Text
alias number = "p" <> tshow number

-- * The reply

-- | What GitHub told, with an @answer@ for each PR.
data PullsReply answer
    = -- | GitHub shows this account no such repository.
      RepoNotFound
    | -- | Each PR asked for, in order.
      PullsRead RepoFacts [(Natural, answer)]
    deriving stock (Eq, Functor, Show)

data PullAnswer
    = -- | GitHub knows no PR by this number.
      NotShown
    | Told PullFacts
    deriving stock (Eq, Show)

-- | The answer for an item's PR, which may be missing for that PR alone.
data ItemAnswer
    = -- | GitHub has not computed yet whether it merges.
      NotToldYet
    | Known PullAnswer
    deriving stock (Eq, Show)

-- | The reply to the query for these PRs: one 'NotToldYet' fails it whole.
parsePulls ::
    NonEmpty Natural -> Value -> Either String (PullsReply PullAnswer)
parsePulls = parseWith $ \case
    NotToldYet -> fail "GitHub has not computed yet whether the PR merges"
    Known answer -> pure answer

-- | The same reply, where a PR 'NotToldYet' leaves the others told.
parseItemPulls ::
    NonEmpty Natural -> Value -> Either String (PullsReply ItemAnswer)
parseItemPulls = parseWith pure

parseWith ::
    (ItemAnswer -> Parser answer) ->
    NonEmpty Natural ->
    Value ->
    Either String (PullsReply answer)
parseWith accepted numbers value = do
    missing <- traverse notFound =<< optionalErrors [["repository"]] value
    flip parseEither value . withObject "reply" $ \reply ->
        if [String "repository"] `elem` missing
            then pure RepoNotFound
            else do
                login <- objectAt ["data", "viewer"] reply >>= (.: "login")
                repo <- objectAt ["data", "repository"] reply
                facts <- repoFacts (Login login) repo
                PullsRead facts
                    <$> for
                        (toList numbers)
                        (\number -> (number,) <$> (accepted =<< pullAt missing facts repo number))
  where
    notFound failed
        | failed.kind == Just (ErrorType "NOT_FOUND") && failed.path `elem` sources =
            Right failed.path
        | otherwise =
            Left ("GitHub failed at " <> show failed.path <> ": " <> show failed.kind)
    sources = [String "repository"] : map aliasPath (toList numbers)
    aliasPath number = [String "repository", String (alias number)]
    pullAt missing facts repo number
        | aliasPath number `elem` missing = pure (Known NotShown)
        | otherwise =
            objectAt [alias number] repo >>= pullAnswer facts.defaultBranch

repoFacts :: Login -> Object -> Parser RepoFacts
repoFacts viewer repo = do
    main <- objectAt ["defaultBranchRef"] repo
    classic <-
        optionalIn "refUpdateRule" "requiredStatusCheckContexts" main
    rules <- main .: "rules" >>= wholePage requiredBy
    RepoFacts viewer . Branch
        <$> main .: "name"
        <*> pure
            (concat rules <> [Required name Nothing | name <- maybe [] catMaybes classic])
        <*> (target main >>= shaAt "oid")
        <*> (target main >>= rollup)
  where
    target = objectAt ["target"]
    requiredBy rule =
        rule .: "type" >>= \case
            "REQUIRED_STATUS_CHECKS" ->
                rule .: "parameters" >>= (.: "requiredStatusChecks") >>= traverse required
            (_ :: Text) -> pure []
    required check = Required <$> check .: "context" <*> check .:? "integrationId"

{- | A PR's facts, as far as its stage asks: a merged PR's merge state always
reads @UNKNOWN@, and its long list of checks is nobody's concern. On another
base nothing else is: a merge into an epic's branch is not one into main. One
up for merge whose merge state GitHub has not computed is 'NotToldYet'.
-}
pullAnswer :: Branch -> Object -> Parser ItemAnswer
pullAnswer main pull = do
    head' <- shaAt "headRefOid" pull
    base <- Branch <$> pull .: "baseRefName"
    let told = Known . Told . PullFacts head'
        stage = \case
            "MERGED" -> told . MergedAt <$> pull .: "mergedAt"
            "CLOSED" -> pure (told ClosedUnmerged)
            "OPEN" ->
                pull .: "isDraft" >>= \case
                    True -> pure (told InDraft)
                    False ->
                        pull .: "mergeStateStatus" >>= \case
                            "UNKNOWN" -> pure NotToldYet
                            state ->
                                told . UpForMerge
                                    <$> (openFacts pull =<< mergeabilityOf state)
            other -> unknownCase "PR state" other
    if base == main
        then pull .: "state" >>= stage
        else told . BasedOn base <$> elsewhere pull

elsewhere :: Object -> Parser Elsewhere
elsewhere pull =
    pull .: "state" >>= \case
        "MERGED" -> pure OverThere
        "CLOSED" -> pure OverThere
        "OPEN" -> (\draft -> if draft then DraftThere else OpenThere) <$> pull .: "isDraft"
        other -> unknownCase "PR state" other

-- | GitHub's word on whether an open PR merges, once it has computed it.
mergeabilityOf :: Text -> Parser Mergeability
mergeabilityOf = \case
    "CLEAN" -> pure Mergeable
    "UNSTABLE" -> pure Mergeable
    "HAS_HOOKS" -> pure Mergeable
    "DIRTY" -> pure Conflicted
    "BEHIND" -> pure (Barred BehindMain)
    "BLOCKED" -> pure (Barred ByRule)
    other -> unknownCase "merge state" other

openFacts :: Object -> Mergeability -> Parser OpenFacts
openFacts pull mergeability = do
    branch <- Branch <$> pull .: "headRefName"
    checks <- rollup pull
    opinions <-
        catMaybes <$> (pull .: "latestOpinionatedReviews" >>= wholePage opinion)
    reviews <- pull .: "reviews" >>= nodesOf written
    (saidSince, comments) <- pull .: "comments" >>= commentsPage
    changes <- pull .: "timelineItems" >>= nodesOf (.: "createdAt")
    commits <- pull .: "commits" >>= nodesOf (objectAt ["commit"])
    suites <- concat <$> traverse suitesOf commits
    committed <- listToMaybe . catMaybes <$> traverse (.:? "committedDate") commits
    pure
        OpenFacts
            { branch
            , mergeability
            , checks
            , opinions
            , said = filter (not . null . (.texts)) reviews <> comments
            , saidSince
            , pushes = [(who, at) | (at, Just who) <- suites]
            , otherSuites = [at | (at, Nothing) <- suites]
            , committed
            , baseChanged = maximum <$> NonEmpty.nonEmpty changes
            }
  where
    suitesOf commit = commit .:? "checkSuites" >>= maybe (pure []) (nodesOf push)
    push suite = do
        at <- suite .: "createdAt"
        pusher <- optionalIn "push" "pusher" suite
        (at,) <$> for pusher (\who -> Login <$> who .: "login")

-- | An opinion: none when it was dismissed.
opinion :: Object -> Parser (Maybe Opinion)
opinion review = do
    author <- authorOf review
    at <- review .: "submittedAt"
    commit <- review .:? "commit" >>= traverse (shaAt "oid")
    let given verdict = Just Opinion {author, verdict, at, commit}
    review .: "state" >>= \case
        "APPROVED" -> pure (given Approves)
        "CHANGES_REQUESTED" -> pure (given WantsChanges)
        "DISMISSED" -> pure Nothing
        other -> unknownCase "review state" other

{- | A review's words: its body, then its inline comments. A single inline
comment, or a reply in a thread, is a review with no body.
-}
written :: Object -> Parser Said
written review = do
    body <- review .: "body"
    inline <-
        review .: "comments"
            >>= nodesOf (\o -> (,) <$> o .:? "lastEditedAt" <*> o .: "body")
    author <- authorOf review
    at <- review .: "submittedAt"
    edited <- review .:? "lastEditedAt"
    pure
        Said
            { author
            , at
            , edited = maximum (edited : map fst inline)
            , texts = [body | not (Text.null (Text.strip body))] <> map snd inline
            }

{- | The comments touched last, after the time the first of them was when
others were left out: those were not touched since.
-}
commentsPage :: Object -> Parser (Maybe UTCTime, [Said])
commentsPage connection = do
    older <- hasMore "hasPreviousPage" connection
    comments <- nodesOf (\o -> (,) <$> o .: "updatedAt" <*> comment o) connection
    case (older, NonEmpty.nonEmpty (map fst comments)) of
        (False, _) -> pure (Nothing, map snd comments)
        (True, Just times) -> pure (Just (minimum times), map snd comments)
        (True, Nothing) -> fail "a page with no comments says there are others"
  where
    comment o =
        Said
            <$> authorOf o
            <*> o .: "createdAt"
            <*> o .:? "lastEditedAt"
            <*> (pure <$> o .: "body")

shaAt :: Key -> Object -> Parser Sha
shaAt key o = o .: key >>= named "commit sha" parseSha

authorOf :: Object -> Parser (Maybe Login)
authorOf o = o .:? "author" >>= traverse (fmap Login . (.: "login"))

-- | The checks of a commit or a PR: a null rollup is one where nothing ran.
rollup :: Object -> Parser [Reported]
rollup o =
    o .: "statusCheckRollup"
        >>= maybe (pure []) (\checks -> checks .: "contexts" >>= wholePage reported)

reported :: Object -> Parser Reported
reported check =
    check .: "__typename" >>= \case
        "CheckRun" -> do
            suite <- check .: "checkSuite"
            app <- optionalIn "app" "databaseId" suite
            event <- optionalIn "workflowRun" "event" suite
            workflow <-
                suite .:? "workflowRun"
                    >>= traverse (objectAt ["workflow"] >=> (.: "name"))
            Reported
                <$> check .: "name"
                <*> pure CheckRun {app, workflow, event}
                <*> check .:? "startedAt"
                <*> (check .: "status" >>= runOutcome)
        "StatusContext" ->
            Reported
                <$> check .: "context"
                <*> pure CommitStatus
                <*> (Just <$> check .: "createdAt")
                <*> (check .: "state" >>= statusOutcome)
        other -> unknownCase "kind of check" other
  where
    runOutcome status
        | status == "COMPLETED" = check .: "conclusion" >>= conclusionOutcome
        | status `elem` ["REQUESTED", "QUEUED", "IN_PROGRESS", "WAITING", "PENDING"] =
            pure Unfinished
        | otherwise = unknownCase "check status" status

{- | GitHub's documented passing set is success, neutral and skipped. A stale
run is one GitHub gave up on: like a cancelled one, only a rerun helps.
-}
conclusionOutcome :: Text -> Parser Outcome
conclusionOutcome conclusion
    | conclusion `elem` ["SUCCESS", "NEUTRAL", "SKIPPED"] = pure Passed
    | conclusion `elem` ["CANCELLED", "STALE"] = pure Cancelled
    | conclusion `elem` ["FAILURE", "TIMED_OUT", "STARTUP_FAILURE", "ACTION_REQUIRED"] =
        pure Failed
    | otherwise = unknownCase "check conclusion" conclusion

statusOutcome :: Text -> Parser Outcome
statusOutcome = \case
    "SUCCESS" -> pure Passed
    "EXPECTED" -> pure Unfinished
    "PENDING" -> pure Unfinished
    "FAILURE" -> pure Failed
    "ERROR" -> pure Failed
    other -> unknownCase "commit status" other

-- * Pages

nodesOf :: (Object -> Parser a) -> Object -> Parser [a]
nodesOf node connection = connection .: "nodes" >>= traverse node

-- | Every node of a connection that must fit in one page.
wholePage :: (Object -> Parser a) -> Object -> Parser [a]
wholePage node connection = do
    more <- hasMore "hasNextPage" connection
    when more (fail "a list is longer than one page")
    nodesOf node connection

-- | Whether the list goes on past this side of the page.
hasMore :: Key -> Object -> Parser Bool
hasMore side connection = objectAt ["pageInfo"] connection >>= (.: side)
