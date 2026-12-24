{- | The pull requests of one repository, read from GitHub in one GraphQL
query: its document, and its reply as "State.Protocol.Pull" facts. A reply
that is partial or not understood is 'Left', never a guess.
-}
module State.Protocol.Pull.Query (
    PullsQuery (..),
    pullsQueries,
    PullsReply (..),
    parsePulls,
) where

import Control.Monad (when, (>=>))
import Data.Aeson (Object, Value (String))
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Traversable (for)
import Numeric.Natural (Natural)
import State.GraphQl (
    ErrorType (..),
    GraphQl (..),
    OptionalError (..),
    objectAt,
    optionalErrors,
    repoVariables,
 )
import State.Protocol.Pull
import State.Show (tshow)
import State.Step.Artifact (
    Branch (..),
    Repo,
    named,
    parseSha,
    unknownCase,
 )

-- * The query

-- | One request, and the PRs it asks for: 'parsePulls' takes both.
data PullsQuery = PullsQuery {numbers :: NonEmpty Natural, request :: GraphQl}
    deriving stock (Eq, Show)

{- | The queries that read these PRs, 50 in each: GitHub stops a query at 10
seconds, and 50 took 3.4 on 2026-12-24. They cost 19 points of the 5000 an
hour: a list in each node of a list is the dear part, so reviews alone have one.
-}
pullsQueries :: Repo -> NonEmpty Natural -> NonEmpty PullsQuery
pullsQueries repo (first :| rest) =
    PullsQuery batch (GraphQl (pullsDocument batch) (repoVariables repo))
        :| foldMap (toList . pullsQueries repo) (NonEmpty.nonEmpty later)
  where
    batch = first :| now
    (now, later) = splitAt 49 rest

{- | One alias per PR. A page that GitHub cuts short says so: 'parsePulls'
refuses it, or marks from when the words are known.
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
               , "  state isDraft baseRefName headRefOid mergeable mergedAt"
               , "  statusCheckRollup { ...Rollup }"
               , "  latestOpinionatedReviews(first: 50, writersOnly: true) { pageInfo { hasNextPage } nodes { author { login } state submittedAt commit { oid } } }"
               , "  reviews(last: 30, states: [COMMENTED, APPROVED, CHANGES_REQUESTED, DISMISSED]) { pageInfo { hasPreviousPage } nodes {"
               , "    author { login } submittedAt lastEditedAt body comments(first: 20) { totalCount nodes { body } } } }"
               , "  comments(last: 50) { pageInfo { hasPreviousPage } nodes { author { login } createdAt lastEditedAt body } }"
               , "  timelineItems(last: 1, itemTypes: [BASE_REF_CHANGED_EVENT, AUTOMATIC_BASE_CHANGE_SUCCEEDED_EVENT]) {"
               , "    nodes { ... on BaseRefChangedEvent { createdAt } ... on AutomaticBaseChangeSucceededEvent { createdAt } } }"
               , "  commits(last: 1) { nodes { commit { checkSuites(first: 10) { nodes { createdAt push { pusher { login } } } } } } }"
               , "}"
               , "fragment Rollup on StatusCheckRollup { contexts(first: 100) { pageInfo { hasNextPage } nodes {"
               , "  __typename"
               , "  ... on CheckRun { name status conclusion startedAt checkSuite { app { databaseId } workflowRun { event workflow { name } } } }"
               , "  ... on StatusContext { context state createdAt } } } }"
               ]

alias :: Natural -> Text
alias number = "p" <> tshow number

-- * The reply

data PullsReply
    = -- | GitHub shows this account no such repository.
      RepoNotFound
    | -- | Each PR asked for, in order: 'Nothing' for a number GitHub knows no PR by.
      PullsRead RepoFacts [(Natural, Maybe PullFacts)]
    deriving stock (Eq, Show)

-- | The reply to the query for these PRs.
parsePulls :: NonEmpty Natural -> Value -> Either String PullsReply
parsePulls numbers value = do
    missing <- traverse notFound =<< optionalErrors [["repository"]] value
    flip parseEither value . withObject "reply" $ \reply ->
        if [String "repository"] `elem` missing
            then pure RepoNotFound
            else do
                login <- objectAt ["data", "viewer"] reply >>= (.: "login")
                repo <- objectAt ["data", "repository"] reply
                facts <- repoFacts (Login login) repo
                PullsRead facts
                    <$> for (toList numbers) (\number -> (number,) <$> pullAt missing facts repo number)
  where
    notFound failed
        | failed.kind == Just (ErrorType "NOT_FOUND") && failed.path `elem` sources =
            Right failed.path
        | otherwise =
            Left ("GitHub failed at " <> show failed.path <> ": " <> show failed.kind)
    sources = [String "repository"] : map aliasPath (toList numbers)
    aliasPath number = [String "repository", String (alias number)]
    pullAt missing facts repo number
        | aliasPath number `elem` missing = pure Nothing
        | otherwise =
            Just <$> (objectAt [alias number] repo >>= pullFacts facts.defaultBranch)

repoFacts :: Login -> Object -> Parser RepoFacts
repoFacts viewer repo = do
    main <- objectAt ["defaultBranchRef"] repo
    classic <-
        main .:? "refUpdateRule"
            >>= maybe (pure Nothing) (.:? "requiredStatusCheckContexts")
    rules <- main .: "rules" >>= wholePage requiredBy
    RepoFacts viewer . Branch
        <$> main .: "name"
        <*> pure
            (concat rules <> [Required name Nothing | name <- maybe [] catMaybes classic])
        <*> (target main >>= (.: "oid") >>= named "commit sha" parseSha)
        <*> (target main >>= rollup)
  where
    target = objectAt ["target"]
    requiredBy rule =
        rule .: "type" >>= \case
            "REQUIRED_STATUS_CHECKS" ->
                rule .: "parameters" >>= (.: "requiredStatusChecks") >>= traverse required
            (_ :: Text) -> pure []
    required check = Required <$> check .: "context" <*> check .:? "integrationId"

{- | A PR's facts, as far as its stage asks: a merged PR's mergeability always
reads @UNKNOWN@, and its long list of checks is nobody's concern.
-}
pullFacts :: Branch -> Object -> Parser PullFacts
pullFacts main pull =
    PullFacts
        <$> (pull .: "headRefOid" >>= named "commit sha" parseSha)
        <*> (pull .: "state" >>= stage)
  where
    stage = \case
        "MERGED" -> MergedAt <$> pull .: "mergedAt"
        "CLOSED" -> pure ClosedUnmerged
        "OPEN" -> do
            base <- Branch <$> pull .: "baseRefName"
            draft <- pull .: "isDraft"
            case (base == main, draft) of
                (False, _) -> pure (BasedOn base)
                (True, True) -> pure InDraft
                (True, False) -> UpForMerge <$> openFacts pull
        other -> unknownCase "PR state" other

openFacts :: Object -> Parser OpenFacts
openFacts pull = do
    mergeability <- pull .: "mergeable" >>= mergeabilityOf
    checks <- rollup pull
    opinions <-
        catMaybes <$> (pull .: "latestOpinionatedReviews" >>= wholePage opinion)
    (reviewsSince, reviews) <- pull .: "reviews" >>= lastPage written
    (commentsSince, comments) <- pull .: "comments" >>= lastPage comment
    changes <- pull .: "timelineItems" >>= nodesOf (.: "createdAt")
    commits <- pull .: "commits" >>= nodesOf (objectAt ["commit"])
    suites <- concat <$> traverse suitesOf commits
    pure
        OpenFacts
            { mergeability
            , checks
            , opinions
            , said = filter (not . null . (.texts)) reviews <> comments
            , saidSince =
                maximum (reviewsSince : commentsSince : map Just (wordsUnread opinions reviews))
            , pushes = catMaybes suites
            , baseChanged = maximum <$> NonEmpty.nonEmpty changes
            }
  where
    -- Its words are in the page of reviews, unless that was cut before it.
    wordsUnread opinions reviews = filter (`notElem` map (.at) reviews) (map (.at) opinions)
    mergeabilityOf = \case
        "MERGEABLE" -> pure Mergeable
        "CONFLICTING" -> pure Conflicted
        "UNKNOWN" -> fail "GitHub has not computed yet whether the PR merges"
        other -> unknownCase "mergeability" other
    comment o =
        Said
            <$> authorOf o
            <*> o .: "createdAt"
            <*> o .:? "lastEditedAt"
            <*> (pure <$> o .: "body")
    suitesOf commit = commit .:? "checkSuites" >>= maybe (pure []) (nodesOf push)
    push suite = do
        at <- suite .: "createdAt"
        pusher <- suite .:? "push" >>= maybe (pure Nothing) (.:? "pusher")
        for pusher (\who -> (,at) . Login <$> who .: "login")

-- | An opinion: none when it was dismissed.
opinion :: Object -> Parser (Maybe Opinion)
opinion review = do
    author <- authorOf review
    at <- review .: "submittedAt"
    commit <-
        review .:? "commit"
            >>= traverse (\c -> c .: "oid" >>= named "commit sha" parseSha)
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
    comments <- review .: "comments"
    inline <- nodesOf (.: "body") comments
    total <- comments .: "totalCount"
    let left = total - length inline
    author <- authorOf review
    at <- review .: "submittedAt"
    edited <- review .:? "lastEditedAt"
    pure
        Said
            { author
            , at
            , edited
            , texts =
                [body | not (Text.null (Text.strip body))]
                    <> inline
                    <> [tshow left <> " more inline comments, not read" | left > 0]
            }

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
            app <- suite .:? "app" >>= maybe (pure Nothing) (.:? "databaseId")
            run <- suite .:? "workflowRun"
            event <- maybe (pure Nothing) (.:? "event") run
            workflow <- for run (objectAt ["workflow"] >=> (.: "name"))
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
    more <- objectAt ["pageInfo"] connection >>= (.: "hasNextPage")
    when more (fail "a list is longer than one page")
    nodesOf node connection

{- | The newest words of a list, after the time of the oldest of them when older
ones were left out.
-}
lastPage :: (Object -> Parser Said) -> Object -> Parser (Maybe UTCTime, [Said])
lastPage node connection = do
    older <- objectAt ["pageInfo"] connection >>= (.: "hasPreviousPage")
    said <- nodesOf node connection
    case (older, NonEmpty.nonEmpty (map (.at) said)) of
        (False, _) -> pure (Nothing, said)
        (True, Just times) -> pure (Just (minimum times), said)
        (True, Nothing) -> fail "a page with no words says there are older ones"
