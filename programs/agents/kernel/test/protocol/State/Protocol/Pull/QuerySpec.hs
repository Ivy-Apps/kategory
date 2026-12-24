{- | The query for a repository's PRs, and its reply read back. The replies
have the shape GitHub gave on 2026-12-24, with invented names.
-}
module State.Protocol.Pull.QuerySpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Hedgehog (Gen, assert, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.GraphQl (GraphQl (..), Variable (..))
import State.Protocol.Pull
import State.Protocol.Pull.Query
import State.Protocol.PullGen (
    agent,
    approvedSha,
    approver,
    at,
    headSha,
    mainSha,
    someone,
 )
import State.Protocol.PullGen qualified as PullGen
import State.Step.Artifact (Branch (..), Repo (..), Sha (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Pull.Query" $ do
    describe "the query" $ do
        it "asks for each PR by its number, 50 at most in one request" $ do
            let queries = pullsQueries (Repo "acme" "api") (1 :| [2 .. 120])
            fmap (length . (.numbers)) queries `shouldBe` 50 :| [50, 20]
            foldMap (NonEmpty.toList . (.numbers)) queries `shouldBe` [1 .. 120]
            for_ queries $ \query ->
                Text.count ": pullRequest(number: " query.request.document
                    `shouldBe` length query.numbers
        it "names the repository in variables" $
            (NonEmpty.head (pullsQueries (Repo "acme" "api") (7 :| []))).request.variables
                `shouldBe` [("owner", StringVariable "acme"), ("name", StringVariable "api")]

    describe "the reply" $ do
        it
            "reads the repository: the asker, the checks both kinds of rule require, main's own"
            $ (fst <$> readOne openPull)
                `shouldBe` Right
                    RepoFacts
                        { viewer = agent
                        , defaultBranch = Branch "main"
                        , required = [Required "ci-ok" (Just 15368), Required "legacy" Nothing]
                        , mainHead = mainSha
                        , mainChecks = [ciRun Passed]
                        }
        it "reads an open PR" $
            stageOf openPull
                `shouldBe` Right
                    ( UpForMerge
                        OpenFacts
                            { mergeability = Mergeable
                            , checks =
                                [ ciRun Passed
                                , Reported "deploy" CommitStatus (Just (at 60)) Unfinished
                                ]
                            , opinions = [Opinion (Just approver) Approves (at 100) (Just approvedSha)]
                            , said =
                                [ Said
                                    (Just approver)
                                    (at 100)
                                    Nothing
                                    ["Nice.", "Rename this?"]
                                , Said (Just agent) (at 110) Nothing ["Done."]
                                , Said Nothing (at 40) (Just (at 45)) ["Hello"]
                                ]
                            , saidSince = Nothing
                            , cutReviews = []
                            , pushes = [(agent, at 50)]
                            , baseChanged = Just (at 30)
                            }
                    )
        it "reads a merged PR though its mergeability is unknown" $
            stageOf
                (with ["state" .= t "MERGED", "mergedAt" .= at 300, "mergeable" .= t "UNKNOWN"])
                `shouldBe` Right (MergedAt (at 300))
        it
            "reads a closed PR, a draft and one on another base, though nobody knows if they merge"
            $ map
                (stageOf . with . (("mergeable" .= t "UNKNOWN") :))
                [["state" .= t "CLOSED"], ["isDraft" .= True], ["baseRefName" .= t "epic/x"]]
                `shouldBe` [Right ClosedUnmerged, Right InDraft, Right (BasedOn (Branch "epic/x"))]
        it "refuses an open PR whose mergeability GitHub has not computed" $
            stageOf (with ["mergeable" .= t "UNKNOWN"]) `shouldSatisfy` isLeft
        it "reads a commit nothing ran on as one with no checks" $
            fmap checksOf (stageOf (with ["statusCheckRollup" .= Null]))
                `shouldBe` Right (Just [])
        it "refuses a further page of reviews, of checks or of rules" $ do
            stageOf (with ["latestOpinionatedReviews" .= cut "hasNextPage" [approval]])
                `shouldSatisfy` isLeft
            stageOf
                (with ["statusCheckRollup" .= object ["contexts" .= cut "hasNextPage" [ciNode]]])
                `shouldSatisfy` isLeft
            parsePulls
                (7 :| [])
                (reply (repository (cut "hasNextPage" []) [("p7", openPull)]))
                `shouldSatisfy` isLeft
        it "says up to when the comments left out were touched" $
            fmap
                sinceOf
                (stageOf (with ["comments" .= cut "hasPreviousPage" [comment 90, comment 80]]))
                `shouldBe` Right (Just (at 85))
        it "names the author of each review left out, as far as GitHub names them" $ do
            let cutTo total authors =
                    cutOf <$> stageOf (with (reviewsCut total authors [approvalWords]))
            cutTo 1 ["ana"] `shouldBe` Right (Just [])
            cutTo 3 ["bob", "eve", "ana"]
                `shouldBe` Right (Just [Just someone, Just (Login "eve")])
            cutTo 3 ["bob"] `shouldBe` Right (Just [Just someone, Nothing])
        it "names the author of a review with more inline comments than a page" $
            fmap
                cutOf
                ( stageOf
                    ( with
                        (reviews [reviewNode "ana" 100 "" (cut "hasNextPage" [inlineAt 100 "Hm."])])
                    )
                )
                `shouldBe` Right (Just [Just approver])
        it "blocks an approved PR when a review of the approver was left out" $ do
            let withOlder who =
                    stateOf
                        (with (reviewsCut 3 [who, "ana", "acme-agent"] [approvalWords, agentReply]))
            withOlder "ana" `shouldBe` Right Commented
            withOlder "bob" `shouldBe` Right ChecksRunning
        it "blocks a PR whose approver edited an inline comment after the approval" $ do
            let editedAt seconds =
                    with
                        ( reviews
                            [reviewNode "ana" 100 "" (page [inlineAt seconds "Do not merge."]), agentReply]
                        )
            stateOf (editedAt 120) `shouldBe` Right Commented
            stateOf (editedAt 105) `shouldBe` Right ChecksRunning
        it "blocks an approved PR when a left out comment may be edited since" $ do
            let oldest = editedComment 10 120
            stateOf (with ["comments" .= cut "hasPreviousPage" [oldest]])
                `shouldBe` Right Commented
        it "takes a bare approval as no words" $
            fmap
                saidOf
                ( stageOf
                    (with (reviews [review "ana" 100 "" []] <> ["comments" .= page []]))
                )
                `shouldBe` Right (Just [])
        it "maps every value GitHub documents for a check, and refuses another" $ do
            let run state conclusion =
                    checksOutcome
                        (object (["status" .= t state, "conclusion" .= conclusion] <> ciFields))
            map (run "COMPLETED" . String) ["SUCCESS", "NEUTRAL", "SKIPPED"]
                `shouldBe` replicate 3 (Just [Passed])
            map (run "COMPLETED" . String) ["CANCELLED", "STALE"]
                `shouldBe` replicate 2 (Just [Cancelled])
            map
                (run "COMPLETED" . String)
                ["FAILURE", "TIMED_OUT", "STARTUP_FAILURE", "ACTION_REQUIRED"]
                `shouldBe` replicate 4 (Just [Failed])
            map (`run` Null) ["REQUESTED", "QUEUED", "IN_PROGRESS", "WAITING", "PENDING"]
                `shouldBe` replicate 5 (Just [Unfinished])
            [run "COMPLETED" (String "NEW"), run "NEW" Null, run "COMPLETED" Null]
                `shouldBe` [Nothing, Nothing, Nothing]
            map
                (checksOutcome . status)
                ["SUCCESS", "EXPECTED", "PENDING", "FAILURE", "ERROR", "NEW"]
                `shouldBe` [ Just [Passed]
                           , Just [Unfinished]
                           , Just [Unfinished]
                           , Just [Failed]
                           , Just [Failed]
                           , Nothing
                           ]

    describe "an error in the reply" $ do
        it "NOT_FOUND on a PR leaves that one out" $
            fmap
                pullsOf
                ( parsePulls
                    (7 :| [9])
                    ( failing
                        [notFound ["repository", "p9"]]
                        (repository someRules [("p7", openPull), ("p9", Null)])
                    )
                )
                `shouldBe` Right [(7, True), (9, False)]
        it "NOT_FOUND on the repository is no repository" $
            parsePulls (7 :| []) (failing [notFound ["repository"]] Null)
                `shouldBe` Right RepoNotFound
        it "is needed for a null: one without is refused" $ do
            parsePulls (7 :| []) (reply Null) `shouldSatisfy` isLeft
            parsePulls (7 :| []) (reply (repository someRules [("p7", Null)]))
                `shouldSatisfy` isLeft
        it "of any other kind or place never gives a value" . hedgehog $ do
            bad <- forAll genOtherError
            known <-
                forAll (Gen.list (Range.linear 0 2) (pure (notFound ["repository", "p9"])))
            errors <- forAll (Gen.shuffle (bad : known))
            let whole = repository someRules [("p7", openPull), ("p9", Null)]
            assert (isLeft (parsePulls (7 :| [9]) (failing errors whole)))

genOtherError :: Gen Value
genOtherError =
    Gen.choice
        [ failure
            <$> Gen.element ["FORBIDDEN", "RATE_LIMITED", "SERVICE_UNAVAILABLE"]
            <*> anywhere
        , notFound
            <$> Gen.element
                [["viewer"], ["repository", "p7", "reviews"], ["repository", "p8"], []]
        , pure (object ["message" .= t "API rate limit exceeded"])
        , (\path -> object ["message" .= t "timeout", "path" .= path]) <$> anywhere
        ]
  where
    anywhere =
        Gen.element
            [["repository"], ["repository", "p7"], ["repository", "p9"], ["viewer"]]

-- * Reading back

readOne :: Value -> Either String (RepoFacts, [(Bool, Stage)])
readOne node =
    parsePulls (7 :| []) (reply (repository someRules [("p7", node)])) >>= \case
        RepoNotFound -> Left "no repository"
        PullsRead facts pulls -> Right (facts, [(pr.head == headSha, pr.stage) | (_, Just pr) <- pulls])

stageOf :: Value -> Either String Stage
stageOf node =
    readOne node >>= \case
        (_, [(True, stage)]) -> Right stage
        other -> Left (show other)

pullsOf :: PullsReply -> [(Integer, Bool)]
pullsOf = \case
    RepoNotFound -> []
    PullsRead _ pulls -> [(toInteger number, isJust found) | (number, found) <- pulls]

-- | Where the PR stands with nobody at work on it.
stateOf :: Value -> Either String PullState
stateOf node = do
    (facts, _) <- readOne node
    stage <- stageOf node
    pure $ case gates (Approver approver) facts (PullGen.pull stage) of
        Settled state -> state
        NeedsOwner green -> settle green NobodyAtWork

sinceOf :: Stage -> Maybe UTCTime
sinceOf = \case
    UpForMerge facts -> facts.saidSince
    _ -> Nothing

cutOf :: Stage -> Maybe [Maybe Login]
cutOf = \case
    UpForMerge facts -> Just facts.cutReviews
    _ -> Nothing

saidOf :: Stage -> Maybe [Said]
saidOf = \case
    UpForMerge facts -> Just facts.said
    _ -> Nothing

checksOf :: Stage -> Maybe [Reported]
checksOf = \case
    UpForMerge facts -> Just facts.checks
    _ -> Nothing

checksOutcome :: Value -> Maybe [Outcome]
checksOutcome node =
    either (const Nothing) (fmap (map (.outcome)) . checksOf) $
        stageOf (with ["statusCheckRollup" .= object ["contexts" .= page [node]]])

ciRun :: Outcome -> Reported
ciRun = PullGen.check "ci-ok"

-- * The reply GitHub gives

reply :: Value -> Value
reply repo = object ["data" .= answer repo]

failing :: [Value] -> Value -> Value
failing errors repo = object ["data" .= answer repo, "errors" .= errors]

answer :: Value -> Value
answer repo = object ["viewer" .= login "acme-agent", "repository" .= repo]

notFound :: [Text] -> Value
notFound = failure "NOT_FOUND"

failure :: Text -> [Text] -> Value
failure kind path = object ["type" .= kind, "path" .= path, "message" .= t "Could not resolve"]

repository :: Value -> [(Text, Value)] -> Value
repository rules pulls =
    object
        ( ("defaultBranchRef" .= main)
            : [Key.fromText name .= node | (name, node) <- pulls]
        )
  where
    main =
        object
            [ "name" .= t "main"
            , "refUpdateRule" .= object ["requiredStatusCheckContexts" .= [t "legacy"]]
            , "rules" .= rules
            , "target"
                .= object
                    [ "oid" .= shaOf mainSha
                    , "statusCheckRollup" .= object ["contexts" .= page [ciNode]]
                    ]
            ]

someRules :: Value
someRules =
    page
        [ object
            [ "type" .= t "REQUIRED_STATUS_CHECKS"
            , "parameters"
                .= object
                    [ "requiredStatusChecks"
                        .= [object ["context" .= t "ci-ok", "integrationId" .= Number 15368]]
                    ]
            ]
        , object ["type" .= t "DELETION", "parameters" .= Null]
        ]

openPull :: Value
openPull = with []

-- | An open, approved PR, with these fields instead.
with :: [Pair] -> Value
with changed = object (fields <> changed)
  where
    fields =
        [ "state" .= t "OPEN"
        , "isDraft" .= False
        , "baseRefName" .= t "main"
        , "headRefOid" .= shaOf headSha
        , "mergeable" .= t "MERGEABLE"
        , "mergedAt" .= Null
        , "statusCheckRollup" .= object ["contexts" .= page [ciNode, status "PENDING"]]
        , "latestOpinionatedReviews" .= page [approval]
        , "comments" .= page [comment 40]
        , "timelineItems" .= object ["nodes" .= [object ["createdAt" .= at 30]]]
        , "commits"
            .= object
                [ "nodes"
                    .= [ object
                            ["commit" .= object ["checkSuites" .= object ["nodes" .= [suite, unpushed]]]]
                       ]
                ]
        ]
            <> reviews [approvalWords, agentReply]
    suite =
        object ["createdAt" .= at 50, "push" .= object ["pusher" .= login "acme-agent"]]
    unpushed = object ["createdAt" .= at 51, "push" .= Null]

approval :: Value
approval =
    object
        [ "author" .= login "ana"
        , "submittedAt" .= at 100
        , "state" .= t "APPROVED"
        , "commit" .= object ["oid" .= shaOf approvedSha]
        ]

-- | The approval again, as the list of reviews has it, and the agents' reply in its thread.
approvalWords, agentReply :: Value
approvalWords = review "ana" 100 "Nice." ["Rename this?"]
agentReply = review "acme-agent" 110 "" ["Done."]

-- | The PR's reviews, all of them.
reviews :: [Value] -> [Pair]
reviews nodes = reviewsCut (length nodes) [] nodes

-- | The newest of this many reviews, and the authors GitHub names from the oldest on.
reviewsCut :: Int -> [Text] -> [Value] -> [Pair]
reviewsCut total authors newest =
    [ "reviews" .= object ["totalCount" .= total, "nodes" .= newest]
    , "reviewers"
        .= object ["nodes" .= [object ["author" .= login who] | who <- authors]]
    ]

review :: Text -> Integer -> Text -> [Text] -> Value
review who seconds body inline =
    reviewNode
        who
        seconds
        body
        (page [object ["body" .= words', "lastEditedAt" .= Null] | words' <- inline])

-- | An inline comment, edited then.
inlineAt :: Integer -> Text -> Value
inlineAt seconds body = object ["body" .= body, "lastEditedAt" .= at seconds]

reviewNode :: Text -> Integer -> Text -> Value -> Value
reviewNode who seconds body inline =
    object
        [ "author" .= login who
        , "submittedAt" .= at seconds
        , "lastEditedAt" .= Null
        , "body" .= body
        , "comments" .= inline
        ]

-- | A comment of an account since deleted, edited once.
comment :: Integer -> Value
comment seconds = editedComment seconds (seconds + 5)

editedComment :: Integer -> Integer -> Value
editedComment seconds edited =
    object
        [ "author" .= Null
        , "createdAt" .= at seconds
        , "updatedAt" .= at edited
        , "lastEditedAt" .= at edited
        , "body" .= t "Hello"
        ]

ciNode :: Value
ciNode = object (["status" .= t "COMPLETED", "conclusion" .= t "SUCCESS"] <> ciFields)

ciFields :: [Pair]
ciFields =
    [ "__typename" .= t "CheckRun"
    , "name" .= t "ci-ok"
    , "startedAt" .= at 60
    , "checkSuite"
        .= object
            [ "app" .= object ["databaseId" .= Number 15368]
            , "workflowRun"
                .= object ["event" .= t "pull_request", "workflow" .= object ["name" .= t "Check"]]
            ]
    ]

status :: Text -> Value
status state =
    object
        [ "__typename" .= t "StatusContext"
        , "context" .= t "deploy"
        , "state" .= state
        , "createdAt" .= at 60
        ]

-- | A whole list.
page :: [Value] -> Value
page = paged []

-- | A page that says there are more on this side.
cut :: Text -> [Value] -> Value
cut side = paged [side]

paged :: [Text] -> [Value] -> Value
paged more nodes =
    object
        [ "pageInfo"
            .= object
                [ Key.fromText side .= (side `elem` more)
                | side <- ["hasNextPage", "hasPreviousPage"]
                ]
        , "nodes" .= nodes
        ]

login :: Text -> Value
login who = object ["login" .= who]

shaOf :: Sha -> Text
shaOf (Sha raw) = raw

-- | A literal in JSON.
t :: Text -> Text
t = id
