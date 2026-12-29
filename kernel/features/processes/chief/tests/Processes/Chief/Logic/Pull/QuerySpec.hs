{- | The query for a repository's PRs, and its reply read back. The replies
have the shape GitHub gave on 2026-12-24, with invented names.
-}
module Processes.Chief.Logic.Pull.QuerySpec (spec) where

import Control.Monad ((>=>))
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Hedgehog (Gen, assert, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull
import Processes.Chief.Logic.Pull.Query
import Processes.Chief.Testlib.PullGen (
    agent,
    approvedSha,
    approver,
    at,
    headSha,
    mainSha,
 )
import Processes.Chief.Testlib.PullGen qualified as PullGen
import Processes.Chief.Testlib.PullReply
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Stored.StepArtifact (Branch (..), Repo (..), shaText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.Pull.Query" $ do
    describe "the query" $ do
        it "asks for each PR by its number, 20 at most in one request" $ do
            let queries = pullsQueries (Repo "acme" "api") (1 :| [2 .. 120])
            fmap (length . (.numbers)) queries `shouldBe` 20 :| [20, 20, 20, 20, 20]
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
                            { branch = Branch "fix/a"
                            , mergeability = Barred ByRule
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
                            , pushes = [(agent, at 50)]
                            , baseChanged = Just (at 30)
                            , otherSuites = [at 51]
                            , committed = Just (at 20)
                            }
                    )
        it "reads a merged PR though its mergeability is unknown" $
            stageWith
                ["state" .= t "MERGED", "mergedAt" .= at 300, "mergeStateStatus" .= t "UNKNOWN"]
                `shouldBe` Right (MergedAt (at 300))
        it
            "reads a closed PR, a draft and one on another base, though nobody knows if they merge"
            $ map
                (stageWith . (("mergeStateStatus" .= t "UNKNOWN") :))
                [["state" .= t "CLOSED"], ["isDraft" .= True], ["baseRefName" .= t "epic/x"]]
                `shouldBe` [ Right ClosedUnmerged
                           , Right InDraft
                           , Right (BasedOn (Branch "epic/x") OpenThere)
                           ]
        it "reads a PR on another base as that, and whether it is over or a draft there" $
            map
                (stageWith . (["baseRefName" .= t "epic/x", "mergedAt" .= at 300] <>))
                [["state" .= t "MERGED"], ["state" .= t "CLOSED"], ["isDraft" .= True]]
                `shouldBe` map
                    (Right . BasedOn (Branch "epic/x"))
                    [OverThere, OverThere, DraftThere]
        it
            "tells of an unknown merge state for that item's PR alone, and refuses today's list whole"
            $ do
                let told parse =
                        parsedBy parse (7 :| [9]) [] $
                            repository someRules [("p7", inMergeState "UNKNOWN"), ("p9", mergedPull)]
                    mergedPull = with ["state" .= t "MERGED", "mergedAt" .= at 300]
                fmap answersOf (told parseItemPulls)
                    `shouldBe` Right
                        [ (7, NotToldYet)
                        , (9, Known (Told (PullGen.pull (MergedAt (at 300)))))
                        ]
                fmap answersOf (told parsePulls)
                    `shouldBe` Left "Error in $: GitHub has not computed yet whether the PR merges"
        it "reads a dismissed review as no opinion" $
            fmap
                opinionsOf
                ( stageWith
                    ["latestOpinionatedReviews" .= page [opinionNode "DISMISSED" PullGen.approval]]
                )
                `shouldBe` Right (Just [])
        it "reads a check of an app that has no workflows" $ do
            let scan = Reported "scan" (CheckRun (Just 9) Nothing Nothing) (Just (at 60)) Failed
            fmap
                checksOf
                ( stageWith
                    ["statusCheckRollup" .= rollup [runNode "COMPLETED" (Just "FAILURE") scan]]
                )
                `shouldBe` Right (Just [scan])
        it "maps every merge state GitHub gives an open PR" $
            map
                (fmap mergeabilityOf . stageOf . inMergeState)
                ["CLEAN", "UNSTABLE", "HAS_HOOKS", "DIRTY", "BEHIND", "BLOCKED"]
                `shouldBe` map
                    (Right . Just)
                    [Mergeable, Mergeable, Mergeable, Conflicted, Barred BehindMain, Barred ByRule]
        it "refuses an open PR whose merge state is not computed or new" $
            map (isLeft . stageOf . inMergeState) ["UNKNOWN", "NEW"] `shouldBe` [True, True]
        it "reads a commit nothing ran on as one with no checks" $
            fmap checksOf (stageWith ["statusCheckRollup" .= Null])
                `shouldBe` Right (Just [])
        it "refuses a further page of reviews, of checks or of rules" $ do
            stageWith
                [ "latestOpinionatedReviews"
                    .= cut "hasNextPage" [opinionNode "APPROVED" PullGen.approval]
                ]
                `shouldSatisfy` isLeft
            stageWith
                ["statusCheckRollup" .= object ["contexts" .= cut "hasNextPage" [ciNode]]]
                `shouldSatisfy` isLeft
            parsed (7 :| []) [] (repository (cut "hasNextPage" []) [("p7", openPull)])
                `shouldSatisfy` isLeft
        it
            "takes the head as pushed when its first suite saw it, or committed with no suite"
            $ do
                let awaited suites =
                        fmap (awaitedSince [PullGen.ciOk]) . openOf
                            <$> stageWith ["statusCheckRollup" .= Null, headCommit (Just (at 20)) suites]
                map awaited [[(Just agent, at 50), (Nothing, at 40)], []]
                    `shouldBe` [Right (Just (Just (at 40))), Right (Just (Just (at 20)))]
        it "says up to when the comments left out were touched" $
            fmap
                sinceOf
                ( stageWith
                    [ "comments"
                        .= cut
                            "hasPreviousPage"
                            [commentNode (ghostSaid 90 95), commentNode (ghostSaid 80 85)]
                    ]
                )
                `shouldBe` Right (Just (at 85))
        it "blocks a PR whose approver edited an inline comment after the approval" $ do
            let editedAt seconds =
                    with
                        [ reviews
                            [ reviewNode (Just approver) (at 100) "" [(Just (at seconds), "Do not merge.")]
                            , agentReply
                            ]
                        ]
            stateOf (editedAt 120) `shouldBe` Right (Commented (at 120))
            stateOf (editedAt 105) `shouldBe` Right ChecksRunning
        it "blocks an approved PR when a left out comment may be edited since" $ do
            let oldest = commentNode (ghostSaid 10 120)
            stateOf (with ["comments" .= cut "hasPreviousPage" [oldest]])
                `shouldBe` Right (Commented (at 120))
        it "takes a bare approval as no words" $
            fmap
                saidOf
                ( stageWith
                    [reviews [reviewNode (Just approver) (at 100) "" []], "comments" .= page []]
                )
                `shouldBe` Right (Just [])
        it "maps every value GitHub documents for a check, and refuses another" $ do
            let run state conclusion = checksOutcome (runNode state conclusion (ciRun Passed))
            map (run "COMPLETED" . Just) ["SUCCESS", "NEUTRAL", "SKIPPED"]
                `shouldBe` replicate 3 (Just [Passed])
            map (run "COMPLETED" . Just) ["CANCELLED", "STALE"]
                `shouldBe` replicate 2 (Just [Cancelled])
            map
                (run "COMPLETED" . Just)
                ["FAILURE", "TIMED_OUT", "STARTUP_FAILURE", "ACTION_REQUIRED"]
                `shouldBe` replicate 4 (Just [Failed])
            map (`run` Nothing) ["REQUESTED", "QUEUED", "IN_PROGRESS", "WAITING", "PENDING"]
                `shouldBe` replicate 5 (Just [Unfinished])
            [run "COMPLETED" (Just "NEW"), run "NEW" Nothing, run "COMPLETED" Nothing]
                `shouldBe` [Nothing, Nothing, Nothing]
            map
                (checksOutcome . (`statusNode` deploy))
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
                ( parsed
                    (7 :| [9])
                    [notFound ["repository", "p9"]]
                    (repository someRules [("p7", openPull), ("p9", Null)])
                )
                `shouldBe` Right [(7, True), (9, False)]
        it "NOT_FOUND on the repository is no repository" $
            parsed (7 :| []) [notFound ["repository"]] Null
                `shouldBe` Right RepoNotFound
        it "is needed for a null: one without is refused" $ do
            parsed (7 :| []) [] Null `shouldSatisfy` isLeft
            parsed (7 :| []) [] (repository someRules [("p7", Null)])
                `shouldSatisfy` isLeft
        it "of any other kind or place never gives a value" . hedgehog $ do
            bad <- forAll genOtherError
            known <-
                forAll (Gen.list (Range.linear 0 2) (pure (notFound ["repository", "p9"])))
            errors <- forAll (Gen.shuffle (bad : known))
            let whole = repository someRules [("p7", openPull), ("p9", Null)]
            assert (isLeft (parsed (7 :| [9]) errors whole))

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
    parsed (7 :| []) [] (repository someRules [("p7", node)]) >>= \case
        RepoNotFound -> Left "no repository"
        PullsRead facts pulls -> Right (facts, [(pr.head == headSha, pr.stage) | (_, Told pr) <- pulls])

stageOf :: Value -> Either String Stage
stageOf node =
    readOne node >>= \case
        (_, [(True, stage)]) -> Right stage
        other -> Left (show other)

-- | The stage of the open, approved PR with these fields instead.
stageWith :: [Pair] -> Either String Stage
stageWith = stageOf . with

pullsOf :: PullsReply PullAnswer -> [(Integer, Bool)]
pullsOf = \case
    RepoNotFound -> []
    PullsRead _ pulls -> [(toInteger number, found /= NotShown) | (number, found) <- pulls]

answersOf :: PullsReply answer -> [(Natural, answer)]
answersOf = \case
    RepoNotFound -> []
    PullsRead _ pulls -> pulls

-- | Where the PR stands with nobody at work on it.
stateOf :: Value -> Either String PullState
stateOf node = do
    (facts, _) <- readOne node
    stage <- stageOf node
    pure . PullGen.settled NobodyAtWork (Approver approver) facts . PullGen.pull $
        stage

sinceOf :: Stage -> Maybe UTCTime
sinceOf = openOf >=> (.saidSince)

opinionsOf :: Stage -> Maybe [Opinion]
opinionsOf = fmap (.opinions) . openOf

saidOf :: Stage -> Maybe [Said]
saidOf = fmap (.said) . openOf

mergeabilityOf :: Stage -> Maybe Mergeability
mergeabilityOf = fmap (.mergeability) . openOf

checksOf :: Stage -> Maybe [Reported]
checksOf = fmap (.checks) . openOf

openOf :: Stage -> Maybe OpenFacts
openOf = \case
    UpForMerge facts -> Just facts
    MergedAt _ -> Nothing
    ClosedUnmerged -> Nothing
    BasedOn _ _ -> Nothing
    InDraft -> Nothing

checksOutcome :: Value -> Maybe [Outcome]
checksOutcome node =
    either (const Nothing) (fmap (map (.outcome)) . checksOf) $
        stageWith ["statusCheckRollup" .= rollup [node]]

ciRun :: Outcome -> Reported
ciRun = PullGen.check "ci-ok"

-- * The reply GitHub gives

-- | What the query for these PRs reads of this repository, with these errors.
parsed ::
    NonEmpty Natural -> [Value] -> Value -> Either String (PullsReply PullAnswer)
parsed = parsedBy parsePulls

parsedBy ::
    (NonEmpty Natural -> Value -> Either String (PullsReply answer)) ->
    NonEmpty Natural ->
    [Value] ->
    Value ->
    Either String (PullsReply answer)
parsedBy parse numbers errors =
    parse numbers . reply query.request.document agent errors
  where
    query = NonEmpty.head (pullsQueries (Repo "acme" "api") numbers)

failure :: Text -> [Text] -> Value
failure kind path = object ["type" .= kind, "path" .= path, "message" .= t "Could not resolve"]

repository :: Value -> [(Text, Value)] -> Value
repository rules pulls =
    object
        ( ( "defaultBranchRef"
                .= mainRef (Branch "main") (Just ["legacy"]) rules mainSha (rollup [ciNode])
          )
            : [Key.fromText name .= node | (name, node) <- pulls]
        )

someRules :: Value
someRules =
    page
        [ requiredRule [PullGen.ciOk]
        , object ["type" .= t "DELETION", "parameters" .= Null]
        ]

openPull :: Value
openPull = with []

-- | An open PR in this @mergeStateStatus@.
inMergeState :: Text -> Value
inMergeState state = with ["mergeStateStatus" .= state]

-- | An open, approved PR, with these fields instead.
with :: [Pair] -> Value
with changed = object (fields <> changed)
  where
    fields =
        [ "state" .= t "OPEN"
        , "isDraft" .= False
        , "baseRefName" .= t "main"
        , "headRefName" .= t "fix/a"
        , "headRefOid" .= shaText headSha
        , "mergeStateStatus" .= t "BLOCKED"
        , "mergedAt" .= Null
        , "statusCheckRollup" .= rollup [ciNode, statusNode "PENDING" deploy]
        , "latestOpinionatedReviews" .= page [opinionNode "APPROVED" PullGen.approval]
        , "comments" .= page [commentNode (ghostSaid 40 45)]
        , basesChanged [at 30]
        , headCommit (Just (at 20)) [(Just agent, at 50), (Nothing, at 51)]
        , reviews [approvalWords, agentReply]
        ]

-- | The approval again, as the list of reviews has it, and the agents' reply in its thread.
approvalWords, agentReply :: Value
approvalWords = reviewNode (Just approver) (at 100) "Nice." [(Nothing, "Rename this?")]
agentReply = reviewNode (Just agent) (at 110) "" [(Nothing, "Done.")]

-- | A comment of an account since deleted, written and edited then.
ghostSaid :: Integer -> Integer -> Said
ghostSaid seconds edited = Said Nothing (at seconds) (Just (at edited)) ["Hello"]

ciNode :: Value
ciNode = runNode "COMPLETED" (Just "SUCCESS") (ciRun Passed)

deploy :: Reported
deploy = Reported "deploy" CommitStatus (Just (at 60)) Unfinished

-- | A literal in JSON.
t :: Text -> Text
t = id
