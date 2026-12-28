-- | The query for the open PRs of many repositories, and its reply read back.
module Processes.Chief.Logic.Pull.OpenPrsSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Pair)
import Data.Either (isLeft, isRight)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Pull (Outcome (..))
import Processes.Chief.Logic.Pull.OpenPrs
import Processes.Chief.Testlib.OpenPrsReply
import Processes.Chief.Testlib.PullGen (api, web)
import Shared.Github.GraphQl (GraphQl (..), Variable (..))
import Shared.Stored.StepArtifact (PrAddress (..), Repo (..))
import Shared.Testlib.JsonGen (genJson)
import Shared.Testlib.TaskGen (genRepo)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.Pull.OpenPrs" $ do
    describe "the query" $ do
        it "asks for all repositories in one request, each named in variables" $ do
            let query = openPrsQuery (api :| [web])
            Text.count ": repository(" query.document `shouldBe` 2
            map snd query.variables
                `shouldBe` map StringVariable ["acme", "api", "acme", "web"]
        it "declares and uses each variable it sends" $ do
            let query = openPrsQuery (api :| [web])
            [Text.count ("$" <> name) query.document | (name, _) <- query.variables]
                `shouldBe` [2, 2, 2, 2]
        it "gets the newest of the open PRs alone, and counts them all" $ do
            let query = openPrsQuery (pure api)
                open = [numbered number | number <- [2 .. newestAsked + 2]]
                all' =
                    [("CLOSED", numbered 1)]
                        <> map ("OPEN",) open
                        <> [("MERGED", numbered (newestAsked + 3))]
            map snd . toList
                <$> parseOpenPrs (pure api) (openPrsReply query [listedBy query all'])
                `shouldBe` Right [Right (OpenPrs (length open) (reverse (drop 1 open)))]

    describe "the reply" $ do
        it "reads each repository's open PRs, and how many there are" $
            answersTo ((api, Shown 71 [prNode []]) :| [(web, Shown 0 [])])
                `shouldBe` Right [Right (OpenPrs 71 [pr]), Right (OpenPrs 0 [])]
        it "takes a PR for Dependabot's by login and type together" $
            map
                (fmap (.author) . onePr . prNode . pure . ("author" .=))
                [ user "Bot" "dependabot"
                , user "User" "dependabot"
                , user "Bot" "acme-agent"
                , Null
                ]
                `shouldBe` map Right [Dependabot, SomeoneElse, SomeoneElse, SomeoneElse]
        it "maps every state GitHub documents for the checks, and none when nothing ran" $
            map
                (fmap (.checks) . onePr . prNode . pure . ("statusCheckRollup" .=) . rollupIn)
                [ Just "SUCCESS"
                , Just "EXPECTED"
                , Just "PENDING"
                , Just "FAILURE"
                , Just "ERROR"
                , Nothing
                ]
                `shouldBe` map
                    Right
                    [ Just Passed
                    , Just Unfinished
                    , Just Unfinished
                    , Just Failed
                    , Just Failed
                    , Nothing
                    ]
        it "does not read a repository with a checks state it does not know" $
            onePr (prNode ["statusCheckRollup" .= rollupIn (Just "NEW")])
                `shouldSatisfy` isLeft
        it "reads back any PRs of any repositories" . hedgehog $ do
            repos <-
                forAll . Gen.nonEmpty (Range.linear 1 5) $
                    (,) <$> genRepo <*> Gen.list (Range.linear 0 5) genPr
            answers <- evalEither (answersTo (fmap shown <$> repos))
            answers === [Right (OpenPrs (length prs) prs) | (_, prs) <- toList repos]

    describe "a failure" $ do
        it
            "NOT_FOUND on a repository is one GitHub does not show, and the others are read"
            $ answersTo ((api, Fails "NOT_FOUND" []) :| [(web, Shown 1 [prNode []])])
                `shouldBe` Right [Left RepoNotShown, Right (OpenPrs 1 [pr])]
        it "of any other kind or place fails its repository, and says where" $
            answersTo
                ( (api, Fails "FORBIDDEN" [])
                    :| [ (web, Fails "FORBIDDEN" ["pullRequests", "nodes"])
                       , (api, Fails "NOT_FOUND" ["pullRequests"])
                       ]
                )
                `shouldBe` Right
                    [ Left (Unread "GitHub failed: FORBIDDEN")
                    , Left (Unread "GitHub failed: pullRequests.nodes: FORBIDDEN")
                    , Left (Unread "GitHub failed: pullRequests: NOT_FOUND")
                    ]
        it "at no repository is an outage: no answer at all" $ do
            let limited = object ["errors" .= [object ["message" .= t "API rate limit exceeded"]]]
            parseOpenPrs (api :| []) limited `shouldSatisfy` isLeft
            parseOpenPrs (api :| []) (object ["data" .= Null]) `shouldSatisfy` isLeft
        it "of one repository changes no other's answer" . hedgehog $ do
            asked <-
                forAll (Gen.nonEmpty (Range.linear 1 12) ((,) <$> genRepo <*> genAnswer))
            together <- evalEither (answersTo asked)
            alone <- evalEither (traverse (answersTo . pure) (toList asked))
            cover 20 "some read, some not" (any isLeft together && any isRight together)
            together === concat alone

    describe "any JSON" $ do
        it "as the reply is refused, or answers for each repository" . hedgehog $ do
            value <- forAll (Gen.choice [genJson, repositoriesOf <$> genJson <*> genJson])
            let answered = parseOpenPrs (api :| [web]) value
            cover 10 "refused" (isLeft answered)
            cover 10 "answered" (isRight answered)
            for_ answered $ \answers -> fmap fst answers === api :| [web]
        it "in place of a field fails at most its own repository" . hedgehog $ do
            field <-
                forAll (Gen.element ["url", "title", "isDraft", "author", "statusCheckRollup"])
            json <- forAll genJson
            answers <-
                evalEither . answersTo $
                    (api, Shown 1 [prNode [Key.fromText field .= json]])
                        :| [(web, Shown 1 [prNode []])]
            cover 10 "refused" (any isLeft answers)
            drop 1 answers === [Right (OpenPrs 1 [pr])]

-- * GitHub

-- | What is read of GitHub's reply to the query for these repositories.
answersTo :: NonEmpty (Repo, Answer) -> Either String [Either NoPrs OpenPrs]
answersTo asked =
    map snd . toList
        <$> parseOpenPrs repos (openPrsReply (openPrsQuery repos) (snd <$> toList asked))
  where
    repos = fst <$> asked

-- | A reply that gives the two repositories asked for these values.
repositoriesOf :: Value -> Value -> Value
repositoriesOf one other =
    object
        [ "data"
            .= object (zipWith (.=) (Key.fromText <$> aliasesIn query) [one, other])
        ]
  where
    query = openPrsQuery (api :| [web])

-- | A repository that has these open PRs and no more.
shown :: [OpenPr] -> Answer
shown prs = Shown (length prs) (map nodeOf prs)

-- | The one PR of a repository that has this node alone.
onePr :: Value -> Either String OpenPr
onePr node =
    answersTo (pure (api, Shown 1 [node])) >>= \case
        [Right (OpenPrs 1 [only])] -> Right only
        other -> Left (show other)

-- | The node of 'pr', with these fields in place of its own.
prNode :: [Pair] -> Value
prNode fields = case (object fields, nodeOf pr) of
    (Object given, Object own) -> Object (given <> own)
    (_, own) -> own

-- * Samples

pr :: OpenPr
pr =
    OpenPr
        { address = PrAddress api 7
        , title = "Fix\tthe thing"
        , draft = False
        , author = SomeoneElse
        , checks = Just Passed
        }

numbered :: Natural -> OpenPr
numbered number = pr {address = PrAddress api number}

genPr :: Gen OpenPr
genPr =
    OpenPr
        <$> (PrAddress <$> genRepo <*> Gen.integral (Range.linear 1 100000))
        <*> genText
        <*> Gen.bool
        <*> Gen.enumBounded
        -- GitHub has no rollup state for cancelled.
        <*> Gen.maybe (Gen.element [Passed, Unfinished, Failed])

genAnswer :: Gen Answer
genAnswer =
    Gen.choice
        [ shown <$> Gen.list (Range.linear 0 3) genPr
        , Fails
            <$> Gen.element ["NOT_FOUND", "FORBIDDEN"]
            <*> Gen.element [[], ["pullRequests"], ["pullRequests", "nodes"]]
        , pure (Shown 1 [Null])
        ]

t :: Text -> Text
t = id
