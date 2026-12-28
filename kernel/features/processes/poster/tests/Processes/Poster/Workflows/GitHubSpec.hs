module Processes.Poster.Workflows.GitHubSpec (spec) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Facts.Review.Data.Stored.Finding (oneLine, rangeEnd, spanning)
import Facts.Review.Logic.Post (Body, PartFile (..), PartInline (..), parseBody)
import Facts.Review.Testlib.FindingGen (genLines, genPath, genReviewText)
import Facts.Review.Testlib.Fixtures (known, line, path)
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Poster.Logic.Ledger (Posted (..))
import Processes.Poster.Testlib.Fixtures (aSha, body, number, repo)
import Processes.Poster.Workflows.GitHub (
    Listing (..),
    Write (..),
    decodePosted,
    request,
 )
import Shared.Github.Rest (ApiPath (..))
import Shared.Stored.Login (Login (..))
import Shared.Stored.StepArtifact (nonBlankText, shaText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "request" $ do
        it "posts a review on the head as a COMMENT, its line comments on the new side" $
            requested (Review "Summary." [single, range])
                `shouldBe` ( ApiPath "repos/o/r/pulls/65/reviews"
                           , object
                                [ "commit_id" .= aShaText
                                , "event" .= ("COMMENT" :: Text)
                                , "body" .= ("Summary." :: Text)
                                , "comments"
                                    .= [ object
                                            [ "path" .= ("a.hs" :: Text)
                                            , "line" .= (4 :: Int)
                                            , "side" .= ("RIGHT" :: Text)
                                            , "body" .= ("one" :: Text)
                                            ]
                                       , object
                                            [ "path" .= ("a.hs" :: Text)
                                            , "line" .= (12 :: Int)
                                            , "side" .= ("RIGHT" :: Text)
                                            , "start_line" .= (10 :: Int)
                                            , "start_side" .= ("RIGHT" :: Text)
                                            , "body" .= ("range" :: Text)
                                            ]
                                       ]
                                ]
                           )
        it "sends no body for a bare review" $ do
            let (endpoint, payload) = requested (BareReview (single :| []))
            endpoint `shouldBe` ApiPath "repos/o/r/pulls/65/reviews"
            field "body" payload `shouldBe` Nothing
            length (lineComments payload) `shouldBe` 1
        it "posts a file-level comment on the comments endpoint, on the head" $
            (requested . FileComment) (PartFile (path "flake.nix") (body "Pin it."))
                `shouldBe` ( ApiPath "repos/o/r/pulls/65/comments"
                           , object
                                [ "commit_id" .= aShaText
                                , "path" .= ("flake.nix" :: Text)
                                , "body" .= ("Pin it." :: Text)
                                , "subject_type" .= ("file" :: Text)
                                ]
                           )
        it "makes every review a COMMENT on the head, a range with its start side" $ hedgehog $ do
            write <- forAll genWrite
            let (_, payload) = requested write
            field "commit_id" payload === Just (String aShaText)
            case write of
                FileComment _ -> field "event" payload === Nothing
                Review _ _ -> field "event" payload === Just "COMMENT"
                BareReview _ -> field "event" payload === Just "COMMENT"
            map (\c -> (field "side" c, field "start_side" c)) (lineComments payload)
                === map expectedSides (writeComments write)
    describe "decodePosted" $ do
        it "reads every page in order" $
            decodePosted
                ReviewList
                (pages [[post "octocat" "first"], [], [post "github-actions[bot]" "second"]])
                `shouldBe` Right
                    [ Posted (Login "octocat") aSha "first"
                    , Posted (Login "github-actions[bot]") aSha "second"
                    ]
        it "leaves out a post with no author or no commit" $
            decodePosted
                ReviewList
                ( pages
                    [
                        [ object ["user" .= Null, "commit_id" .= aShaText, "body" .= ("ghost" :: Text)]
                        , object ["user" .= login "octocat", "commit_id" .= Null, "body" .= ("x" :: Text)]
                        , post "octocat" "kept"
                        ]
                    ]
                )
                `shouldBe` Right [Posted (Login "octocat") aSha "kept"]
        it "refuses a list that is not slurped into pages" $
            decodePosted ReviewList (LBS.toStrict (encode [post "octocat" "flat"]))
                `shouldSatisfy` isLeft
        it
            "keeps a comment on the commit it was posted on after a push moved its commit_id"
            $ decodePosted
                CommentList
                ( pages
                    [
                        [ object
                            [ "user" .= login "octocat"
                            , "commit_id" .= pushedText
                            , "original_commit_id" .= aShaText
                            , "body" .= ("moved" :: Text)
                            ]
                        ]
                    ]
                )
                `shouldBe` Right [Posted (Login "octocat") aSha "moved"]

-- | The endpoint and payload of a write on the fixtures' pull request, at 'aSha'.
requested :: Write -> (ApiPath, Value)
requested = request repo number aSha

-- | A line comment is on the new side, and so is a range's start.
expectedSides :: PartInline -> (Maybe Value, Maybe Value)
expectedSides comment = (Just "RIGHT", "RIGHT" <$ rangeEnd comment.lines)

writeComments :: Write -> [PartInline]
writeComments = \case
    Review _ comments -> comments
    BareReview comments -> toList comments
    FileComment _ -> []

lineComments :: Value -> [Value]
lineComments payload = case field "comments" payload of
    Just (Array comments) -> toList comments
    _ -> []

field :: Text -> Value -> Maybe Value
field name = \case
    Object o -> KeyMap.lookup (Key.fromText name) o
    _ -> Nothing

genWrite :: Gen Write
genWrite =
    Gen.choice
        [ Review . nonBlankText
            <$> genReviewText
            <*> Gen.list (Range.linear 0 5) genInline
        , BareReview <$> Gen.nonEmpty (Range.linear 1 5) genInline
        , FileComment <$> (PartFile <$> genPath <*> genBody)
        ]

genInline :: Gen PartInline
genInline = PartInline <$> genPath <*> genLines <*> genBody

genBody :: Gen Body
genBody = known . parseBody . nonBlankText <$> genReviewText

-- | A list as @gh api --paginate --slurp@ prints it.
pages :: [[Value]] -> ByteString
pages = LBS.toStrict . encode

post :: Text -> Text -> Value
post author text = object ["user" .= login author, "commit_id" .= aShaText, "body" .= text]

login :: Text -> Value
login name = object ["login" .= name]

single, range :: PartInline
single = PartInline (path "a.hs") (oneLine (line 4)) (body "one")
range = PartInline (path "a.hs") (spanning (line 10) (line 12)) (body "range")

aShaText :: Text
aShaText = shaText aSha

-- | The head a push moved the pull request to, after 'aSha'.
pushedText :: Text
pushedText = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"
