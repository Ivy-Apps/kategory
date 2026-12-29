module Facts.Review.View.PostPlanSpec (spec) where

import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as ByteString
import Data.Either (isLeft, isRight)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Derived.PostPlan (
    PostPlan (..),
    bodyLimit,
    commentsPerReview,
 )
import Facts.Review.Data.Stored.Finding (
    Progress (InProgress),
    Stage (TriagedStage),
    stageName,
 )
import Facts.Review.Testlib.Fixtures (round')
import Facts.Review.Testlib.PostPlanGen (aSha, completePlan, genPostPlan, part)
import Facts.Review.View.PostPlan (
    decodePostPlan,
    postPlanJson,
    postPlanOf,
    reportVersion3,
 )
import Hedgehog (forAll, tripping)
import Shared.Show (jsonText)
import Shared.Stored.StepArtifact (shaText)
import Shared.Testlib.Golden (golden)
import Test.Hspec (Spec, describe, it, shouldReturn, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.View.PostPlan" $ do
    describe "postPlanJson" $ do
        it "reads every plan back through its bytes" . hedgehog $ do
            plan <- forAll genPostPlan
            tripping plan (ByteString.toStrict . Aeson.encode . postPlanJson) decodePostPlan

        it "writes a complete plan of two parts, a range and a file comment" $
            golden "report/review-report.v3.json" (document completePlan)

        it "writes a plan still in progress" $
            golden "report/review-report.v3.in-progress.json" (document inProgressPlan)

    describe "postPlanOf" $ do
        it "reads the base document the refusals below each break once" $
            decoded (planDoc [partDoc "summary" [inlineDoc "a.hs" "comment"]])
                `shouldSatisfy` isRight

        it "refuses another version" $
            decoded (withVersion 2 [partDoc "summary" []]) `shouldSatisfy` isLeft

        it "refuses a plan of no parts" $
            decoded (planDoc []) `shouldSatisfy` isLeft

        it "refuses a summary over bodyLimit bytes" $
            decoded (planDoc [partDoc overLimit []]) `shouldSatisfy` isLeft

        it "refuses an inline comment's body over bodyLimit bytes" $
            decoded (planDoc [partDoc "summary" [inlineDoc "a.hs" overLimit]])
                `shouldSatisfy` isLeft

        it "refuses more than commentsPerReview inline comments" $
            let tooMany = replicate (commentsPerReview + 1) (inlineDoc "a.hs" "c")
             in decoded (planDoc [partDoc "summary" tooMany]) `shouldSatisfy` isLeft

        it "refuses a startLine not before its line" $
            let emptyRange =
                    object
                        [ "path" .= ("a.hs" :: Text)
                        , "line" .= (3 :: Int)
                        , "startLine" .= (3 :: Int)
                        , "body" .= ("c" :: Text)
                        ]
             in decoded (planDoc [partDoc "summary" [emptyRange]]) `shouldSatisfy` isLeft

    describe "review-report.v3.schema.json" $ do
        it "holds the kernel's version and inline comments per review" $
            readSchema versionAndInlineLimit
                `shouldReturn` Right (reportVersion3, commentsPerReview)

        it "holds the kernel's stage names" $
            readSchema stageEnum
                `shouldReturn` Right (map stageName [minBound .. maxBound])
  where
    decoded = parseEither postPlanOf
    overLimit = Text.replicate (bodyLimit + 1) "x"

readSchema :: (Value -> Parser a) -> IO (Either String a)
readSchema parser =
    (parseEither parser =<<)
        <$> Aeson.eitherDecodeFileStrict "schema/review-report.v3.schema.json"

-- | The schema's `version` const and a part's `inline` maxItems.
versionAndInlineLimit :: Value -> Parser (Int, Int)
versionAndInlineLimit = withObject "schema" $ \schema -> do
    version <- schema .: "properties" >>= (.: "version") >>= (.: "const")
    inlineLimit <-
        schema .: "$defs"
            >>= (.: "part")
            >>= (.: "properties")
            >>= (.: "inline")
            >>= (.: "maxItems")
    pure (version, inlineLimit)

-- | The schema's `stage` enum, which `progress` refers to.
stageEnum :: Value -> Parser [Text]
stageEnum = withObject "schema" $ \schema ->
    schema .: "$defs" >>= (.: "stage") >>= (.: "enum")

-- | The golden's text: the JSON on one line, as the report writes it.
document :: PostPlan -> Text
document plan = jsonText (postPlanJson plan) <> "\n"

inProgressPlan :: PostPlan
inProgressPlan =
    PostPlan
        { headSha = aSha
        , round = round' 1
        , progress = InProgress TriagedStage
        , parts = part "Triaged: 3 findings, verification next." [] [] :| []
        }

planDoc :: [Value] -> Value
planDoc = withVersion reportVersion3

withVersion :: Int -> [Value] -> Value
withVersion version parts =
    object
        [ "version" .= version
        , "headSha" .= shaText aSha
        , "round" .= (1 :: Int)
        , "progress" .= object ["kind" .= ("complete" :: Text)]
        , "parts" .= parts
        ]

partDoc :: Text -> [Value] -> Value
partDoc summary inline =
    object
        ["summary" .= summary, "inline" .= inline, "fileLevel" .= ([] :: [Value])]

inlineDoc :: Text -> Text -> Value
inlineDoc file comment =
    object ["path" .= file, "line" .= (1 :: Int), "body" .= comment]
