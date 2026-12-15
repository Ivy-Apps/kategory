module State.Review.PostSpec (spec) where

import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as ByteString
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, tripping, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Golden (golden)
import State.Review.Finding (
    Marker (..),
    PartComments (..),
    Progress (..),
    Stage (..),
    oneLine,
    partNumber,
    partTotal,
    spanning,
    stageName,
 )
import State.Review.FindingGen (
    genLines,
    genPath,
    genProgress,
    genReviewText,
    genRound,
 )
import State.Review.Fixtures (known, line, path, round')
import State.Review.Post (
    Body,
    PartFile (..),
    PartInline (..),
    PostPart,
    PostPlan (..),
    bodyBytes,
    bodyLimit,
    bodyText,
    commentsPerReview,
    decodePostPlan,
    parseBody,
    partMarkers,
    postPart,
    postPlanJson,
    postPlanOf,
    reportVersion3,
    withLine,
 )
import State.Show (jsonText)
import State.Step.Artifact (Sha, nonBlankText, parseSha, shaText)
import State.Step.ArtifactGen (genSha)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Review.Post" $ do
    describe "postPlanJson" $ do
        it "reads every plan back through its bytes" . hedgehog $ do
            plan <- forAll genPostPlan
            tripping plan (ByteString.toStrict . Aeson.encode . postPlanJson) decodePostPlan

        it "writes a complete plan of two parts, a range and a file comment" $
            golden "report/review-report.v3.json" (document completePlan)

        it "writes a plan still in progress" $
            golden "report/review-report.v3.in-progress.json" (document inProgressPlan)

    describe "partMarkers"
        $ it "marks part i of n with the plan's head, round and progress, in order"
            . hedgehog
        $ do
            plan <- forAll genPostPlan
            let marked = toList (partMarkers plan)
                total = fromIntegral (length plan.parts)
            map snd marked === toList plan.parts
            [ (sha, posted, progress, partNumber index, partTotal index)
              | (PartMarker sha posted progress index _, _) <- marked
              ]
                === [ (plan.headSha, plan.round, plan.progress, number, total)
                    | number <- [1 .. total]
                    ]

    describe "partMarkers' comment counts" $ do
        it
            "counts each part's comments that end with a finding's marker of the plan's round"
            $ map partCount (toList (partMarkers countedPlan))
                `shouldBe` [Just (Counted 2), Just (Counted 0)]
        it "counts a finding once, on the first part that names it" $
            map partCount (toList (partMarkers repeatedPlan))
                `shouldBe` [Just (Counted 1), Just (Counted 1)]
        it "counts no comment whose marker names another round" $
            map partCount (toList (partMarkers countedPlan {round = round' 3}))
                `shouldBe` [Just (Counted 0), Just (Counted 0)]

    describe "postPart" $ do
        it "takes commentsPerReview inline comments" $
            postPart (body "s") (replicate commentsPerReview anInline) []
                `shouldSatisfy` isJust

        it "refuses one inline comment more" $
            postPart (body "s") (replicate (commentsPerReview + 1) anInline) []
                `shouldBe` Nothing

    describe "withLine" $ do
        it "ends the body with the line after a blank line" $
            bodyText (withLine (body "Summary.") "Not posted.")
                `shouldBe` "Summary.\n\nNot posted."

        it "cuts a full body's text on a character to keep the line within bodyLimit" $ do
            let full =
                    bodyText
                        (withLine (body (Text.replicate (bodyLimit `div` 2) "é")) "Not posted.")
            bodyBytes full `shouldSatisfy` (<= bodyLimit)
            full `shouldSatisfy` Text.isSuffixOf "é\n\nNot posted."

    describe "parseBody" $ do
        it "takes bodyLimit bytes, line breaks included" $
            parseBody ("a\n" <> Text.replicate (bodyLimit - 2) "x") `shouldSatisfy` isJust

        it "counts UTF-8 bytes, not characters" $
            parseBody (Text.replicate (bodyLimit `div` 2 + 1) "é") `shouldBe` Nothing

        it "refuses a blank body" $
            parseBody " \n\t" `shouldBe` Nothing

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
            decoded
                ( planDoc
                    [partDoc "summary" (replicate (commentsPerReview + 1) (inlineDoc "a.hs" "c"))]
                )
                `shouldSatisfy` isLeft

        it "refuses a startLine not before its line" $
            decoded
                ( planDoc
                    [ partDoc
                        "summary"
                        [ object
                            [ "path" .= ("a.hs" :: Text)
                            , "line" .= (3 :: Int)
                            , "startLine" .= (3 :: Int)
                            , "body" .= ("c" :: Text)
                            ]
                        ]
                    ]
                )
                `shouldSatisfy` isLeft

    describe "review-report.v3.schema.json" $ do
        it "holds the kernel's version and inline comments per review" $
            do
                schema <- Aeson.eitherDecodeFileStrict "schema/review-report.v3.schema.json"
                (schema >>= parseEither versionAndInlineLimit)
                    `shouldBe` Right (reportVersion3, commentsPerReview)

        it "holds the kernel's stage names" $ do
            schema <- Aeson.eitherDecodeFileStrict "schema/review-report.v3.schema.json"
            (schema >>= parseEither stageEnum)
                `shouldBe` Right (map stageName [minBound .. maxBound])
  where
    decoded = parseEither postPlanOf
    overLimit = Text.replicate (bodyLimit + 1) "x"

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

-- | The comments a part's marker counts, when it is a part marker.
partCount :: (Marker, PostPart) -> Maybe PartComments
partCount = \case
    (PartMarker _ _ _ _ comments, _) -> Just comments
    (FindingMarker _ _, _) -> Nothing
    (SummaryMarker _, _) -> Nothing

{- | Round 2's plan of two parts: two comments with a finding's marker,
then one with none.
-}
countedPlan :: PostPlan
countedPlan =
    completePlan
        { parts =
            known
                ( postPart
                    (body "s")
                    [ PartInline
                        { path = path "a.hs"
                        , lines = oneLine (line 1)
                        , body = markedBody "1"
                        }
                    ]
                    [PartFile {path = path "flake.nix", body = markedBody "2"}]
                )
                :| [known (postPart (body "t") [anInline] [])]
        }

{- | Round 2's plan of two parts: finding 1 on two comments of part 1 and
one of part 2, then finding 2 on part 2.
-}
repeatedPlan :: PostPlan
repeatedPlan =
    completePlan
        { parts =
            known (postPart (body "s") [onFinding "1", onFinding "1"] [])
                :| [known (postPart (body "t") [onFinding "1"] [onFile "2"])]
        }
  where
    onFinding n =
        PartInline
            { path = path "a.hs"
            , lines = oneLine (line 1)
            , body = markedBody n
            }
    onFile n = PartFile {path = path "flake.nix", body = markedBody n}

-- | A comment on round 2's blocker finding @n@, its marker as posted.
markedBody :: Text -> Body
markedBody n = body ("x\n\n<!-- review:F2.blockers." <> n <> " round:2 -->")

completePlan :: PostPlan
completePlan =
    PostPlan
        { headSha = aSha
        , round = round' 2
        , progress = Complete
        , parts =
            known
                ( postPart
                    (body "**Changes requested.** 2 Major findings.")
                    [ PartInline
                        { path = path "src/Parser.hs"
                        , lines = spanning (line 10) (line 12)
                        , body =
                            body
                                "The parser drops the last token.\n\n<!-- review:F2.correctness.1 round:2 -->"
                        }
                    ]
                    [ PartFile
                        { path = path "flake.nix"
                        , body = body "Pin the input.\n\n<!-- review:F2.reproducibility.1 round:2 -->"
                        }
                    ]
                )
                :| [ known
                        ( postPart
                            (body "Part 2 of 2: the rest of the findings.")
                            [ PartInline
                                { path = path "src/Lexer.hs"
                                , lines = oneLine (line 7)
                                , body = body "An unused import."
                                }
                            ]
                            []
                        )
                   ]
        }

inProgressPlan :: PostPlan
inProgressPlan =
    PostPlan
        { headSha = aSha
        , round = round' 1
        , progress = InProgress Triaged
        , parts =
            known (postPart (body "Triaged: 3 findings, verification next.") [] []) :| []
        }

aSha :: Sha
aSha = known (parseSha "0123456789abcdef0123456789abcdef01234567")

anInline :: PartInline
anInline = PartInline {path = path "a.hs", lines = oneLine (line 1), body = body "c"}

body :: Text -> Body
body = known . parseBody

-- | A plan within every limit: up to 4 parts, each full up to 'commentsPerReview'.
genPostPlan :: Gen PostPlan
genPostPlan =
    PostPlan
        <$> genSha
        <*> genRound
        <*> genProgress
        <*> Gen.nonEmpty (Range.linear 1 4) genPostPart

genPostPart :: Gen PostPart
genPostPart =
    known
        <$> ( postPart
                <$> genBody
                <*> Gen.list (Range.linear 0 commentsPerReview) genInline
                <*> Gen.list (Range.linear 0 3) (PartFile <$> genPath <*> genBody)
            )

genInline :: Gen PartInline
genInline = PartInline <$> genPath <*> genLines <*> genBody

-- | Reviewer prose over one to three lines, hostile Markdown included.
genBody :: Gen Body
genBody =
    body . Text.intercalate "\n" . map nonBlankText
        <$> Gen.list (Range.linear 1 3) genReviewText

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
