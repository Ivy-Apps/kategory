module Processes.Evals.View.ReviewTrialSpec (spec) where

import Data.Aeson (
    Object,
    Value (..),
    decodeStrict,
    eitherDecodeFileStrict,
    encode,
    object,
    toJSON,
    (.:),
    (.=),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (fromGregorian)
import Facts.Review.Api (Lane (..), ReviewerId (..), Severity (..))
import Facts.Review.Testlib.Fixtures (path)
import Processes.Evals.Api hiding (report)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
    describe "readReview" $ do
        it
            "reads what the kernel's own report keeps, each with its why, wherever it is placed"
            $ do
                report <- ByteString.readFile finishedReport

                readReview report
                    `shouldBe` Right
                        (Finished keptFindings)

        it "takes an empty file for a review that never began" $
            readReview "" `shouldBe` Right (Unfinished NoReviewBegan)

        it
            "takes an incomplete verdict for an unfinished review, and keeps what it found"
            $ do
                report <- edited [("verdict", "incomplete"), ("shortfalls", toJSON shortfalls)]

                readReview report
                    `shouldBe` Right
                        ( Unfinished $
                            FellShort
                                ( slotFailed (Right (LaneId BlockersLane))
                                    :| [ slotFailed (Left (UnknownReportWord "poets"))
                                       , ReviewShortfall {kind = "not_terminal", reviewer = Nothing}
                                       ]
                                )
                                keptFindings
                        )

        it "keeps a word it does not know as unknown" $ do
            report <- edited [("findings", toJSON [strange ["why" .= ("w" :: Text)]])]

            readReview report
                `shouldBe` Right
                    ( Finished
                        [ ReviewFinding
                            { path = path "a.sh"
                            , title = "t"
                            , why = "w"
                            , severity = Left (UnknownReportWord "critical")
                            , placement = Left (UnknownReportWord "thread")
                            }
                        ]
                    )

        it "refuses a text that is no report, and a verdict it does not know" $ do
            readReview "{" `shouldSatisfy` isLeft
            report <- edited [("verdict", "maybe")]
            readReview report `shouldBe` Left "Error in $: unknown verdict maybe"

        it "refuses a kept finding without its why, and a report of another version" $ do
            reports <-
                traverse
                    edited
                    [[("findings", toJSON [strange []])], [("version", toJSON (4 :: Int))]]
            map readReview reports `shouldSatisfy` all isLeft

    describe "placementText" $
        it "holds the placements of the report's schema" $ do
            schema <- eitherDecodeFileStrict "schema/review-report.v3.schema.json"

            (schema >>= parseEither placementEnum)
                `shouldBe` Right (map placementText [minBound .. maxBound])

    describe "readTrialUse" $ do
        it "reads the day, the tokens, the cost and what an agent looked at" $
            readTrialUse (use 10)
                `shouldBe` Right
                    TrialUse
                        { day = fromGregorian 2026 12 29
                        , tokens = Tokens {input = 10, cacheRead = 7, cacheWrite = 2, output = 5}
                        , cost = 0.0123
                        , lookedAt = ["{\"path\":\"evals/reviewer\"}"]
                        }

        it "refuses an input that leaves out its cache" $
            readTrialUse (use 8) `shouldSatisfy` isLeft

    describe "unfinishedText" $
        it "says why the review did not finish" $
            map
                unfinishedText
                [ NoReviewBegan
                , FellShort
                    ( slotFailed (Right (LaneId TestsLane))
                        :| [ slotFailed (Left (UnknownReportWord "poets"))
                           , ReviewShortfall {kind = "no_diff", reviewer = Nothing}
                           ]
                    )
                    []
                ]
                `shouldBe` ["no review began", "slot failed (tests), slot failed (poets), no diff"]
  where
    -- What the golden report keeps.
    keptFindings =
        [ kept Nit Summary
        , kept Major Summary
        , kept Blocker Inline
        , kept Minor FileLevel
        ]
    kept severity placement =
        ReviewFinding
            { path = path "src/Api.hs"
            , title = "the limiter resets on restart"
            , why = "its count lives in memory"
            , severity = Right severity
            , placement = Right placement
            }
    slotFailed reviewer = ReviewShortfall {kind = "slot_failed", reviewer = Just reviewer}
    shortfalls =
        [ failedSlot "blockers"
        , failedSlot "poets"
        , object ["kind" .= ("not_terminal" :: Text)]
        ]
    failedSlot reviewer =
        object
            [ "kind" .= ("slot_failed" :: Text)
            , "reviewer" .= (reviewer :: Text)
            , "shard" .= Null
            ]
    use input =
        ByteString.toStrict . encode $
            object
                [ "day" .= ("2026-12-29" :: Text)
                , "input" .= (input :: Int)
                , "cacheRead" .= (7 :: Int)
                , "cacheWrite" .= (2 :: Int)
                , "output" .= (5 :: Int)
                , "cost" .= (0.0123 :: Double)
                , "lookedAt" .= ["{\"path\":\"evals/reviewer\"}" :: Text]
                ]

-- | A real printed report: three of its seven findings are dropped.
finishedReport :: FilePath
finishedReport = "golden/report/review-report.v3.run.json"

-- | The report with these keys in place of its own.
edited :: [(KeyMap.Key, Value)] -> IO ByteString
edited changes = do
    report <- ByteString.readFile finishedReport
    pure $ case decodeStrict report :: Maybe Object of
        Just obj -> ByteString.toStrict . encode $ KeyMap.fromList changes <> obj
        Nothing -> ""

placementEnum :: Object -> Parser [Text]
placementEnum schema =
    schema .: "$defs"
        >>= (.: "finding")
        >>= (.: "properties")
        >>= (.: "properties")
        >>= (.: "properties")
        >>= (.: "placement")
        >>= (.: "enum")

-- | A kept finding with unknown words and these properties beside them.
strange :: [Pair] -> Value
strange properties =
    object
        [ "message" .= object ["text" .= ("t" :: Text)]
        , "suppressions" .= ([] :: [Value])
        , "locations"
            .= [ object
                    [ "physicalLocation"
                        .= object ["artifactLocation" .= object ["uri" .= ("a.sh" :: Text)]]
                    ]
               ]
        , "properties"
            .= object
                ( [ "severity" .= ("critical" :: Text)
                  , "placement" .= ("thread" :: Text)
                  ]
                    <> properties
                )
        ]
