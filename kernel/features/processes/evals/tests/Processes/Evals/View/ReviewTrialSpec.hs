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
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Facts.Review.Api (Severity (..))
import Facts.Review.Testlib.Fixtures (path)
import Processes.Evals.Api hiding (report)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
    describe "readReview" $ do
        it "reads what the kernel's own report keeps, the why of each comment with it" $ do
            report <- ByteString.readFile finishedReport

            readReview report
                `shouldBe` Right
                    ( Finished
                        [ kept Nothing Nit Summary
                        , kept Nothing Major Summary
                        , kept (Just "its count lives in memory") Blocker Inline
                        , kept (Just "its count lives in memory") Minor FileLevel
                        ]
                    )

        it "takes an empty file for a review that never began" $
            readReview "" `shouldBe` Right (Unfinished NoReviewBegan)

        it "takes an incomplete verdict for an unfinished review, whatever it found" $ do
            report <- edited [("verdict", "incomplete"), ("shortfalls", toJSON shortfalls)]

            readReview report
                `shouldBe` Right
                    ( Unfinished . FellShort $
                        ReviewShortfall "slot_failed" (Just "blockers")
                            :| [ReviewShortfall "not_terminal" Nothing]
                    )

        it "keeps a word it does not know as unknown" $ do
            report <- edited [("findings", toJSON [strange])]

            readReview report
                `shouldBe` Right
                    ( Finished
                        [ ReviewFinding
                            { path = path "a.sh"
                            , title = "t"
                            , why = Nothing
                            , severity = Left (UnknownReportWord "critical")
                            , placement = Left (UnknownReportWord "thread")
                            }
                        ]
                    )

        it "refuses a text that is no report, and a verdict it does not know" $ do
            readReview "{" `shouldSatisfy` isLeft
            report <- edited [("verdict", "maybe")]
            readReview report `shouldBe` Left "Error in $: unknown verdict maybe"

    describe "placementText" $
        it "holds the placements of the report's schema" $ do
            schema <- eitherDecodeFileStrict "schema/review-report.v3.schema.json"

            (schema >>= parseEither placementEnum)
                `shouldBe` Right (map placementText [minBound .. maxBound])

    describe "readTrialUse" $ do
        it "reads the tokens, the cost and whether an agent went looking" $
            readTrialUse (use 10)
                `shouldBe` Right
                    TrialUse
                        { tokens = Tokens {input = 10, cacheRead = 7, cacheWrite = 2, output = 5}
                        , cost = 0.0123
                        , wentLooking = True
                        }

        it "refuses an input that leaves out its cache" $
            readTrialUse (use 8) `shouldSatisfy` isLeft

    describe "unfinishedText" $
        it "says why the review did not finish" $
            map
                unfinishedText
                [ NoReviewBegan
                , FellShort
                    ( ReviewShortfall "slot_failed" (Just "tests")
                        :| [ReviewShortfall "no_diff" Nothing]
                    )
                ]
                `shouldBe` ["no review began", "slot failed (tests), no diff"]
  where
    kept why severity placement =
        ReviewFinding
            { path = path "src/Api.hs"
            , title = "the limiter resets on restart"
            , why
            , severity = Right severity
            , placement = Right placement
            }
    shortfalls =
        [ object
            [ "kind" .= ("slot_failed" :: Text)
            , "reviewer" .= ("blockers" :: Text)
            , "shard" .= Null
            ]
        , object ["kind" .= ("not_terminal" :: Text)]
        ]
    use input =
        ByteString.toStrict . encode $
            object
                [ "input" .= (input :: Int)
                , "cacheRead" .= (7 :: Int)
                , "cacheWrite" .= (2 :: Int)
                , "output" .= (5 :: Int)
                , "cost" .= (0.0123 :: Double)
                , "wentLooking" .= True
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

strange :: Value
strange =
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
                [ "findingId" .= ("1.blockers.1" :: Text)
                , "severity" .= ("critical" :: Text)
                , "placement" .= ("thread" :: Text)
                ]
        ]
