module Facts.Usage.Data.Stored.UsageSpec (spec) where

import Control.Arrow ((&&&))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Facts.Usage.Data.Stored.Usage (
    CacheWrite (..),
    Raw (..),
    Reported (Reported),
    Sender (..),
    Source (..),
    TextField (..),
    UsageError (..),
    normalized,
    parseUsageRow,
    reasoningTokens,
 )
import Facts.Usage.Data.Stored.Usage qualified as Usage
import Facts.Usage.Testlib.Fixtures (good)
import Facts.Usage.Testlib.UsageGen (genRaw, genReported)
import Hedgehog (assert, evalEither, forAll, (===))
import Shared.Stored.Id (AgentId (..), Key (..), SessionId (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Usage.Data.Stored.Usage" $ do
    it "keeps every total and the reasoning of the counts it takes" . hedgehog $ do
        raw <- forAll genRaw
        row <- evalEither (parseUsageRow raw)
        Usage.inputTokens row === raw.input
        Usage.cacheWriteTokens row.cacheWrite === raw.cacheWrite
        row.cacheRead === raw.cacheRead
        row.output === raw.output
        reasoningTokens row === reasoningOf raw.source

    it
        "splits the cache writes when the 5-minute and 1-hour counts add up to the total"
        $ (.cacheWrite) <$> parseUsageRow good
            `shouldBe` Right Split {fiveMinutes = 30, oneHour = 10}

    describe "keeps the cache writes' total alone" $ do
        it "when the split does not add up to it" $
            (.cacheWrite) <$> parseUsageRow good {cacheWrite1h = Just 11}
                `shouldBe` Right (Unsplit 40)
        it "when a part of the split is missing" $
            (.cacheWrite) <$> parseUsageRow good {cacheWrite5m = Nothing}
                `shouldBe` Right (Unsplit 40)

    it
        "makes a request of no agent the lead's, one of an agent that agent's and its parent's"
        $ map
            (fmap (senderIds . (.agent)) . parseUsageRow)
            [ good {agent = Nothing}
            , good {parentAgent = Just "afedcba9876543210"}
            ]
            `shouldBe` [ Right Nothing
                       , Right
                            (Just (AgentId "a0123456789abcdef", Just (AgentId "afedcba9876543210")))
                       ]

    describe "refuses" $ do
        it "an empty request id" $
            refusal good {requestId = ""} `shouldBe` Just (Empty RequestIdField)
        it "an empty session" $
            refusal good {session = ""} `shouldBe` Just (Empty SessionField)
        it "an empty agent" $
            refusal good {agent = Just ""} `shouldBe` Just (Empty AgentField)
        it "an empty parent agent" $
            refusal good {parentAgent = Just ""} `shouldBe` Just (Empty ParentAgentField)
        it "a parent agent of the session's lead" $
            refusal good {agent = Nothing, parentAgent = Just "a0123456789abcdef"}
                `shouldBe` Just LeadWithParent
        it "an agent that is its own parent" $
            refusal good {parentAgent = Just "a0123456789abcdef"} `shouldBe` Just OwnParent
        it "an empty model" $
            refusal good {model = ""} `shouldBe` Just (Empty ModelField)
        it "an empty effort" $
            refusal good {source = Hook (Just "") Nothing}
                `shouldBe` Just (Empty EffortField)
        it "a leap second, which the store's time has no spelling of" $
            refusal good {time = leapSecond} `shouldBe` Just (TimeOutOfProfile leapSecond)
        it "cache reads and writes past the input" $
            refusal good {input = 89} `shouldBe` Just CacheOverInput
        it "reasoning past the output" $
            refusal good {source = Plugin (Just 21)} `shouldBe` Just ReasoningOverOutput
        it "an input past a SQLite INTEGER" $
            refusal good {input = 2 ^ (63 :: Int)} `shouldBe` Just TooLarge
        it "an output past a SQLite INTEGER" $
            refusal good {output = 2 ^ (63 :: Int)} `shouldBe` Just TooLarge

    describe "normalized" $ do
        it "makes a row of every request a harness reports, each part within its total"
            . hedgehog
            $ do
                reported <- forAll genReported
                row <- evalEither (parseUsageRow (normalized session Main reported))
                assert
                    (row.cacheRead + Usage.cacheWriteTokens row.cacheWrite <= Usage.inputTokens row)
                assert (sum (reasoningTokens row) <= row.output)

        it
            "adds the cache's reads and writes to a hook's input, its output kept as it holds the thinking"
            $ (Usage.inputTokens &&& (.output)) <$> leadRow (Hook (Just "high") (Just 5))
                `shouldBe` Right (100, 20)

        it "adds a plugin's reasoning to its output, as OpenCode leaves it out" $
            (.output) <$> leadRow (Plugin (Just 5)) `shouldBe` Right 25

        it "makes a lead's request no agent's, a subagent's its own, each the session's" $
            [ (raw.session, raw.agent)
            | key <- [Main, AgentKey (AgentId "a0123456789abcdef")]
            , let raw = normalized session key (reportedBy (Plugin Nothing))
            ]
                `shouldBe` [("session-1", Nothing), ("session-1", Just "a0123456789abcdef")]
  where
    session = SessionId "session-1"
    leadRow = parseUsageRow . normalized session Main . reportedBy
    refusal = either Just (const Nothing) . parseUsageRow
    reasoningOf = \case
        Otel _ -> Nothing
        Hook _ reasoning -> reasoning
        Plugin reasoning -> reasoning
    leapSecond = UTCTime (fromGregorian 2016 12 31) 86400.5
    -- A sender's agent and parent ids: 'Sender' is only matched outside its module.
    senderIds = \case
        Lead -> Nothing
        Subagent agent parent -> Just (agent, parent)

{- | 'good' as this source reports it: 10 input tokens past the cache's 50
read and 40 written; 20 output.
-}
reportedBy :: Source Text -> Reported
reportedBy source =
    Reported
        { Usage.requestId = "req_011CVabc"
        , Usage.time = UTCTime (fromGregorian 2026 12 16) 3600
        , Usage.model = "claude-opus-4-5"
        , Usage.source
        , Usage.input = 10
        , Usage.cacheRead = 50
        , Usage.cacheWrite = 40
        , Usage.cacheWrite5m = Just 30
        , Usage.cacheWrite1h = Just 10
        , Usage.output = 20
        }
