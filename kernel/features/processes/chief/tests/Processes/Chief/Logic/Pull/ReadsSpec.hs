-- | When a watch asks GitHub, and for what.
module Processes.Chief.Logic.Pull.ReadsSpec (spec) where

import Data.List (unfoldr)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Logic.Lineage (HeldPr, Lineage)
import Processes.Chief.Logic.Pull.Query (PullsReply (PullsRead))
import Processes.Chief.Logic.Pull.Reads
import Processes.Chief.Logic.Waiting (readyPrs)
import Processes.Chief.Testlib.LineageGen (engineer, one, ready)
import Processes.Chief.Testlib.PullGen (api, at, repo, web)
import Shared.Stored.StepArtifact (Repo, Url (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.Pull.Reads, the pace of a watch" $ do
    it
        "asks for the repository that waited longest, and for each once in 60 seconds"
        $ callsIn 130 [] both
            `shouldBe` [ (0, Pulls api)
                       , (10, Pulls web)
                       , (60, Pulls api)
                       , (70, Pulls web)
                       , (120, Pulls api)
                       , (130, Pulls web)
                       ]

    it
        "waits twice as long after each failure in a row, 5 minutes at most, and a minute after an answer"
        $ [ after
          | (after, Pulls _) <-
                callsIn 1450 (replicate 6 (Fails (at 0)) <> [Tells, Fails (at 0)]) (take 1 both)
          ]
            `shouldBe` [0, 60, 180, 420, 720, 1020, 1320, 1380, 1440]

    it "asks for the limit after a failure, then nothing until it resets" $
        callsIn 1010 [Fails (at 1000)] both
            `shouldBe` [(0, Pulls api), (10, Limit), (1000, Pulls web), (1010, Pulls api)]

    it "waits a minute at least for a limit whose reset just passed" $
        callsIn 80 [Fails (at 11)] both
            `shouldBe` [(0, Pulls api), (10, Limit), (70, Pulls web), (80, Pulls api)]

    it "never asks before a limit resets, nor twice in a minute for one repository"
        . hedgehog
        $ do
            answers <- forAll (Gen.list (Range.linear 0 30) genAnswer)
            let calls = callsIn 7200 answers both
                queries = [(after, asked) | (after, Pulls asked) <- calls]
                -- Each query with its answer, those past the list told.
                answers' = zip queries (answers <> repeat Tells)
                resets = [(after, diffUTCTime reset (at 0)) | ((after, _), Fails reset) <- answers']
                gaps asked =
                    let times = [after | (after, repo') <- queries, repo' == asked]
                     in zipWith (-) (drop 1 times) times
                early =
                    [ (after, reset)
                    | (after, _) <- queries
                    , (failed, reset) <- resets
                    , failed < after
                    , after < reset
                    ]
            annotateShow calls
            cover
                30
                "a limit spent for long"
                (any (\(failed, reset) -> reset > failed + 600) resets)
            cover 30 "failures in a row" (length resets > 3)
            early === []
            assert (all (>= 60) (gaps api <> gaps web))

data Answer
    = Tells
    | -- | The query fails, the limit then spent until this time, if that is still to come.
      Fails UTCTime
    deriving stock (Show)

data Asked = Pulls Repo | Limit
    deriving stock (Eq, Show)

-- | An approved PR of 'api', then one of 'web'.
both :: [(Lineage, HeldPr)]
both =
    readyPrs
        [ engineer "r1" (ready one)
        , engineer "r2" (ready (Url "https://github.com/acme/web/pull/2"))
        ]

{- | The calls of a watch over so many seconds, and when each came: it ticks each
10 s, and its queries get these answers in order, then only good ones.
-}
callsIn ::
    NominalDiffTime -> [Answer] -> [(Lineage, HeldPr)] -> [(NominalDiffTime, Asked)]
callsIn long answers prs =
    [ (after, call)
    | (after, Just call) <- unfoldr tick (0, at 0, answers, freshPace)
    ]
  where
    tick (after, reset, left, pace)
        | after > long = Nothing
        | otherwise = Just $ case nextCall now prs pace of
            Nothing -> ((after, Nothing), (after + 10, reset, left, pace))
            Just AskLimit ->
                ( (after, Just Limit)
                ,
                    ( after + 10
                    , reset
                    , left
                    , limitTold now (if reset > now then Just reset else Nothing) pace
                    )
                )
            Just (AskPulls key asked _) ->
                let (reset', told) = replyOf (fromMaybe Tells (listToMaybe left))
                 in ( (after, Just (Pulls asked))
                    , (after + 10, reset', drop 1 left, answered now key told pace)
                    )
      where
        now = addUTCTime after (at 0)
    -- The limit's reset that the answer leaves, and what the watch is told.
    replyOf = \case
        Fails spentUntil -> (spentUntil, Left ("HTTP 502" :: Text))
        Tells -> (at 0, Right (PullsRead repo []))

genAnswer :: Gen Answer
genAnswer =
    Gen.frequency
        [ (2, pure Tells)
        , (2, pure (Fails (at 0)))
        , (1, Fails . at <$> Gen.integral (Range.linear 0 7000))
        ]
