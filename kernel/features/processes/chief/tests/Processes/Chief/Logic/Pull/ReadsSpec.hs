-- | When a watch asks GitHub, and for what.
module Processes.Chief.Logic.Pull.ReadsSpec (spec) where

import Data.Bifunctor (bimap)
import Data.List (delete, unfoldr)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import GHC.Records (HasField)
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (HeldPr (url), Lineage)
import Processes.Chief.Logic.Pull (Approver (..), Stage (..))
import Processes.Chief.Logic.Pull.Query (
    PullAnswer (..),
    PullsReply (PullsRead),
 )
import Processes.Chief.Logic.Pull.Reads
import Processes.Chief.Logic.Waiting (readyPrs)
import Processes.Chief.Testlib.LineageGen (engineer, one, ready)
import Processes.Chief.Testlib.PullGen (api, approver, at, pull, repo, web)
import Shared.Stored.StepArtifact (Repo (..), Url (..))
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

    describe "with a roadmap" $ do
        it "asks for the runs' PRs, then the items', then reads the ancestry" $
            ticksIn 70 [] [] ["a", "b"]
                `shouldBe` [ (0, Queried OfRuns api)
                           , (10, Queried OfItems web)
                           , (20, Ancestry "a")
                           , (30, Ancestry "b")
                           , (60, Queried OfRuns api)
                           , (70, Queried OfItems web)
                           ]

        it
            "asks for the one limit after either list fails, and does nothing until it resets"
            $ [ ticksIn 200 answers [] ["a"]
              | answers <- [[Fails (at 170)], [Tells, Fails (at 170)]]
              ]
                `shouldBe` [
                               [ (0, Queried OfRuns api)
                               , (10, Limited)
                               , (170, Queried OfItems web)
                               , (180, Ancestry "a")
                               , (190, Queried OfRuns api)
                               ]
                           ,
                               [ (0, Queried OfRuns api)
                               , (10, Queried OfItems web)
                               , (20, Limited)
                               , (170, Ancestry "a")
                               , (180, Queried OfRuns api)
                               , (190, Queried OfItems web)
                               ]
                           ]

        it
            "waits after each failed ancestry read as after a failed query, and reads the next one"
            $ [ (after, pair)
              | (after, Ancestry pair) <- ticksIn 500 [] (replicate 3 "a") ["a", "b"]
              ]
                `shouldBe` [(20, "a"), (30, "b"), (80, "a"), (200, "a"), (440, "a")]

        it "takes turns when the runs' PRs alone could fill every tick" $
            let runs = Queried OfRuns . Repo "acme" <$> names 10
                items' = Queried OfItems . Repo "acme" <$> names 2
             in ticksOver 240 [] [] (prsOf (names 10)) (prsOf (names 2)) [(0, "a")]
                    `shouldBe` zip
                        [0, 10 ..]
                        (runs <> items' <> [Ancestry "a"] <> runs <> items')

        it
            "makes each due call once those due with it are made, and those new since"
            . hedgehog
            $ do
                runs <- forAll (names <$> Gen.int (Range.linear 0 12))
                items' <- forAll (names <$> Gen.int (Range.linear 0 12))
                pairs <- forAll (zip (names 5) <$> Gen.list (Range.linear 0 5) genRead)
                let long = 1000
                    calls =
                        ticksOver
                            long
                            []
                            (foldMap (\(pair, (_, fails)) -> replicate fails pair) pairs)
                            (prsOf runs)
                            (prsOf items')
                            [(arrives, pair) | (pair, (arrives, _)) <- pairs]
                    waits =
                        foldMap
                            (waitsOf long calls)
                            ( [ (Queried list (Repo "acme" name), 0, repeat 60)
                              | (list, listed) <- [(OfRuns, runs), (OfItems, items')]
                              , name <- listed
                              ]
                                <> [ (Ancestry pair, arrives, take fails [60, 120, 240])
                                   | (pair, (arrives, fails)) <- pairs
                                   ]
                            )
                    newSince wait other =
                        other.isFirst && other.since > wait.since && other.since < wait.made
                    ahead wait =
                        [ other
                        | other <- waits
                        , other.made >= wait.since
                        , other.since <= wait.since || newSince wait other
                        ]
                    tooLong =
                        [ (wait, ahead wait)
                        | wait <- waits
                        , wait.made - wait.since >= 10 * fromIntegral (length (ahead wait))
                        ]
                annotateShow calls
                cover 30 "more queries than a minute has ticks" (length (runs <> items') > 6)
                cover 20 "a new read while another call waits" $
                    or [newSince wait other | wait <- waits, other <- waits]
                tooLong === []

        it "makes no call before the one limit resets, nor one query twice in a minute"
            . hedgehog
            $ do
                answers <- forAll (Gen.list (Range.linear 0 30) genAnswer)
                let calls = ticksIn 7200 answers [] ["a"]
                    queries = [(after, list) | (after, Queried list _) <- calls]
                    resets =
                        [ (after, diffUTCTime reset (at 0))
                        | ((after, _), Fails reset) <- zip queries answers
                        ]
                    early =
                        [ (failed, call)
                        | (failed, reset) <- resets
                        , call@(after, asked) <- calls
                        , asked /= Limited
                        , failed < after
                        , after < reset
                        ]
                    gaps list =
                        let times = [after | (after, list') <- queries, list' == list]
                         in zipWith (-) (drop 1 times) times
                annotateShow calls
                cover
                    30
                    "a limit spent for long"
                    (any (\(failed, reset) -> reset > failed + 600) resets)
                early === []
                assert (all (>= 60) (foldMap gaps [minBound ..]))

        it
            "leaves out a PR whose merge state GitHub has not told, but not one it does not show"
            $ shownAfter [[(2, NotToldYet), (3, NotShown)]]
                `shouldBe` ([("second", False)], [])

        it "tells of a PR seen merged, though the reply before had not told of it yet" $
            shownAfter
                [ [(2, NotToldYet), (3, NotToldYet)]
                , [(2, Told (pull (MergedAt (at 9)))), (3, NotToldYet)]
                ]
                `shouldBe` ([("first", True)], [("first", True)])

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

-- | The limit's reset that the answer leaves, and what the watch is told.
replyOf :: Answer -> (UTCTime, Either Text PullsReply)
replyOf = \case
    Fails spentUntil -> (spentUntil, Left "HTTP 502")
    Tells -> (at 0, Right (PullsRead repo []))

data Ticked = Limited | Queried PullList Repo | Ancestry Text
    deriving stock (Eq, Show)

-- | A roadmap's item, by a name of its own, and its PR.
newtype ItemPr = ItemPr {url :: Url}

items :: [(Text, ItemPr)]
items =
    [ ("first", ItemPr (Url "https://github.com/acme/web/pull/2"))
    , ("second", ItemPr (Url "https://github.com/acme/web/pull/3"))
    ]

-- | As many names, in the order a watch asks for repositories so named.
names :: Int -> [Text]
names count = Text.singleton <$> take count ['a' ..]

-- | A PR in each repository so named.
prsOf :: [Text] -> [(Text, ItemPr)]
prsOf repos =
    [ (name, ItemPr (Url ("https://github.com/acme/" <> name <> "/pull/1")))
    | name <- repos
    ]

-- | When an ancestry read is first to be made, and how often it fails.
genRead :: Gen (NominalDiffTime, Int)
genRead = do
    ticks <- Gen.int (Range.linear 0 60)
    fails <- Gen.int (Range.linear 0 3)
    pure (10 * fromIntegral ticks, fails)

-- | A call from when it is due to when it is made, and whether for the first time.
data Wait = Wait
    { call :: Ticked
    , isFirst :: Bool
    , since :: NominalDiffTime
    , made :: NominalDiffTime
    }
    deriving stock (Eq, Show)

{- | The waits of a call that is first due at this time, then so long after each
time it is made. One still waiting at the end counts as made on the next tick.
-}
waitsOf ::
    NominalDiffTime ->
    [(NominalDiffTime, Ticked)] ->
    (Ticked, NominalDiffTime, [NominalDiffTime]) ->
    [Wait]
waitsOf long calls (call, firstDue, gaps) =
    [ Wait call isFirst since made
    | (isFirst, since, made) <-
        zip3
            (True : repeat False)
            (firstDue : zipWith (+) times gaps)
            (times <> [long + 10])
    , since <= long
    ]
  where
    times = [after | (after, made) <- calls, made == call]

{- | As 'ticksOver', of a watch whose run has a PR of 'api' and whose items have
those of 'web', with every pair there from the start.
-}
ticksIn ::
    NominalDiffTime -> [Answer] -> [Text] -> [Text] -> [(NominalDiffTime, Ticked)]
ticksIn long answers failing pairs =
    ticksOver long answers failing (take 1 both) items (map (0,) pairs)

{- | As 'callsIn', of a watch over the runs' PRs and the items'. It reads each
of these pairs from its time on until it tells, one that is listed as failing
only after as many failures.
-}
ticksOver ::
    (HasField "url" ofRun Url, HasField "url" ofItem Url) =>
    NominalDiffTime ->
    [Answer] ->
    [Text] ->
    [(run, ofRun)] ->
    [(item, ofItem)] ->
    [(NominalDiffTime, Text)] ->
    [(NominalDiffTime, Ticked)]
ticksOver long answers failing runs items' pairs =
    [ (after, call)
    | (after, Just call) <-
        unfoldr tick (0, at 0, answers, (failing, pairs), freshPaces)
    ]
  where
    tick (after, reset, left, (fails, unread), paces)
        | after > long = Nothing
        | otherwise = Just $ case tickCall now runs items' (arrived after unread) paces of
            Nothing -> ((after, Nothing), (next, reset, left, (fails, unread), paces))
            Just CheckLimit ->
                ( (after, Just Limited)
                ,
                    ( next
                    , reset
                    , left
                    , (fails, unread)
                    , limitToldBoth now (if reset > now then Just reset else Nothing) paces
                    )
                )
            Just (ReadPulls list key asked _) ->
                let (reset', told) = replyOf (fromMaybe Tells (listToMaybe left))
                 in ( (after, Just (Queried list asked))
                    ,
                        ( next
                        , reset'
                        , drop 1 left
                        , (fails, unread)
                        , listAnswered now list key told paces
                        )
                    )
            Just (ReadAncestry pair)
                | pair `elem` fails ->
                    ( (after, Just (Ancestry pair))
                    , (next, reset, left, (delete pair fails, unread), ancestryFailed now pair "no route" paces)
                    )
                | otherwise ->
                    ( (after, Just (Ancestry pair))
                    , (next, reset, left, (fails, filter ((/= pair) . snd) unread), paces)
                    )
      where
        now = addUTCTime after (at 0)
        next = after + 10
    arrived after unread = [pair | (arrives, pair) <- unread, arrives <= after]

{- | The items' PRs the newest of these replies tells of, then those of the one
before, each with whether GitHub shows it.
-}
shownAfter :: [[(Natural, PullAnswer)]] -> ([(Text, Bool)], [(Text, Bool)])
shownAfter replies = bimap shown shown (nowAndBefore (Approver approver) items (ofItems paces))
  where
    shown half = [(name, isJust stands) | ((name, _), stands) <- half.pulls]
    paces = foldl' told (freshPaces :: Paces Text) (zip [0, 60 ..] replies)
    told before (after, answers) =
        case tickCall (at after) ([] :: [(Text, ItemPr)]) items [] before of
            Just (ReadPulls list key _ _) ->
                listAnswered (at after) list key (Right (PullsRead repo answers)) before
            _ -> before

genAnswer :: Gen Answer
genAnswer =
    Gen.frequency
        [ (2, pure Tells)
        , (2, pure (Fails (at 0)))
        , (1, Fails . at <$> Gen.integral (Range.linear 0 7000))
        ]
