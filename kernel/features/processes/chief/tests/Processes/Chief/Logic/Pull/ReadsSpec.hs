-- | When a watch asks GitHub, and for what.
module Processes.Chief.Logic.Pull.ReadsSpec (spec) where

import Data.Bifunctor (bimap)
import Data.List (delete, unfoldr)
import Data.Map.Strict qualified as Map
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
    ItemAnswer (..),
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
        $ ticksOver 130 [] [] both (prsOf []) []
            `shouldBe` [ (0, Queried OfRuns api)
                       , (10, Queried OfRuns web)
                       , (60, Queried OfRuns api)
                       , (70, Queried OfRuns web)
                       , (120, Queried OfRuns api)
                       , (130, Queried OfRuns web)
                       ]

    it
        "waits twice as long after each failure in a row, 5 minutes at most, and a minute after an answer"
        $ [ after
          | (after, Queried OfRuns _) <-
                ticksOver
                    1450
                    (replicate 6 (Fails (at 0)) <> [Tells, Fails (at 0)])
                    []
                    ofApi
                    (prsOf [])
                    []
          ]
            `shouldBe` [0, 60, 180, 420, 720, 1020, 1320, 1380, 1440]

    it "waits a minute at least for a limit whose reset just passed" $
        ticksIn 80 [Fails (at 11)] [] []
            `shouldBe` [ (0, Queried OfRuns api)
                       , (10, Limited)
                       , (70, Queried OfItems web)
                       , (80, Queried OfRuns api)
                       ]

    it "tells which ancestry read still to make fails longest, by its last reason" $
        let failed known (after, pair, why) = ancestryFailed (at after) pair why known
            paces =
                foldl'
                    failed
                    freshPaces
                    [ (3, "done", "no worktree")
                    , (5, "a", "no route")
                    , (8, "b", "no route")
                    , (65, "a" :: Text, "no such head")
                    ]
            failing pairs = failingSince (prsOf []) (prsOf []) pairs paces
         in map failing [["b", "a"], ["new"]]
                `shouldBe` [Just (at 5, "no such head"), Nothing]

    it "tells of no failure of an ancestry read that answered since" $
        let paces =
                ancestryAnswered "a" "holds" $
                    ancestryFailed (at 3) "a" "no route" (freshPaces :: Paces Text Text)
         in (ancestryTold paces, failingSince (prsOf []) (prsOf []) ["a"] paces)
                `shouldBe` (Map.singleton "a" "holds", Nothing)

    it "tells since when the query of the items' PRs fails, and why" $
        failingSince ofApi items [] (pacesAfter [Right [], Left "HTTP 502"])
            `shouldBe` Just (at 70, "acme/web: HTTP 502")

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
                let calls = ticksOver 7200 answers [] both items [(0, "a")]
                    queries = [(after, (list, asked)) | (after, Queried list asked) <- calls]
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
                    gaps query =
                        let times = [after | (after, query') <- queries, query' == query]
                         in zipWith (-) (drop 1 times) times
                annotateShow calls
                cover
                    30
                    "a limit spent for long"
                    (any (\(failed, reset) -> reset > failed + 600) resets)
                early === []
                assert
                    (all (>= 60) (foldMap gaps [(OfRuns, api), (OfRuns, web), (OfItems, web)]))

        it
            "leaves out a PR whose merge state GitHub has not told, but not one it does not show"
            $ shownAfter [[(2, NotToldYet), (3, Known NotShown)]]
                `shouldBe` ([("second", False)], [])

        it "tells of a PR seen merged, though the reply before had not told of it yet" $
            shownAfter
                [ [(2, NotToldYet), (3, NotToldYet)]
                , [(2, Known (Told (pull (MergedAt (at 9))))), (3, NotToldYet)]
                ]
                `shouldBe` ([("first", True)], [("first", True)])

        it
            "gives when the older of a PR's last two replies was asked for, if that one tells of it"
            $ askedSince
                items
                ( ofItems . pacesAfter . map Right $
                    [ [(2, Known NotShown), (3, Known NotShown)]
                    , [(2, Known NotShown), (3, NotToldYet)]
                    , [(2, Known NotShown), (3, Known NotShown)]
                    ]
                )
                `shouldBe` Map.singleton "first" (at 65)

        it "gives no such time after one reply" $
            askedSince items (ofItems (pacesAfter [Right [(2, Known NotShown)]]))
                `shouldBe` Map.empty

data Answer
    = Tells
    | -- | The query fails, the limit then spent until this time, if that is still to come.
      Fails UTCTime
    deriving stock (Show)

-- | An approved PR of 'api', then one of 'web'.
both :: [(Lineage, HeldPr)]
both =
    readyPrs
        [ engineer "r1" (ready one)
        , engineer "r2" (ready (Url "https://github.com/acme/web/pull/2"))
        ]

-- | That of 'api' alone.
ofApi :: [(Lineage, HeldPr)]
ofApi = take 1 both

-- | The limit's reset that the answer leaves, and what the watch is told.
replyOf :: Answer -> (UTCTime, Either Text (PullsReply ItemAnswer))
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
    ticksOver long answers failing ofApi items (map (0,) pairs)

{- | The calls of a watch over so many seconds, and when each came: it ticks each
10 s, and its queries get these answers in order, then only good ones. It reads
each of these pairs from its time on until it tells, one that is listed as
failing only after as many failures.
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
        unfoldr tick (0, at 0, answers, (failing, pairs), freshPaces :: Paces Text ())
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
                        , listAnswered now list key (Heard now <$> told) paces
                        )
                    )
            Just (ReadAncestry pair ())
                | pair `elem` fails ->
                    ( (after, Just (Ancestry pair))
                    ,
                        ( next
                        , reset
                        , left
                        , (delete pair fails, unread)
                        , ancestryFailed now pair "no route" paces
                        )
                    )
                | otherwise ->
                    ( (after, Just (Ancestry pair))
                    , (next, reset, left, (fails, filter ((/= pair) . snd) unread), paces)
                    )
      where
        now = addUTCTime after (at 0)
        next = after + 10
    arrived after unread = [(pair, ()) | (arrives, pair) <- unread, arrives <= after]

{- | The items' PRs the newest of these replies tells of, then those of the one
before, each with whether GitHub shows it.
-}
shownAfter :: [[(Natural, ItemAnswer)]] -> ([(Text, Bool)], [(Text, Bool)])
shownAfter =
    bimap shown shown
        . nowAndBefore (Approver approver) items
        . ofItems
        . pacesAfter
        . map Right
  where
    shown half = [(name, isJust stands) | ((name, _), stands) <- half.pulls]

{- | A watch of the items' PRs after these replies, or why there was none, each
asked for 60 s after the one before and 5 s on its way. A failure comes last:
the limit is asked for after it.
-}
pacesAfter :: [Either Text [(Natural, ItemAnswer)]] -> Paces Text ()
pacesAfter = foldl' told freshPaces . zip [0, 65 ..]
  where
    told before (after, answers) =
        case tickCall (at after) ([] :: [(Text, ItemPr)]) items [] before of
            Just (ReadPulls list key _ _) ->
                listAnswered
                    (at (after + 5))
                    list
                    key
                    (Heard (at after) . PullsRead repo <$> answers)
                    before
            Just CheckLimit -> error "the limit is asked for, though no query failed"
            Just (ReadAncestry _ _) -> error "an ancestry read is made, though none is due"
            Nothing -> error "no query is due a minute after the last one"

genAnswer :: Gen Answer
genAnswer =
    Gen.frequency
        [ (2, pure Tells)
        , (2, pure (Fails (at 0)))
        , (1, Fails . at <$> Gen.integral (Range.linear 0 7000))
        ]
