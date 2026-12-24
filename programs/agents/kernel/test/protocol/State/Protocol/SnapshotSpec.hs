-- | Which rows a chief's snapshot has, and when a watch prints it.
module State.Protocol.SnapshotSpec (spec) where

import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (UTCTime, addUTCTime)
import Hedgehog (Gen, annotateShow, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.FlowName (FlowName (EngineerFlow), LedFlow (TenX))
import State.Protocol.Lineage (Member (..))
import State.Protocol.LineageGen (
    at,
    closedByChief,
    finished,
    later,
    leadSession,
    led,
    one,
    ready,
    rootOf,
    sessionEnd,
    stopped,
    tenX,
 )
import State.Protocol.Pull (
    Approval (..),
    Approver (..),
    Block (..),
    Hold (..),
    PullState (..),
    WhyNoApprover (..),
 )
import State.Protocol.PullGen (approvedSha, headSha)
import State.Protocol.Snapshot
import State.Protocol.Waiting (
    Ending (..),
    OpenQuestion (..),
    OverRun (..),
    Root (..),
 )
import State.Run.Ask (
    Above (TheUser),
    Kind (Pick),
    QId (..),
    Question (..),
    Reply (Chose),
 )
import State.Run.Event (
    Asker (Itself),
    Asking (..),
    Decider (UserSaid),
    Event (Answered, Asked, Forwarded),
    StateName (..),
 )
import State.Run.Event qualified as Event (Start (..))
import State.Run.EventGen (oneLine, runId, start, verbatim)
import State.Step.Artifact (Repo (..), RunFlow (Leads))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Snapshot" $ do
    describe "snapshot" $ do
        it "has a row for a PR someone is to act on, none for one that waits or is gone" $
            [ state
            | state <-
                [ Closed
                , OtherBase
                , Draft
                , ChecksRunning
                , Conflicting
                , Red ("ci-ok" :| [])
                , ChangesRequested (at 20)
                , Commented (at 20)
                , CheckMissing ("ci-ok" :| [])
                , Ready
                , Blocked ByRule
                , Held SomeoneAtWork
                , approved
                ]
            , not (null (seen (Found headSha state)).pulls)
            ]
                `shouldBe` [ Conflicting
                           , Red ("ci-ok" :| [])
                           , ChangesRequested (at 20)
                           , Commented (at 20)
                           , CheckMissing ("ci-ok" :| [])
                           , Ready
                           , Blocked ByRule
                           , Held SomeoneAtWork
                           , approved
                           ]

        it "names a PR's root run, the session that leads it and its head" $
            (seen (Found headSha approved)).pulls
                `shouldBe` [ PullRow
                                { state = approved
                                , root = Root (runId "r1") EngineerFlow Nothing
                                , session = Just leadSession
                                , url = one
                                , head = headSha
                                }
                           ]

        it "names a PR GitHub does not show once, however many runs handed it over" $
            let shown =
                    snapshot
                        (at 0)
                        approver
                        []
                        []
                        [ PullRead (rootOf (led (runId run) start [])) one NotFound
                        | run <- ["r1", "r2"]
                        ]
             in (shown.pulls, shown.notFound) `shouldBe` ([], [one])

        it
            "keeps the runs over whose session is open"
            $ (mergedAt (at 0) (at 0) [owner (ready one <> finished)]).over
                `shouldBe` [ OverRun
                                (Root (runId "r1") EngineerFlow Nothing)
                                (Just leadSession)
                                EndFinished
                           ]

        it "keeps a question until it is answered, its agent back at work or not" $
            [ map (.question.qid) (mergedAt (at 0) (at 0) [owner events]).questions
            | events <- [take 2 relayedAnswer, relayedAnswer]
            ]
                `shouldBe` [[question.qid], []]

    describe "a merged PR" $ do
        it "shows from the chief's start on, not when merged before it" $
            [ length (mergedAt merge chief [owner (ready one)]).pulls
            | (merge, chief) <- [(at 20, at 20), (at 20, at 21)]
            ]
                `shouldBe` [1, 0]

        it "shows until an owner that goes on moves after the merge" $
            map
                (length . (.pulls) . mergedAt (at 20) (at 0) . pure)
                [owner (ready one), later 15 (owner (ready one)), later 60 (owner (ready one))]
                `shouldBe` [1, 1, 0]

        it "shows until the session of an owner that is over ends, whenever it got over" $
            [ length (mergedAt (at 20) (at 0) [root]).pulls
            | wait <- [0, 60]
            , over <- [finished, [stopped]]
            , end <- [[], [sessionEnd]]
            , let root = later wait (owner (ready one <> over <> end))
            ]
                `shouldBe` [1, 0, 1, 0, 1, 0, 1, 0]

        it "still shows when its ended session leads another run since" $
            length
                ( mergedAt
                    (at 20)
                    (at 0)
                    [ owner (ready one <> finished <> [sessionEnd])
                    , later 60 (led (runId "r2") start [])
                    ]
                ).pulls
                `shouldBe` 1

        it "still shows once chief closed another run of its owner's session" $
            length
                ( mergedAt
                    (at 20)
                    (at 0)
                    [ owner (ready one <> finished)
                    , closedByChief (later 60 (led (runId "r2") start [(leadSession, stopped)]))
                    ]
                ).pulls
                `shouldBe` 1

        it "shows for a 10x that goes on, though it moved since for a sibling task" $
            map
                (length . (.pulls) . mergedAt (at 20) (at 0) . pure)
                [tenX [] [], later 60 (tenX [] [])]
                `shouldBe` [1, 1]

        it "shows for a 10x that is over until its session ends" $
            [ length
                (mergedAt (at 20) (at 0) [later 60 (led (runId "r1") by10x lines')]).pulls
            | lines' <- map (leadSession,) <$> [[stopped], [stopped, sessionEnd]]
            ]
                `shouldBe` [1, 0]

    describe "watchStep" $ do
        it "prints every line of the first read at once when no snapshot was seen yet" $
            watchStep (at 0) (watchFrom (at 0) Nothing) (got "ab")
                `shouldBe` Print (Set.fromList "ab") (Set.fromList "ab")

        it "reads a new line again after 15 s, and prints it alone when it stands" $
            run' [got "ab", got "ab"] `shouldBe` ([15], Just (prints "b" "ab"))

        it "prints no line that is gone, or another, at the second read" $
            map
                run'
                [ [got "ab", got "a"]
                , [got "ab", got "ac"]
                , [got "ab", ReadFailed, got "ab"]
                ]
                `shouldBe` [([15, 60], Nothing), ([15, 15], Nothing), ([15, 60, 15], Nothing)]

        it "prints a line that stands though others change, and leaves those unseen" $
            run' [got "abc", got "abx"] `shouldBe` ([15], Just (prints "b" "ab"))

        it "prints a line that left and came back" $
            run' [got "", got "a", got "a"] `shouldBe` ([60, 15], Just (prints "a" "a"))

        it "ends with no line that left in its digest, however it ends" $
            map
                (run' . (got "" :))
                [[LimitedUntil (at 9000), ReadFailed], replicate 5 ReadFailed]
                `shouldBe` [ ([60, 6540], Just (TimeIsUp Set.empty))
                           , ([60, 60, 120, 240, 300], Just (GiveUp Set.empty))
                           ]

        it "waits longer after each failure, up to 5 min, and gives up at the fifth" $
            run' (replicate 5 ReadFailed)
                `shouldBe` ([60, 120, 240, 300], Just (GiveUp (Set.fromList "a")))

        it "counts the failures in a row alone" $
            run' (replicate 4 ReadFailed <> [got "a", ReadFailed])
                `shouldBe` ([60, 120, 240, 300, 60, 60], Nothing)

        it "sleeps to GitHub's reset, a poll at least, and counts no failure" $
            run' [LimitedUntil (at 600), LimitedUntil (at 0), ReadFailed]
                `shouldBe` ([600, 60, 60], Nothing)

        it
            "ends after 110 minutes, sleeping no longer than that, a new line still unseen"
            $ run' [LimitedUntil (at 9000), got "ab"]
                `shouldBe` ([6600], Just (TimeIsUp (Set.fromList "a")))

        it "never prints a departure, however long it watches" . hedgehog $ do
            now <- forAll (at <$> Gen.integral (Range.linear 0 20000))
            before <- forAll genLines
            left <- forAll (Set.fromList <$> Gen.subsequence (Set.toList before))
            case watchStep now (watchFrom (at 0) (Just before)) (Got left) of
                Print _ _ -> failure
                GiveUp _ -> failure
                TimeIsUp digest -> (now >= at 6600, digest) === (True, left)
                ReadAgain _ _ -> assert (now < at 6600)

        it
            "prints just the lines two reads in a row found that were not seen, or left since"
            . hedgehog
            $ do
                attempts <- forAll (Gen.list (Range.linear 0 12) genAttempt)
                let (waits, end) = run' attempts
                    -- Each attempt but the last made was waited after.
                    made = take (length waits + 1) attempts
                    reads' = [found | Got found <- made]
                    news = case reverse made of
                        Got final : Got before : _ ->
                            Set.filter
                                (\line -> line /= 'a' || any (Set.notMember line) reads')
                                (Set.intersection final before)
                        _ -> Set.empty
                annotateShow end
                cover 10 "prints" (not (Set.null news))
                cover 10 "does not" (Set.null news)
                case end of
                    Just (Print new digest) -> do
                        new === news
                        assert (new `Set.isSubsetOf` digest)
                        assert (all (digest `Set.isSubsetOf`) (take 1 (reverse reads')))
                    _ -> news === Set.empty

        it
            "prints each new line once, whatever ends a watch before the next takes its digest"
            . hedgehog
            $ do
                arrivals <- forAll (Gen.list (Range.constant 0 8) genLines)
                let grown = scanl Set.union (Set.fromList "a") arrivals
                    final = last grown
                troubled <- forAll (traverse (\found -> (<> [Got found]) <$> genTrouble) grown)
                -- Reads enough for each line to be confirmed in a watch of its own.
                let attempts = concat troubled <> replicate (2 * Set.size final) (Got final)
                    ends = chained (Set.fromList "a") attempts
                cover 10 "many at different times" (Set.size (Set.fromList grown) > 3)
                cover 10 "ended by a print" (not (null [() | Print _ _ <- ends]))
                cover 10 "ended by time" (not (null [() | TimeIsUp _ <- ends]))
                cover 10 "ended by failures" (not (null [() | GiveUp _ <- ends]))
                sort (concat [Set.toList new | Print new _ <- ends])
                    === Set.toList (Set.delete 'a' final)
  where
    got = Got . Set.fromList
    prints new digest = Print (Set.fromList new) (Set.fromList digest)
    by10x = start {Event.flow = Leads TenX}
    approver = NoApprover NotNamed
    approved = Approved (Approval approvedSha (at 10)) []
    owner = led (runId "r1") start . map (leadSession,)
    question = Question (QId (runId "r1") 2) Pick (oneLine "Which?")
    relayedAnswer =
        [ Asked (Asking question (StateName "context") Itself) mempty
        , Forwarded question.qid TheUser
        , Answered question.qid (Chose "A") TheUser (UserSaid (verbatim "K2 A"))
        ]
    seen found =
        snapshot
            (at 0)
            approver
            [owner (ready one)]
            [Repo "acme" "api"]
            [PullRead (rootOf (owner (ready one))) one found]

-- | The snapshot of a chief that started then, once 'one' of the first run was merged at this time.
mergedAt :: UTCTime -> UTCTime -> [Member] -> Snapshot
mergedAt merge chiefStarted members =
    snapshot
        chiefStarted
        (NoApprover NotNamed)
        members
        []
        [ PullRead lineage one (Found headSha (Merged merge))
        | lineage <- take 1 (mapMaybe read' members)
        ]
  where
    read' = \case
        Read lineage -> Just lineage
        Unread _ -> Nothing

{- | How long a watch that has seen @a@ sleeps after each of these reads, which
take no time, and how it ends, if it does.
-}
run' :: [Attempt Char] -> ([Integer], Maybe (Step Char))
run' = go (at 0) (watchFrom (at 0) (Just (Set.singleton 'a')))
  where
    go now watch = \case
        [] -> ([], Nothing)
        attempt : rest -> case watchStep now watch attempt of
            ReadAgain gap next ->
                let (gaps, end) = go (addUTCTime gap now) next rest
                 in (round gap : gaps, end)
            end -> ([], Just end)

{- | How each watch over these reads ends, the next started at once with the
digest it ended with. The reads take no time, the sleeps between them do.
-}
chained :: Set Char -> [Attempt Char] -> [Step Char]
chained = go (at 0) . watchFrom (at 0) . Just
  where
    go now watch = \case
        [] -> []
        attempt : rest ->
            let step = watchStep now watch attempt
                after digest = step : go now (watchFrom now (Just digest)) rest
             in case step of
                    ReadAgain gap next -> go (addUTCTime gap now) next rest
                    Print _ digest -> after digest
                    TimeIsUp digest -> after digest
                    GiveUp digest -> after digest

-- | What goes wrong before a read, if anything: alone, the last two each end a watch.
genTrouble :: Gen [Attempt Char]
genTrouble =
    Gen.element
        [ []
        , [ReadFailed]
        , replicate 5 ReadFailed
        , -- Past the end of every watch of a test.
          [LimitedUntil (at 1000000)]
        ]

genAttempt :: Gen (Attempt Char)
genAttempt =
    Gen.frequency
        [ (8, Got <$> genLines)
        , (1, pure ReadFailed)
        , (1, pure (LimitedUntil (at 100)))
        ]

genLines :: Gen (Set Char)
genLines = Set.fromList <$> Gen.subsequence "abcdef"
