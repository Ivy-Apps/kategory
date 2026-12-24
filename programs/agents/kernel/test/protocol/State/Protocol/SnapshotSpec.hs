-- | Which rows a chief's snapshot has, and when a watch prints it.
module State.Protocol.SnapshotSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (mapMaybe)
import Data.Time (UTCTime, addUTCTime)
import Hedgehog (Gen, annotateShow, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.FlowName (FlowName (EngineerFlow), LedFlow (TenX))
import State.Protocol.Lineage (Member (..))
import State.Protocol.LineageGen (
    at,
    finished,
    later,
    leadSession,
    led,
    note,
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
    Hold (..),
    PullState (..),
    WhyNoApprover (..),
 )
import State.Protocol.PullGen (approvedSha, headSha)
import State.Protocol.Snapshot
import State.Protocol.Waiting (
    Ending (..),
    Lead (..),
    Relayed (..),
    RelayedBy (..),
    Report (..),
    Root (..),
    Row (..),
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
                , NoRequiredCheck
                , MainRed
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
                           , NoRequiredCheck
                           , MainRed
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

        it "counts a PR GitHub does not show, with no row of its own" $
            let shown = seen NotFound in (shown.pulls, shown.notFound) `shouldBe` ([], 1)

        it
            "keeps the runs over and the unreadable, not their PRs, transcripts or silence"
            $ (mergedAt (at 0) (at 0) [owner (ready one <> finished), Unread (runId "r2")]).waiting
                `shouldBe` Report
                    { rows =
                        [ OverRow
                            (Root (runId "r1") EngineerFlow Nothing)
                            (Just (Lead leadSession Nothing))
                            EndFinished
                            (at 6)
                        ]
                    , silent = 0
                    , older = 0
                    , unreadable = 1
                    }

        it "keeps an unmoved answer until its agent works, less its transcript" $
            map
                ( (.rows)
                    . (.waiting)
                    . mergedAt (at 0) (at 0)
                    . pure
                    . owner
                    . (relayedAnswer <>)
                )
                [[], [sessionEnd], [note]]
                `shouldBe` [[unmovedAnswer], [unmovedAnswer], []]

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
        it "prints the first snapshot at once when nothing was seen yet" $
            watchStep (at 0) (watchFrom (at 0) Nothing) (Got 'a') `shouldBe` PrintIt

        it "reads a change again after 15 s, and prints it when it stands" $
            run' [Got 'b', Got 'b'] `shouldBe` ([15], Just PrintIt)

        it "prints no change that is back, or another, at the second read" $
            map run' [[Got 'b', Got 'a'], [Got 'b', Got 'c'], [Got 'b', Got 'c', Got 'c']]
                `shouldBe` [([15, 60], Nothing), ([15, 15], Nothing), ([15, 15], Just PrintIt)]

        it "waits longer after each failure, up to 5 min, and gives up at the fifth" $
            run' (replicate 5 ReadFailed) `shouldBe` ([60, 120, 240, 300], Just GiveUp)

        it "counts the failures in a row alone" $
            run' (replicate 4 ReadFailed <> [Got 'a', ReadFailed])
                `shouldBe` ([60, 120, 240, 300, 60, 60], Nothing)

        it "sleeps to GitHub's reset, a poll at least, and counts no failure" $
            run' [LimitedUntil (at 600), LimitedUntil (at 0), ReadFailed]
                `shouldBe` ([600, 60, 60], Nothing)

        it "ends after 110 minutes, sleeping no longer than that" $
            run' [LimitedUntil (at 9000), Got 'a'] `shouldBe` ([6600], Just TimeIsUp)

        it "never prints what was seen, however long it watches" . hedgehog $ do
            now <- forAll (at <$> Gen.integral (Range.linear 0 20000))
            case watchStep now (watchFrom (at 0) (Just 'a')) (Got 'a') of
                PrintIt -> failure
                GiveUp -> failure
                TimeIsUp -> assert (now >= at 6600)
                ReadAgain _ _ -> assert (now < at 6600)

        it "prints only a snapshot unlike the seen one that two reads in a row found"
            . hedgehog
            $ do
                attempts <- forAll (Gen.list (Range.linear 0 12) genAttempt)
                let (waits, end) = run' attempts
                    -- Each attempt but the last made was waited after.
                    made = take (length waits + 1) attempts
                annotateShow end
                cover 10 "prints" (end == Just PrintIt)
                cover 10 "does not" (end /= Just PrintIt)
                case (end, reverse made) of
                    (Just PrintIt, Got final : before : _) -> do
                        assert (final /= 'a')
                        before === Got final
                    (Just PrintIt, _) -> failure
                    _ -> pure ()
  where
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
    unmovedAnswer =
        UnmovedRow
            ( Relayed
                (Root (runId "r1") EngineerFlow Nothing)
                (Just (Lead leadSession Nothing))
                question
                ByTheUser
                4
                (at 4)
            )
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
run' = go (at 0) (watchFrom (at 0) (Just 'a'))
  where
    go now watch = \case
        [] -> ([], Nothing)
        attempt : rest -> case watchStep now watch attempt of
            ReadAgain gap next ->
                let (gaps, end) = go (addUTCTime gap now) next rest
                 in (round gap : gaps, end)
            end -> ([], Just end)

genAttempt :: Gen (Attempt Char)
genAttempt =
    Gen.frequency
        [ (8, Got <$> Gen.element ['a', 'b', 'c'])
        , (1, pure ReadFailed)
        , (1, pure (LimitedUntil (at 100)))
        ]
