-- | Which items chief's inbox holds, and which of them a watch prints.
module State.Protocol.InboxSpec (spec) where

import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Hedgehog (Gen, assert, cover, forAll, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.FlowName (FlowName (EngineerFlow))
import State.Login (Login (..))
import State.Protocol.Inbox
import State.Protocol.Lineage (Member (..))
import State.Protocol.LineageGen
import State.Protocol.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
 )
import State.Protocol.Pull (
    Approval (..),
    Approver (..),
    Block (..),
    PullState (..),
    WhyNoApprover (..),
 )
import State.Protocol.PullGen (headSha)
import State.Protocol.Snapshot (Found (..), PullRead (..), PullRow (..))
import State.Protocol.Waiting (Ending (..), OverRun (..), Root (..))
import State.Run.Ask (QId (..))
import State.Run.ChiefEvent (
    Act (Answered, Archived, Revived, Seen, Taken, Told),
    ChiefEvent (..),
    ItemKey (..),
 )
import State.Run.ChiefEvent qualified as ChiefEvent (Act (Merged))
import State.Run.Event (
    Envelope,
    Event (Chief, HandedOver),
    Handover (..),
    HandoverReason (Context),
    SessionId (..),
 )
import State.Run.EventGen (inSession, lineOf, run, runId, start, verbatim)
import State.Run.Id (Digest (..))
import State.Run.Observation (ErrorKind (RateLimited))
import State.Run.Trigger (Trigger (ByInit))
import State.Step.Artifact (Repo (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Inbox" $ do
    describe "itemsOf" $ do
        it "has nothing for a run over whose session is gone, a stopped one after a day" $
            [ shown (days 3) [] [owner events]
            | events <- [finished, ready one <> finished, [stopped]]
            ]
                `shouldBe` [[], [], []]

        it "asks to archive a finished run whose session is open, none while its PR is" $
            [ kinds
                (days 1)
                (alive Resting)
                [root]
                [(pull state) {read = PullRead (rootOf root) one (Found headSha state)}]
            | let root = owner (ready one <> finished)
            , state <- [Merged (at 9), Closed, Held minBound]
            ]
                `shouldBe` [ [AgentAtWork, RunDone]
                           , [AgentAtWork, RunDone, PrWaiting]
                           , [AgentAtWork, PrWaiting]
                           ]

        it "tells of a stopped run for a day, but not of one chief closed" $
            [ shown (hours 23) [] [root]
            | root <- [owner [stopped], closedByChief (owner [])]
            ]
                `shouldBe` [[RunStoppedEarly], []]

        it "has one line for the agents gone for a day, who used their answers or not" $
            [ (showing.kind, showing.todo, length showing.items)
            | showing <-
                openAt
                    (days 2)
                    chief'
                    []
                    (items (days 2) [] [led (runId name) start [] | name <- ["r1", "r2"]] [])
            ]
                `shouldBe` [(LostQuiet, ArchiveDead, 2)]

        it "has nothing for a run it cannot read" $
            shown (days 2) [] [Unread (runId "r1")] `shouldBe` []

        it "tells of a lost lead 5 minutes after the last line of its run" $
            [shown (addUTCTime wait (at 1)) [] [owner []] | wait <- [299, 300]]
                `shouldBe` [[], [LostOther]]

        it "wakes for a lost lead after a handover, and again once a successor died too" $ do
            let handed = owner [handover]
                died = owner [handover, sessionBy (ByInit Nothing)]
                keys root = map keyOf (items (hours 1) [] [root] [])
            map (length . keys) [handed, died] `shouldBe` [1, 1]
            Set.size (Set.fromList (concatMap keys [owner [], handed, died])) `shouldBe` 3

        it "revives only the agents a chief launched" $
            map
                (actOf . kindOf)
                ( itemsOf
                    (hours 1)
                    (facts [] [owner []] []) {launched = Set.singleton (runId "r1")}
                )
                `shouldBe` [Revive]

        it "calls no lead lost while it runs, or while the sessions are not all told" $
            [ map kindOf (itemsOf (hours 1) (facts [] [owner []] []) {listing})
            | listing <- [Whole (running "/t" (alive Resting)), Partial "why" []]
            ]
                `shouldBe` [[AgentAtWork], [SessionsBlind]]

        it "has nothing for a session with no run, at a dialog too" $
            shown
                (hours 1)
                [live "admin" (AtDialog "permission"), live "admin2" (Asking "Ok?")]
                []
                `shouldBe` []

        it "tells of a merged PR only while its owner lives and did not move since" $
            [ kinds
                (hours 1)
                sessions
                [root]
                [ (pull (Merged (at 20)))
                    { read = PullRead (rootOf root) one (Found headSha (Merged (at 20)))
                    }
                ]
            | (sessions, root) <-
                [ (alive Resting, owner (ready one))
                , (alive Resting, later 60 (owner (ready one)))
                , ([], owner (ready one))
                ]
            ]
                `shouldBe` [[AgentAtWork, PrMergedUntold], [AgentAtWork], [LostOther]]

        it "calls a check slow an hour after the push, never when that is not known" $
            [ kinds now' [] [] [(pull ChecksRunning) {pushed}]
            | (now', pushed) <-
                [(hours 1, Just (at 0)), (at 3599, Just (at 0)), (hours 9, Nothing)]
            ]
                `shouldBe` [[PrCheckSlow], [PrWaiting], [PrWaiting]]

    describe "openAt" $ do
        it "shows an item until an act consumes it, for good" $ hedgehog $ do
            item <- forAll genItem
            wait <- forAll genWait
            act <- forAll (Gen.element [Answered, ChiefEvent.Merged, Archived, Seen])
            visible wait [] item === True
            visible wait [by chief' (Acted act (pure (keyOf item)))] item === False

        it "hides one told for 15 minutes, then until its agent rests" $ hedgehog $ do
            seen <- forAll (Gen.element [NotSeen, AtWork, Idle Nothing])
            wait <- forAll genWait
            act <- forAll (Gen.element [Told, Revived])
            let item = PullItem (row Conflicting) seen
            cover 10 "again" (wait >= 900 && seen /= AtWork)
            visible wait [by chief' (Acted act (pure (keyOf item)))] item
                === (wait >= 900 && seen /= AtWork)

        it "holds a claim for 30 minutes, for its own session alone" $ hedgehog $ do
            item <- forAll genItem
            wait <- forAll genWait
            session <- forAll (Gen.element [chief', SessionId "older"])
            cover 10 "held" (wait < 1800 && session == chief')
            visible wait [by session (Acted Taken (pure (keyOf item)))] item
                === (wait >= 1800 || session /= chief')

        it "sends an item to the user from its third print on" $ hedgehog $ do
            item <- forAll genItem
            prints <- forAll (Gen.int (Range.linear 0 5))
            map
                (.todo)
                ( openAt
                    (at 9)
                    chief'
                    (replicate prints (by chief' (ItemsShown (pure (keyOf item)))))
                    [item]
                )
                === [if prints < 2 then actOf (kindOf item) else ShowUser]

    describe "keyOf" $ do
        it "gives two kinds two keys" $ hedgehog $ do
            (a, b) <- forAll ((,) <$> genItem <*> genItem)
            cover 50 "two kinds" (kindOf a /= kindOf b)
            if kindOf a == kindOf b then assert True else keyOf a /== keyOf b

        it "keeps the key of every kind that wakes chief" $
            [ (kindOf item, digest) | item <- samples, ItemKey (Digest digest) <- [keyOf item]
            ]
                `shouldBe` [ (Question, "dd23091c5a0d83e9")
                           , (LostLaunched, "b1eb6537a641b3fe")
                           , (LostOther, "5bb039bb384e7e46")
                           , (LostQuiet, "99e95abcc2f2d6f0")
                           , (RunDone, "232d63ddcfea5f63")
                           , (RunStoppedEarly, "6241b67a18404336")
                           , (TurnFailed, "1f527761e7f9434a")
                           , (PrMergedUntold, "6528c191ee5c2059")
                           , (PrConflict, "2df3b439b611930d")
                           , (PrRed, "c13ba564ee96a94c")
                           , (PrWords, "9d52d281705f1e38")
                           , (PrReviewless, "50513641d9f9433c")
                           , (PrBlocked, "ee86adead4651acf")
                           , (PrApproved, "48c7d5aa1623820d")
                           , (PrCheckSlow, "0dc9e3261c1819f3")
                           , (MainBroken, "97100f76036ead27")
                           , (PrMissing, "e74748e564e94931")
                           , (NoApproverSet, "def8a7e8ceb9e601")
                           , (SessionsBlind, "3d664eddbbe3612e")
                           , (GitHubBlind, "207def02c3c0e0b8")
                           ]

    it "names an act for every kind, and leaves two alone" $
        filter ((== LeaveAlone) . actOf) [minBound ..]
            `shouldBe` [AgentAtWork, PrWaiting]
  where
    genItem = Gen.element samples

-- | One item of each kind that wakes chief.
samples :: [Item]
samples =
    [ QuestionItem (openQuestion (QId run 3) Nothing)
    , LostLead r1 3 True
    , LostLead r1 3 False
    , QuietLead r1 3
    , OverItem (OverRun r1 Nothing EndFinished) 3 NotSeen
    , OverItem (OverRun r1 Nothing EndStopped) 3 NotSeen
    , ErroredItem r1 3 RateLimited "limit"
    ]
        <> [ PullItem (row state) NotSeen
           | state <-
                [ Merged (at 3)
                , Conflicting
                , Red (pure "ci")
                , Commented (at 3)
                , Ready
                , Blocked ByRule
                , Approved (Approval headSha (at 3)) []
                ]
           ]
        <> [ SlowCheck (row ChecksRunning) NotSeen
           , MainRed (Repo "acme" "api") headSha
           , PrNotFound one
           , ApproverMissing NotNamed
           , SessionsUnread (at 3) "why"
           , GitHubUnread (at 3) "why"
           ]

r1 :: Root
r1 = Root (runId "r1") EngineerFlow Nothing

row :: PullState -> PullRow
row state =
    PullRow
        { state
        , root = r1
        , session = Just leadSession
        , url = one
        , head = headSha
        }

pull :: PullState -> PullNow
pull state =
    PullNow
        (PullRead (rootOf (owner (ready one))) one (Found headSha state))
        Nothing

owner :: [Event] -> Member
owner = led (runId "r1") start . map (leadSession,)

handover :: Event
handover = HandedOver (Handover Context (verbatim "half") (pure (verbatim "rest")))

chief' :: SessionId
chief' = SessionId "chief"

alive :: Activity -> [LiveSession]
alive activity = [live "a" activity]

facts :: [LiveSession] -> [Member] -> [PullNow] -> Facts
facts sessions members pulls =
    Facts
        { chief = chief'
        , launched = mempty
        , members
        , unreadRoots = []
        , listing = Whole (running "/t" sessions)
        , github = GitHub (Approver (Login "maria")) [] pulls Nothing
        }

items :: UTCTime -> [LiveSession] -> [Member] -> [PullNow] -> [Item]
items now sessions members = itemsOf now . facts sessions members

kinds :: UTCTime -> [LiveSession] -> [Member] -> [PullNow] -> [Kind]
kinds now sessions members = map kindOf . items now sessions members

shown :: UTCTime -> [LiveSession] -> [Member] -> [Kind]
shown now sessions members = kinds now sessions members []

hours, days :: NominalDiffTime -> UTCTime
hours n = addUTCTime (n * 3600) (at 0)
days = hours . (* 24)

-- | A line of chief's run, logged at the start by this session.
by :: SessionId -> ChiefEvent -> Envelope
by session = inSession session . lineOf run 0 . Chief

visible :: NominalDiffTime -> [Envelope] -> Item -> Bool
visible wait logged item = not (null (openAt (addUTCTime wait (at 0)) chief' logged [item]))

genWait :: Gen NominalDiffTime
genWait = Gen.element [0, 899, 900, 1799, 1800, 90000]
