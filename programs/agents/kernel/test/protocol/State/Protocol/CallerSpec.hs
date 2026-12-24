module State.Protocol.CallerSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import Data.Time (addUTCTime)
import Hedgehog (Gen, annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Fuel (Fuel (Balanced))
import State.Protocol.Caller
import State.Run.Ask (Link (Direct), Parent (..), Principal (..))
import State.Run.Event (
    Envelope (..),
    Event (Started, Stopped),
    LedFlow (..),
    RunFlow (..),
    RunId,
    SessionId (..),
    Shape (OwnPr),
    Start (..),
    Stop (..),
    StopCause (Gave),
    StopReason (Blocked),
 )
import State.Run.EventGen (
    fuelSet,
    genShape,
    genStop,
    inSession,
    lineOf,
    runId,
    sessionBegun,
    start,
 )
import State.Run.Fold (replay)
import State.Run.Id (AgentId (..))
import State.Run.RunGen (enoughIn, fleetGraph)
import State.Run.Trigger (StartSource (..), Trigger (..))
import State.Step.Artifact (PlanCall (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Caller" $ do
    describe "chiefRun" $ do
        it "gives the live fleet run of the user's that the session bound last" $
            chiefRun (Just mine) [fleet (led one)] `shouldBe` Right one

        it "is not decided by a session that only began in the run's worktree" $
            chiefRun
                (Just mine)
                [ fleet (led one) {begins = [(mine, ByInit Nothing), (theirs, ByHarness Startup)]}
                ]
                `shouldBe` Right one

        it "gives a reason of its own to each condition a passing run breaks" . hedgehog $ do
            passing <- forAll genPassing
            broken <- forAll Gen.enumBounded
            stop <- forAll genStop
            other <- forAll genOtherSession
            agent <- forAll genAgent
            let (caller, run, reason) = case broken of
                    TheSession -> (Nothing, passing, NoSession)
                    TheFlow ->
                        ( Just mine
                        , passing {ofFlow = Leads Engineer}
                        , NoFleetRun mine [(passing.run, Leads Engineer)]
                        )
                    TheUser -> (Just mine, passing {by = child}, NotUsers passing.run)
                    TheStop ->
                        ( Just mine
                        , passing {after = [Stopped stop]}
                        , RunOver passing.run (Halted stop)
                        )
                    TheEnd ->
                        (Just mine, passing {after = finish}, RunOver passing.run Finished)
                    TheBind -> (Just mine, passing {begins = []}, Unbound passing.run)
                    TheLeader ->
                        ( Just mine
                        , thenBound other Nothing passing
                        , LedBySession passing.run other
                        )
                    TheLead ->
                        ( Just mine
                        , thenBound mine (Just agent) passing
                        , LedBySubagent passing.run agent
                        )
            cover 2 "no session" (broken == TheSession)
            cover 2 "another flow" (broken == TheFlow)
            cover 2 "not the user's" (broken == TheUser)
            cover 2 "stopped" (broken == TheStop)
            cover 2 "finished" (broken == TheEnd)
            cover 2 "never bound" (broken == TheBind)
            cover 2 "another session's" (broken == TheLeader)
            cover 2 "a subagent's" (broken == TheLead)
            chiefRun (Just mine) [fleet passing] === Right passing.run
            chiefRun caller [fleet run] === Left reason

        it "is decided by the newest bind alone, whatever binds came before" . hedgehog $ do
            passing <- forAll genPassing
            earlier <- forAll (Gen.list (Range.linear 0 5) genBind)
            newest <- forAll genBind
            let decided begins = chiefRun (Just mine) [fleet passing {begins}]
            cover 10 "the caller's own" (newest == (mine, ByInit Nothing))
            cover 10 "another's or a subagent's" (newest /= (mine, ByInit Nothing))
            cover 10 "after others" (length earlier > 1)
            decided (earlier <> [newest]) === decided [newest]

        it "gives the run bound last of those that pass, in whatever order they come"
            . hedgehog
            $ do
                older <- forAll genPassing
                let newer = older {run = two, began = older.began + 100}
                runs <- forAll (Gen.shuffle [fleet older, fleet newer])
                chiefRun (Just mine) runs === Right two

        it "gives the run that passes, whatever other runs the session holds" . hedgehog $ do
            passing <- forAll genPassing
            others <- forAll (Gen.list (Range.linear 0 4) genRefused)
            runs <- forAll (Gen.shuffle (fleet passing : others))
            annotateShow runs
            cover 20 "beside others" (length others > 1)
            chiefRun (Just mine) runs === Right passing.run

        it "cannot tell while a run is unread and none passes" . hedgehog $ do
            refused <-
                forAll (Gen.list (Range.linear 0 4) (Gen.filter (/= unread) genRefused))
            runs <- forAll (Gen.shuffle (unread : refused))
            cover 20 "beside others" (length refused > 1)
            chiefRun (Just mine) runs === Left (CannotTell "seq 9")

        it "tells of the user's run bound last, before a child's bound later" $
            chiefRun
                (Just mine)
                [ fleet (thenBound theirs Nothing (led two)) {began = 100}
                , fleet (led one) {after = finish}
                , fleet (led three) {began = 200, by = child}
                ]
                `shouldBe` Left (LedBySession two theirs)

        it "names every run of another flow the session holds, oldest first" $
            chiefRun @()
                (Just mine)
                ( mapMaybe
                    (uncurry otherFlow)
                    [(two, Leads Engineer), (one, Leads Architect), (three, Leads Fleet)]
                )
                `shouldBe` Left (NoFleetRun mine [(two, Leads Engineer), (one, Leads Architect)])

    describe "ownRun" $ do
        it "gives the session's first user's run, past runs it only bound and children" $
            ownRun mine [begun two theirs user, begun three mine child, begun one mine user]
                `shouldBe` OwnRun one

        it "gives none when every run reads and the user started none in the session" $
            ownRun
                mine
                [begun two theirs user, begun three mine child, begun one mine (ByCaller OwnPr)]
                `shouldBe` NoOwnRun

        it "cannot tell when an earlier run does not read" $
            ownRun mine [begun two theirs user, Left "seq 1", begun one mine user]
                `shouldBe` OwnRunUnread

        it "cannot tell when an earlier run's first event is no start" $
            ownRun mine [Right (lineOf two 1 (fuelSet Balanced)), begun one mine user]
                `shouldBe` OwnRunUnread

        it "gives the same run whatever runs come later, unread ones too" . hedgehog $ do
            later <- forAll (Gen.list (Range.linear 0 5) genFirst)
            cover 10 "an unread one later" (Left "seq 1" `elem` later)
            ownRun mine (begun one mine user : later) === OwnRun one

        it
            "cannot tell past an unread run, whatever others' runs come before and any after"
            . hedgehog
            $ do
                others <- forAll (Gen.list (Range.linear 0 5) genOthers)
                later <- forAll (Gen.list (Range.linear 0 5) genFirst)
                cover 10 "its own one later" (begun two mine user `elem` later)
                ownRun mine others === NoOwnRun
                ownRun mine (others <> [Left "seq 1"] <> later) === OwnRunUnread

-- | A condition a passing run meets.
data Condition
    = TheSession
    | TheFlow
    | TheUser
    | TheStop
    | TheEnd
    | TheBind
    | TheLeader
    | TheLead
    deriving stock (Eq, Show, Enum, Bounded)

-- | A run as its log tells it: who started it, the sessions that began on it, then what else it logged.
data Logged = Logged
    { run :: RunId
    , ofFlow :: RunFlow
    , by :: Principal
    , began :: Integer
    -- ^ In seconds.
    , begins :: [(SessionId, Trigger)]
    , after :: [Event]
    }
    deriving stock (Eq, Show)

-- | A live fleet run of the user's, bound by the caller's session.
led :: RunId -> Logged
led run =
    Logged
        { run
        , ofFlow = Leads Fleet
        , by = user
        , began = 0
        , begins = [(mine, ByInit Nothing)]
        , after = []
        }

thenBound :: SessionId -> Maybe AgentId -> Logged -> Logged
thenBound session agent logged = logged {begins = logged.begins <> [(session, ByInit agent)]}

-- | The run as the kernel reads it back: its log replayed.
fleet :: Logged -> Candidate Text.Text
fleet logged = either (error . show) (`replayed` lines') (replay fleetGraph lines')
  where
    lines' =
        NonEmpty.zipWith
            (flip ($))
            (0 :| [1 ..])
            ( inSession mine
                . at (Started start {flow = logged.ofFlow, principal = logged.by})
                :| [ inSession session . at (sessionBegun trigger)
                   | (session, trigger) <- logged.begins
                   ]
                <> map at logged.after
            )
    at event n =
        let line = lineOf logged.run n event
         in line {ts = addUTCTime (fromIntegral logged.began) line.ts}

unread :: Candidate Text.Text
unread = unreadable "seq 9"

-- | A run's first event, in this session, for this principal.
begun :: RunId -> SessionId -> Principal -> Either Text.Text Envelope
begun run session principal =
    Right (inSession session (lineOf run 1 (Started start {principal})))

-- | A fleet run's way from its start to its end.
finish :: [Event]
finish = fuelSet Balanced : enoughIn "fleet"

-- | A run that passes for 'mine', whatever sessions bound it before.
genPassing :: Gen Logged
genPassing = do
    shape <- genShape
    earlier <- Gen.list (Range.linear 0 3) genBind
    began <- Gen.integral (Range.linear 0 50)
    pure
        (led one)
            { by = ByUser shape
            , began
            , begins = earlier <> [(mine, ByInit Nothing)]
            }

-- | A run that does not pass for 'mine', bound before or after one that does.
genRefused :: Gen (Candidate Text.Text)
genRefused = do
    began <- Gen.integral (Range.linear 0 500)
    let run = (led two) {began}
    Gen.element
        ( unread
            : map
                fleet
                [ run {ofFlow = Leads Engineer}
                , run {by = child}
                , run {begins = []}
                , run {after = finish}
                , run {after = [Stopped (Stop (Gave Blocked) "why")]}
                , thenBound theirs Nothing run
                , thenBound mine (Just (AgentId "a1")) run
                ]
        )

genBind :: Gen (SessionId, Trigger)
genBind =
    (,)
        <$> Gen.choice [pure mine, genOtherSession]
        <*> (ByInit <$> Gen.choice [pure Nothing, Just <$> genAgent])

genOtherSession :: Gen SessionId
genOtherSession = Gen.element [theirs, SessionId "s3", SessionId "s4"]

genAgent :: Gen AgentId
genAgent = AgentId <$> Gen.text (Range.linear 1 8) Gen.alphaNum

genFirst :: Gen (Either Text.Text Envelope)
genFirst = Gen.choice [Gen.element [Left "seq 1", begun two mine user], genOthers]

-- | A run that reads and is not the session's own.
genOthers :: Gen (Either Text.Text Envelope)
genOthers = Gen.element [begun two theirs user, begun two mine child]

mine, theirs :: SessionId
mine = SessionId "s1"
theirs = SessionId "s2"

user, child :: Principal
user = ByUser OwnPr
child = ByRole (Parent (runId "p1") Direct) OwnPr ChildConfirms

one, two, three :: RunId
one = runId "aaaa0001"
two = runId "aaaa0002"
three = runId "aaaa0003"
