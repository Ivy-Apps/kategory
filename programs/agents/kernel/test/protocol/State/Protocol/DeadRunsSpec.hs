module State.Protocol.DeadRunsSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (traverse_)
import Data.List (intersect)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.FlowName (LedFlow (..))
import State.Protocol.ChiefArchive (Target (..), leaderOf)
import State.Protocol.DeadRuns
import State.Protocol.Lineage (Lineage (..), Member (..), everyRun)
import State.Protocol.LineageGen (
    at,
    later,
    led,
    live,
    note,
    readFrom,
    rootOf,
    running,
    sessionEnd,
    stopped,
 )
import State.Protocol.LiveSessions (
    Activity (Resting),
    LiveSessions,
 )
import State.Protocol.Waiting (treeActivity)
import State.Run.Event (
    Envelope (..),
    Event (SelfResumed, SessionStarted, Stopped),
    Harness (..),
    Session (Session),
    SessionId (..),
    Stop (..),
    StopCause (ClosedByChief),
 )
import State.Run.Event qualified as Event (Start (..))
import State.Run.EventGen (absolutePath, inSession, lineOf, runId, start)
import State.Run.Fold (RunState (..))
import State.Run.Fold qualified as Fold
import State.Run.Id (RunId, runIdText)
import State.Run.RunGen (childLead)
import State.Run.SelfResume (SelfResume (Revived))
import State.Run.Trigger (StartSource (Clear), Trigger (ByHarness, ByInit))
import State.Show (tshow)
import State.Step.Artifact (RunFlow (Leads), runFlowName)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.DeadRuns" $ do
    it "closes the user's own run whose session is gone, quiet a day" $
        closes [quietDay] `shouldBe` [(True, False)]

    it "counts a day from the run's last act, to the second" $
        [ named (deadRuns (addUTCTime wait (at 2)) (resting []) [root])
        | let root = memberOf (runId "r0") quietDay {quiet = Hours 72}
        , wait <- [24 * 60 * 60 - 1, 24 * 60 * 60]
        ]
            `shouldBe` [([], [runId "r0"]), ([runId "r0"], [])]

    it
        "closes a run whose session ended with the run left open, as a sweep cut short leaves it"
        $ closes [quietDay {ending = OnlyEnded}] `shouldBe` [(True, False)]

    it "closes a run over whose session logged no end" $
        closes [quietDay {ending = OnlyStopped}] `shouldBe` [(True, False)]

    it "takes a session's end from the log of any run it led" $
        named
            ( deadRuns
                now
                (resting [])
                [ boundBy (SessionId "s") "r0" [stopped]
                , later 60 (boundBy (SessionId "s") "r1" [stopped, sessionEnd])
                ]
            )
            `shouldBe` ([], [])

    it "judges the session that leads the run now, not one that led it before" $
        [ named (deadRuns now (resting [SessionId session]) [rebound])
        | session <- ["first", "second"]
        ]
            `shouldBe` [([runId "r0"], []), ([], [])]

    it "leaves a run while the session its lead went on in after /clear runs" $
        [ named (deadRuns now (resting [SessionId session]) [cleared])
        | session <- ["before", "second", "after", "other"]
        ]
            `shouldBe` [([runId "r0"], []), ([], []), ([], []), ([runId "r0"], [])]

    it "leaves a run whose transcript it cannot place below the directory" $
        closes [quietDay {transcript} | transcript <- outside]
            `shouldBe` ((False, False) <$ outside)

    it
        "takes a run for changed once it is resumed, revived or worked in, not once its session ended"
        $ [ asJudged
                now
                judged
                (rootOf (logging session event (Read judged.named))).logged
                []
          | judged <- (sweep [quietDay] (membersOf [quietDay])).closable
          , (session, event) <-
                [ (judged.session, sessionEnd)
                , (judged.session, bindAt (Just inside))
                , (SessionId "other", bindAt (Just inside))
                , (judged.session, note)
                , (SessionId "chief", SelfResumed Revived)
                ]
          ]
            `shouldBe` [True, False, False, False, False]

    it "keeps a quiet run open while its session leads a run that stays open" $
        [ named
            (deadRuns now (resting [SessionId "live"]) [ledBy "s" "r0" quietDay, other])
        | other <-
            [ ledBy "s" "r1" quietDay
            , ledBy "s" "r1" quietDay {quiet = Hours 2}
            , ledBy "s" "r1" quietDay {quiet = Hours 2, ending = OnlyStopped}
            , ledBy "s" "r1" quietDay {quiet = Hours 2, ending = StoppedAndEnded}
            , ledBy "s" "r1" quietDay {flow = Fleet}
            , ledBy "live" "r1" quietDay {child = Just (Hours 25)}
            , ledBy "other" "r1" quietDay {ending = StoppedAndEnded, child = Just (Hours 2)}
            , ledBy "other" "r1" quietDay {ending = StoppedAndEnded, child = Just (Hours 25)}
            ]
        ]
            `shouldBe` [ ([runId "r0", runId "r1"], [])
                       , ([], [runId "r0", runId "r1"])
                       , ([], [runId "r0", runId "r1"])
                       , ([runId "r0"], [])
                       , ([], [runId "r0"])
                       , ([], [runId "r0"])
                       , ([], [runId "r0"])
                       , ([runId "r0"], [])
                       ]

    it "takes a run for changed once another run its session leads goes on" $
        [ asJudged now judged judged.named.logged [(beside.state, beside.logged)]
        | judged <- (deadRuns now (resting []) [ledBy "s" "r0" quietDay]).closable
        , beside <-
            map
                rootOf
                [ ledBy "s" "r1" quietDay
                , ledBy "s" "r1" quietDay {quiet = Hours 0}
                , ledBy "s" "r1" quietDay {quiet = Hours 0, ending = OnlyStopped}
                , ledBy "other" "r1" quietDay {quiet = Hours 0}
                ]
        ]
            `shouldBe` [True, False, True, True]

    it "says since when a run it closes was quiet, in RFC 3339" $
        map closeWhy (sweep [quietDay] (membersOf [quietDay])).closable
            `shouldBe` [ "chief closed it: its session was gone, and it was quiet since 2025-11-22T23:00:02.000Z"
                       ]

    it "names each run at most once, and exactly those with no reason to stay"
        . hedgehog
        $ do
            shapes <- forAll (Gen.list (Range.linear 0 6) genShape)
            let dead = sweep shapes (membersOf shapes)
                (closable', young') = named dead
            cover 10 "one to close" (not (null closable'))
            cover 10 "one too young" (not (null young'))
            closable' `intersect` young' === []
            traverse_
                (\(of', shape) -> (of' `elem` closable', of' `elem` young') === expected shape)
                (numbered shapes)

    it "is done once each run is closed, and finishes a sweep cut short" . hedgehog $ do
        shapes <- forAll (Gen.list (Range.linear 0 6) genShape)
        cut <- forAll (Gen.int (Range.linear 0 6))
        let members = membersOf shapes
            (toClose, tooYoung) = named (sweep shapes members)
            (before, after) = splitAt cut toClose
            halfway =
                closedIn before (map (onlyIf (take 1 after) endedMember) members)
        named (sweep shapes (closedIn toClose members)) === ([], tooYoung)
        named (sweep shapes halfway) === (after, tooYoung)
        named (sweep shapes (closedIn after halfway)) === ([], tooYoung)

    it "closes all the runs that go on of one session, or none" . hedgehog $ do
        shapes <- forAll genShared
        let members = sharedMembers shapes
            dead = sweepShared shapes members
            closing = map (.session) dead.closable
            (closable', _) = named dead
        cover 5 "two of one session" (length closing > length (nubOrd closing))
        cover
            5
            "a quiet one kept open"
            (any ((<= dayAgo) . treeActivity . (.named)) dead.young)
        closing `intersect` map (.session) dead.young === []
        [ root.state.run
          | root <- map rootOf members
          , not (Fold.over root.state)
          , root.state.run `notElem` closable'
          , run <- everyRun root
          , not (Fold.over run.state)
          , maybe False (`elem` closing) (leaderOf run.logged)
          ]
            === []

    it "finishes a sweep cut short among runs that share a session" . hedgehog $ do
        shapes <- forAll genShared
        cut <- forAll (Gen.int (Range.linear 0 6))
        let members = sharedMembers shapes
            (toClose, tooYoung) = named (sweepShared shapes members)
            (before, after) = splitAt cut toClose
            (rest, stillYoung) = named (sweepShared shapes (closedIn before members))
            -- One over needs no more once its session's end is in any log.
            goingOn =
                filter
                    (`notElem` [of'.state.run | of' <- map rootOf members, Fold.over of'.state])
        goingOn rest === goingOn after
        stillYoung === tooYoung
        named (sweepShared shapes (closedIn toClose members)) === ([], tooYoung)
  where
    closes shapes =
        [ (of' `elem` closable', of' `elem` young')
        | let (closable', young') = named (sweep shapes (membersOf shapes))
        , (of', _) <- numbered shapes
        ]
    rebound =
        led
            (runId "r0")
            start
            [ (SessionId "first", bindAt (Just inside))
            , (SessionId "second", bindAt (Just inside))
            ]
    -- Session "before" was there ahead of the latest bind, and "after" came by /clear.
    cleared =
        led
            (runId "r0")
            start
            [ (SessionId "first", bindAt (Just inside))
            , (SessionId "before", startedBy (ByHarness Clear) (Just inside))
            , (SessionId "second", bindAt (Just inside))
            , (SessionId "after", startedBy (ByHarness Clear) (Just inside))
            ]
    outside =
        [ Nothing
        , Just "/elsewhere/a.jsonl"
        , Just "/config-old/a.jsonl"
        , Just "/config/../elsewhere/a.jsonl"
        ]

-- | A root run as its logs and the sessions running now tell it.
data Shape = Shape
    { flow :: LedFlow
    , asChild :: Bool
    -- ^ Another run started it.
    , ending :: Ending
    , transcript :: Maybe FilePath
    , runs :: Bool
    -- ^ Its session runs now.
    , quiet :: Hours
    , child :: Maybe Hours
    -- ^ How long a run below it is quiet.
    }
    deriving stock (Show)

newtype Hours = Hours Int
    deriving stock (Show)

data Ending = GoesOn | OnlyStopped | OnlyEnded | StoppedAndEnded
    deriving stock (Bounded, Enum, Eq, Show)

quietDay :: Shape
quietDay = Shape Engineer False GoesOn (Just inside) False (Hours 25) Nothing

inside :: FilePath
inside = "/config/projects/p/a.jsonl"

genShape :: Gen Shape
genShape =
    Shape
        <$> mostly Engineer (pure Fleet)
        <*> mostly False (pure True)
        <*> Gen.enumBounded
        <*> mostly (Just inside) (Gen.element [Nothing, Just "/elsewhere/a.jsonl"])
        <*> mostly False (pure True)
        <*> hours
        <*> Gen.maybe hours
  where
    mostly usual rare = Gen.frequency [(5, pure usual), (1, rare)]
    hours = Hours <$> Gen.frequency [(1, Gen.element [1, 23]), (2, Gen.element [25, 48])]

-- | Whether it is to be closed, and whether it is dead but too young.
expected :: Shape -> (Bool, Bool)
expected shape = (dead && all aDay quiets, dead && not (all aDay quiets))
  where
    dead =
        shape.flow /= Fleet
            && not shape.asChild
            && not shape.runs
            && shape.ending /= StoppedAndEnded
            && shape.transcript == Just inside
    quiets = shape.quiet : maybe [] pure shape.child
    aDay (Hours hours) = hours >= 24

-- | Runs of few sessions: who leads each, who leads the run below it, and its shape.
genShared :: Gen [(SessionId, SessionId, Shape)]
genShared = Gen.list (Range.linear 0 6) ((,,) <$> session <*> session <*> shape)
  where
    session = Gen.element [SessionId "s", SessionId "t", SessionId "u"]
    -- Mostly to be closed, as one run that stays open keeps its session's others.
    shape = Gen.frequency [(3, pure quietDay), (1, genShape)]

sharedMembers :: [(SessionId, SessionId, Shape)] -> [Member]
sharedMembers shapes =
    [ memberLedBy leader below of' shape
    | (of', (leader, below, shape)) <- numbered shapes
    ]

sweepShared :: [(SessionId, SessionId, Shape)] -> [Member] -> DeadRuns
sweepShared shapes =
    deadRuns now (resting [leader | (leader, _, shape) <- shapes, shape.runs])

dayAgo :: UTCTime
dayAgo = addUTCTime (-(24 * 60 * 60)) now

now :: UTCTime
now = addUTCTime (72 * 60 * 60) (at 0)

numbered :: [a] -> [(RunId, a)]
numbered = zip [runId ("r" <> tshow n) | n <- [0 :: Int ..]]

membersOf :: [Shape] -> [Member]
membersOf = map (uncurry memberOf) . numbered

sweep :: [Shape] -> [Member] -> DeadRuns
sweep shapes =
    deadRuns
        now
        (resting [sessionFor of' | (of', shape) <- numbered shapes, shape.runs])

-- | Only these sessions run, each at rest.
resting :: [SessionId] -> LiveSessions
resting ids = running "/config" [live session Resting | SessionId session <- ids]

named :: DeadRuns -> ([RunId], [RunId])
named dead = (map runOf dead.closable, map runOf dead.young)
  where
    runOf target = target.named.state.run

sessionFor :: RunId -> SessionId
sessionFor of' = SessionId ("s-" <> runIdText of')

memberOf :: RunId -> Shape -> Member
memberOf of' = memberLedBy (sessionFor of') (SessionId "below") of'

-- | This session leads the run of this name; session @s@ leads the one below it.
ledBy :: Text -> Text -> Shape -> Member
ledBy session name = memberLedBy (SessionId session) (SessionId "s") (runId name)

-- | The first session leads the run, the second the run below it.
memberLedBy :: SessionId -> SessionId -> RunId -> Shape -> Member
memberLedBy session below of' shape =
    Read root {children = maybe [] (pure . childAt) shape.child}
  where
    root =
        rootOf . at' shape.quiet . led of' from $
            (session, bindAt shape.transcript) : map (session,) (endingOf shape.ending)
    from =
        (if shape.asChild then childLead else start)
            { Event.flow = Leads shape.flow
            }
    childAt hours =
        at'
            hours
            ( led
                (runId ("c-" <> runIdText of'))
                childLead
                (map (below,) [bindAt (Just inside), note])
            )
    at' (Hours hours) = later ((72 - fromIntegral hours) * 60 * 60 :: NominalDiffTime)

endingOf :: Ending -> [Event]
endingOf = \case
    GoesOn -> []
    OnlyStopped -> [stopped]
    OnlyEnded -> [sessionEnd]
    StoppedAndEnded -> [stopped, sessionEnd]

boundBy :: SessionId -> Text -> [Event] -> Member
boundBy session name events =
    led (runId name) start (map (session,) (bindAt (Just inside) : events))

bindAt :: Maybe FilePath -> Event
bindAt = startedBy (ByInit Nothing)

startedBy :: Trigger -> Maybe FilePath -> Event
startedBy trigger transcript =
    SessionStarted
        ( Session
            (Harness "claude-code")
            (absolutePath <$> transcript)
            Nothing
            trigger
            Nothing
        )

-- | These runs as chief closes them: the session's end logged, then its own stop.
closedIn :: [RunId] -> [Member] -> [Member]
closedIn runs = map (onlyIf runs (stoppedMember . endedMember))

onlyIf :: [RunId] -> (Member -> Member) -> Member -> Member
onlyIf runs change root
    | (rootOf root).state.run `elem` runs = change root
    | otherwise = root

endedMember :: Member -> Member
endedMember root = foldr (`logging` sessionEnd) root (leaderOf (rootOf root).logged)

stoppedMember :: Member -> Member
stoppedMember root
    | over = root
    | otherwise =
        logging
            (SessionId "chief")
            (Stopped (Stop ClosedByChief "its session is gone"))
            root
  where
    over = or [True | Stopped _ <- map (.event) (NonEmpty.toList (rootOf root).logged)]

-- | One more line, by this session, at the time of the sweep.
logging :: SessionId -> Event -> Member -> Member
logging session event root = readFrom name (lineage.logged <> (line :| [])) lineage.children
  where
    lineage = rootOf root
    name = runFlowName lineage.state.start.flow
    newest = NonEmpty.last lineage.logged
    line =
        (inSession session (lineOf lineage.state.run (newest.seq + 1) event)) {ts = now}
