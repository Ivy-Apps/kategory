module Processes.RoadmapCommands.View.StandingSpec (spec) where

import Data.Foldable (for_)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (Accepted (..), genAccepted)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Processes.RoadmapCommands.Api
import Processes.RoadmapCommands.Testlib.StartSessionGen (
    genStartSession,
    overAt,
 )
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (shaText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "how the roadmap reads" $ do
    describe "at chief's hub" $ do
        for_
            [
                ( "a ready item on main"
                , single
                , ["ready: lower", "  on main", "  " <> start "lower"]
                )
            ,
                ( "one whose checks run"
                , single <> [seenAs (Unfinished ChecksRunning)]
                , ["in review: lower", "  its checks run", noAgent, nothingNow]
                )
            ,
                ( "one left open"
                , single <> [seenAs CanMerge, leftOpenThere]
                ,
                    [ "in review: lower"
                    , "  left open at this head: a flaky check"
                    , noAgent
                    , nothingNow
                    ]
                )
            ,
                ( "one not approved"
                , blockedBy NotApproved
                , reviewed "it is not approved" "leave it open"
                )
            ,
                ( "one GitHub blocks"
                , blockedBy Blocked
                , reviewed "GitHub blocks its merge" "leave it open"
                )
            ,
                ( "one asked to change"
                , blockedBy ChangesRequested
                , reviewed "a review asks for changes" "its agent answers the review"
                )
            ,
                ( "one commented on"
                , blockedBy Commented
                , reviewed "a review has comments" "its agent answers the review"
                )
            ,
                ( "one in conflict"
                , blockedBy Conflicting
                , reviewed "it conflicts with main" "its agent merges main in"
                )
            ,
                ( "one on another base"
                , blockedBy OtherBase
                , reviewed "its base is not main" "it cannot merge until its base is main"
                )
            ,
                ( "one an agent works on"
                , blockedBy AgentAtWork
                , ["in review: lower", "  an agent is at work on it", "  wait for that agent"]
                )
            ,
                ( "one to merge"
                , single <> [seenAs CanMerge]
                , ["merge first: lower", "  chief merge 'https://github.com/acme/widgets/pull/1'"]
                )
            ,
                ( "one without a draft"
                , [added]
                ,
                    [ "no draft PR: lower"
                    , "  " <> openDraft "lower"
                    , thenAsk
                    ]
                )
            ,
                ( "one that waits for the user"
                , single <> [needsUser]
                ,
                    [ "parked: lower"
                    , "  the user does: log in"
                    , "  once the user says it is done: chief roadmap retry lower --user-did \"<answer>\""
                    ]
                )
            ,
                ( "one that waits for the user after its deploy was asked for"
                , single <> [seenMerged, DeployRequested lower, needsUser]
                ,
                    [ "parked: lower"
                    , "  the user does: log in"
                    , "  it merged: look at the result of its deploy first"
                    , "  once the user says it is done: chief roadmap retry lower --user-did \"<answer>\""
                    ]
                )
            ,
                ( "one that waits for the user and is live"
                , single <> [seenMerged, needsUser, DeployLive lower]
                ,
                    [ "parked: lower"
                    , "  the user does: log in"
                    , "  once the user says it is done: chief roadmap retry lower --user-did \"<answer>\""
                    ]
                )
            ,
                ( "one that failed"
                , single <> [failed]
                ,
                    [ "parked: lower"
                    , "  failed: the build broke"
                    , retryLower
                    , thenAsk
                    ]
                )
            ,
                ( "one that failed after its merge"
                , single <> [seenMerged, failed]
                ,
                    [ "parked: lower"
                    , "  failed: the build broke"
                    , "  it merged: look at the result of its deploy first"
                    , retryLower
                    , "  then deploy again, logged before: chief roadmap deploy lower requested"
                    ]
                )
            ,
                ( "a parked one that went live since"
                , single <> [seenMerged, failed, DeployLive lower]
                ,
                    [ "parked: lower"
                    , "  failed: the build broke"
                    , "  it is live, only the park is left: chief roadmap retry lower --changed \"<why>\""
                    ]
                )
            ,
                ( "one closed"
                , single <> [seenAs Closed]
                ,
                    [ "parked: lower"
                    , "  failed: its pull request was closed without a merge"
                    , retryLower
                    , "  then open a new draft: " <> openDraft "lower"
                    , thenAsk
                    ]
                )
            ,
                ( "one whose deploy is due"
                , single <> [seenMerged]
                ,
                    [ "deploy due: lower"
                    , "  it merged, and is not live yet"
                    , "  log it before you deploy: chief roadmap deploy lower requested"
                    ]
                )
            ,
                ( "one whose deploy was asked for"
                , single <> [seenMerged, DeployRequested lower]
                ,
                    [ "deploying: lower"
                    , "  its deploy was asked for already"
                    , "  look at the result, never ask again"
                    , "  it is live: chief roadmap deploy lower live"
                    , "  it failed: chief roadmap park lower --failed \"<why>\""
                    ]
                )
            , ("nothing of one that is live", single <> [seenMerged, DeployLive lower], [])
            ,
                ( "one being built"
                , single <> [building "one" lower []]
                , ["building: lower", nothingNow]
                )
            ]
            $ \(name, events, lines') ->
                it ("words " <> name) $ drop 1 (hub [] events) `shouldBe` lines'

        for_
            [
                ( "a ready item on a branch"
                , []
                , onLower
                , ["ready: upper", "  on the branches of lower", "  " <> start "upper"]
                )
            ,
                ( "one that waits"
                , []
                , pair
                , ["waiting: upper", "  waits for lower", nothingNow]
                )
            ,
                ( "a stopped one"
                , over
                , onLower <> [building "one" upper [lower]]
                , ["stopped: upper", ended, "  start it again, on main:", "  " <> start "upper"]
                )
            ,
                ( "a stopped one that waits"
                , over
                , onLower <> [building "one" upper [lower], takenOut]
                , ["stopped: upper", ended, "  no start yet: it starts again after lower"]
                )
            ,
                ( "one that merges later"
                , over
                , onLower <> [building "one" upper [lower], upperSeenAs CanMerge]
                , ["held: upper", "  merges after lower", noAgent, nothingNow]
                )
            ,
                ( "one without a final head"
                , over
                , onLower <> [building "one" upper [lower], seenMerged, upperSeenAs lacksLower]
                ,
                    [ "held: upper"
                    , "  its branch lacks the final head of lower"
                    , noAgent
                    , "  its agent merges in lower at " <> shaText sha <> ", then main"
                    ]
                )
            ,
                ( "both ways out of a closed base"
                , over
                , onLower <> [building "one" upper [lower], seenAs Closed]
                , ["held: upper", closed "lower", noAgent]
                    <> rebuild "lower"
                    <> [orOut "lower" "none"]
                )
            ,
                ( "ways out of two closed bases that never put a link back"
                , over
                , onLower
                    <> [ ItemAdded (itemOf other)
                       , ItemPrSet other thirdPr
                       , endsAtMerge other
                       , ItemAdded (itemOf fourth)
                       , needing [lower, other, fourth] upper
                       , building "one" upper [lower, other]
                       , seenAs Closed
                       , PrSeen other thirdPr sha (SeenUnmerged Closed)
                       ]
                , ["held: upper", closed "lower", closed "other", noAgent]
                    <> rebuild "lower"
                    <> [orOut "lower" "'fourth,other'"]
                    <> rebuild "other"
                    <> [orOut "other" "fourth", "  take code out in this order"]
                )
            ,
                ( "the one way out of an inherited base"
                , [("three", runOver)]
                , chained <> [takenOutOf other, needing [] other, seenAs Closed]
                ,
                    [ "held: upper"
                    , "  lower was closed or dropped without a merge, and its code is in the branch"
                    , noAgent
                    , "  its agent takes the code of lower out, then: state roadmap change upper --took-out lower \"<why>\""
                    ]
                )
            ]
            $ \(name, starts, events, lines') ->
                it ("words " <> name) $ linesOf "upper" (hub starts events) `shouldBe` lines'

        it "asks for the user's word on a closed base before its retry" $
            filter
                (Text.isInfixOf "build lower again")
                (hub over (onLower <> [building "one" upper [lower], seenAs Closed, needsUser]))
                `shouldBe` ["  build lower again: chief roadmap retry lower --user-did \"<answer>\""]

        it
            "does not call a start building that opened no run, and says what proves it dead"
            $ drop 1 (hub [("one", NoRunMaybeAlive)] (single <> [building "one" lower []]))
                `shouldBe` [ "started: lower"
                           , "  its agent opened no run yet"
                           , "  is it alive: chief sessions alive one"
                           , "  only if exit 1 proves it dead: " <> start "lower"
                           ]

        it "calls it building while another start of it is at work" $
            drop
                1
                ( hub
                    [("one", NoRunMaybeAlive), ("two", OwnRunGoesOn)]
                    (single <> [building "one" lower [], building "two" lower []])
                )
                `shouldBe` ["building: lower", nothingNow]

        it "offers one more start when they ran out" $
            drop
                1
                ( hub
                    [(name, runOver) | name <- ["one", "two", "three"]]
                    (single <> [building name lower [] | name <- ["one", "two", "three"]])
                )
                `shouldBe` [ "parked: lower"
                           , "  failed: too many starts ended with no finished pull request, a change gives one more"
                           , retryLower
                           , thenAsk
                           ]

        it
            "counts the items, and puts a merge before a start that the roadmap has first"
            $ filter
                (not . Text.isPrefixOf " ")
                ( hub
                    []
                    [ ItemAdded (itemOf other)
                    , ItemPrSet other otherPr
                    , added
                    , prSet
                    , seenAs CanMerge
                    ]
                )
                `shouldBe` ["roadmap: 1 ready, 1 merge first", "merge first: lower", "ready: other"]

        it "gives one item's facts and next step on one line" $ do
            let roadmap = roadmapOf (single <> [building "one" lower []])
                known = Map.singleton (SessionId "one") runOver
            nextStepOf ByApprover roadmap known lower
                `shouldBe` ( "its agent ended, and the work is not finished; start it again, on main: "
                                <> start "lower"
                           )
            nextStepOf ByApprover roadmap known other `shouldBe` ""

        it "sends a ready pull request to the user's word where no approver is set up" $
            hubLines ByUsersWord (roadmapOf (blockedBy NotApproved)) Map.empty Nothing
                `shouldBe` [ "roadmap: 1 in review"
                           , "in review: lower"
                           , "  it is not approved"
                           , noAgent
                           , "  no approver is set up: merge it as references/pull-requests.md, No approver, says"
                           ]

        it "says of any other obstacle the same whoever gives the go" $
            for_ (filter (/= NotApproved) [minBound ..]) $ \obstacle ->
                let under go = hubLines go (roadmapOf (blockedBy obstacle)) Map.empty Nothing
                 in under ByUsersWord `shouldBe` under ByApprover

        it "names the mode and its guide only while the mode is on" $ do
            hubLines ByApprover emptyRoadmap Map.empty (Just 7)
                `shouldBe` ["mode: autonomous", "  read references/autonomous.md"]
            hubLines ByApprover emptyRoadmap Map.empty Nothing `shouldBe` []

        it
            "shows each live item that is not done once, in the roadmap's order in its group"
            $ hedgehog
            $ do
                roadmap <- (.roadmap) <$> forAll genAccepted
                starts <- forAll genStarts
                let headings =
                        [ (status, Text.drop 2 item)
                        | line <- drop 1 (hubLines ByApprover roadmap starts Nothing)
                        , not (" " `Text.isPrefixOf` line)
                        , let (status, item) = Text.breakOn ": " line
                        ]
                    open =
                        [ itemIdText item.id
                        | (item, stands) <- standings (endedStarts starts) roadmap
                        , stands /= Done
                        ]
                    groups = nub (map fst headings)
                cover 10 "two items in one group" $ length groups < length headings

                Set.fromList (map snd headings) === Set.fromList open
                length headings === length open
                headings
                    === [ (group, item)
                        | group <- groups
                        , item <- open
                        , (group, item) `elem` headings
                        ]

    describe "as the list for the user" $ do
        it
            "gives the items in order, with status, needs and pull request, and no command"
            $ list (pair <> [seenAs Closed])
                `shouldBe` [ "lower: parked"
                           , "  failed: its pull request was closed without a merge"
                           , "  pull request: https://github.com/acme/widgets/pull/1"
                           , "upper: waiting"
                           , "  waits for lower"
                           , "  needs: lower"
                           , "  pull request: https://github.com/acme/widgets/pull/2"
                           ]

        it "tells a live item from a merged one" $ do
            list (single <> [seenMerged, DeployLive lower])
                `shouldBe` [ "lower: merged"
                           , "  it is live"
                           , "  pull request: https://github.com/acme/widgets/pull/1"
                           ]
            list (single <> [endsAtMerge lower, seenMerged])
                `shouldBe` ["lower: merged", "  pull request: https://github.com/acme/widgets/pull/1"]

        it "says that there are no items" $
            list [] `shouldBe` ["the roadmap has no items"]
  where
    single = [added, prSet]
    pair = single <> [endsAtMerge lower, addedUpper, ItemPrSet upper otherPr]
    onLower = pair <> [seenAs (Cannot (HasObstacle NotApproved))]
    upperSeenAs = PrSeen upper otherPr sha . SeenUnmerged
    blockedBy obstacle = single <> [seenAs (Cannot (HasObstacle obstacle))]
    reviewed fact next = ["in review: lower", "  " <> fact, noAgent, "  " <> next]
    over = [("one", runOver)]
    noAgent = "  no agent started for it is at work"
    nothingNow = "  nothing to do now"
    ended = "  its agent ended, and the work is not finished"
    thenAsk = "  then state next says whether it can start"
    retryLower =
        "  once what stopped it changed: chief roadmap retry lower --changed \"<why>\""
    start item = "chief start item " <> item <> " --repo \"<dir>\" --fuel \"<fuel>\""
    openDraft item = "chief roadmap draft " <> item <> " --repo \"<owner>/<repo>\""
    closed base = "  " <> base <> " was closed without a merge, and its code is in the branch"
    rebuild base =
        [ "  build "
            <> base
            <> " again: chief roadmap retry "
            <> base
            <> " --changed \"<why>\""
        , "  then open a new draft: " <> openDraft base
        , thenAsk
        ]
    orOut base needs =
        "  or its agent takes the code of "
            <> base
            <> " out, then: state roadmap change upper --took-out "
            <> base
            <> " \"<why>\" --after "
            <> needs

-- | The hub of the roadmap of these events with the mode off, its sessions known so.
hub :: [(Text, StartSession)] -> [RoadmapEvent] -> [Text]
hub known events = hubLines ByApprover (roadmapOf events) starts Nothing
  where
    starts = Map.fromList [(SessionId name, start) | (name, start) <- known]

list :: [RoadmapEvent] -> [Text]
list events = listLines (roadmapOf events) Map.empty

-- | The hub's lines of this item alone.
linesOf :: Text -> [Text] -> [Text]
linesOf item lines' = case dropWhile (not . Text.isSuffixOf (": " <> item)) lines' of
    [] -> []
    heading : rest -> heading : takeWhile (Text.isPrefixOf " ") rest

runOver :: StartSession
runOver = OwnRunOver overAt

-- | What is known of some of the sessions a generated roadmap has.
genStarts :: Gen (Map SessionId StartSession)
genStarts =
    Map.mapMaybe id
        <$> traverse
            (const (Gen.maybe genStartSession))
            ( Map.fromSet
                id
                (Set.fromList (map SessionId ["session-1", "session-2", "session-3"]))
            )
