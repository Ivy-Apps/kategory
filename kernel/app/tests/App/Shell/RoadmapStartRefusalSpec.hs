{- | The starts @state chief start item@ refuses over the doubles: its words, its
fix line, and that GitHub, git and the log stay as they were.
-}
module App.Shell.RoadmapStartRefusalSpec (spec) where

import App.Testlib.ChiefWorld (approverSet, change)
import App.Testlib.ItemDrafts
import App.Testlib.Starts (printed)
import App.Testlib.World
import App.Testlib.World qualified as World (World (..))
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (
    Obstacle (..),
    RoadmapEvent (CodeTakenOut, ItemAdded, PrSeen),
 )
import Facts.Roadmap.Api qualified as Seen (Seen (Merged))
import Facts.Roadmap.Testlib.Fixtures (
    building,
    itemOf,
    lower,
    needing,
    onePrInOtherRepo,
    other,
    upper,
 )
import Processes.Chief.Api (
    Mergeability (Conflicted),
    OpenFacts (..),
    Stage (UpForMerge),
 )
import Processes.Chief.Effects.Sessions (SessionState (..))
import Processes.Chief.Logic.Pull (Outcome (Failed, Unfinished))
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.PullGen (
    approvable,
    approver,
    check,
    pull,
    says,
    wantsChanges,
 )
import Processes.RoadmapStart.Testlib.DraftReads (acme)
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Sha (..),
    knownNonBlank,
    repoText,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact (prUrl)
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Github (Tracker (..))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
 )

spec :: Spec
spec = describe "state chief start item refuses" $ before startWorld $ do
    it "an item with no pull request" $ \world -> do
        chiefsItem world "lower" "engineer"

        refusedStart world (starting "lower")
            `shouldReturn` ( "state chief: item lower - it has no draft PR"
                           , ["chief roadmap draft lower --repo '<owner/name>'"]
                           )

    it "an item whose agent is still at work, naming how to revive its run" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        succeeds world (starting "lower")
        run <- agentAtWork world "s2" lowerTop "lower" []
        mainGained world

        refusedStart world (starting "lower")
            `shouldReturn` ( "state chief: item lower - its agent is still at work"
                           , ["chief start revive " <> run <> "  # when its session is dead"]
                           )

    describe "an item on whose PR a session was launched that opened no run yet" $ do
        for_
            [
                ( "while it is at work"
                , AtWork "busy"
                , ("session s9 still works on this", "message that session, or end it first")
                )
            ,
                ( "while it is idle"
                , Idle
                , ("session s9 still works on this", "message that session, or end it first")
                )
            ,
                ( "while nobody can tell"
                , CannotTell "no answer"
                ,
                    ( "cannot tell whether session s9 still works on this: no answer"
                    , "run the same command again"
                    )
                )
            ]
            $ \(when', state', (why, fix)) ->
                it when' $ \world -> do
                    roundLaunched world state'

                    refusedStart world (starting "lower") `shouldReturn` (onLowerPr why, [fix])

        it "but not once it is dead" $ \world -> do
            roundLaunched world Dead

            succeeds world (starting "lower")

    it "an item whose PR a live run holds, naming how to revive it" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        mainGained world
        addWorktree world "/other"
        run <-
            bySession world "s7" "/other" $
                startedIn world ["--notes", "/theirs", "--pr", lowerPrUrl]

        refusedStart world (starting "lower")
            `shouldReturn` ( onLowerPr ("run " <> run <> " has it and is not over: message its session")
                           , ["chief start revive " <> run <> "  # when its session is dead"]
                           )

    it "an item whose branch is checked out in the main checkout" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        mainGained world
        modifyIORef' world $ \w -> w {World.branch = Just lowerBranch}

        refusedStart world (starting "lower")
            `shouldReturn` ( onLowerPr
                                "its head is checked out in the main checkout /work: switch that to another branch"
                           , ["chief start item --help"]
                           )

    it "an item whose issues make the prompt too long" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        succeeds world $
            ["roadmap", "change", "lower"]
                <> foldMap (\n -> ["--issue", issue n]) [1 .. 300 :: Int]
        mainGained world

        (said, fixes) <- refusedStart world (starting "lower")

        said `shouldSay` " bytes, over 12000: name fewer issues on the item"
        fixes `shouldBe` ["state roadmap change --help"]

    describe "an item whose agents failed three times" $ do
        it "at the fourth start" $ \world -> do
            failedThrice world
            mainGained world

            refusedStart world (starting "lower") `shouldReturn` outOfStarts

        it "from a fresh session of chief too" $ \world -> do
            failedThrice world
            exported world "STATE_SESSION" "s9"
            takenOverBy world "s9" Null =<< runOf world
            mainGained world

            refusedStart world (starting "lower") `shouldReturn` outOfStarts

        it "until a retry, which allows one start more" $ \world -> do
            failedThrice world
            succeeds
                world
                ["chief", "roadmap", "retry", "lower", "--changed", "the token has access now"]

            failedStart world "s5"
            mainGained world

            refusedStart world (starting "lower") `shouldReturn` outOfStarts

    describe "an item with nothing new to merge, a needed one still open" $ do
        for_
            [ ("where its PR only conflicts with main, naming the open item", id)
            , ("where a check nobody requires failed too", unapproved . lintFailed)
            , ("where a required check still runs too", ciOkIs Unfinished)
            ]
            $ \(name, facts) ->
                it name $ \world -> do
                    upperConflicts world facts

                    refusedStart world (starting "upper")
                        `shouldReturn` ( "state chief: item upper - its PR only conflicts with main, which goes in once lower merged: a start changes nothing until then"
                                       , [seeRoadmap]
                                       )

        it "but not where a review asks for changes" $ \world -> do
            builtOnLower world
            upperSeen world ChangesRequested

            succeeds world (starting "upper")

        for_
            [
                ( "a required check failed"
                , ciOkIs Failed
                , "You take over: an earlier agent ended before the PR was finished."
                )
            , ("such a review waits", changesAsked, "a review asks for changes on the PR.")
            ,
                ( "the approver's comment waits"
                , commented
                , "the PR has review comments to answer."
                )
            ]
            $ \(name, facts, told) ->
                it ("nor where " <> name <> " behind the conflict, and tells the agent") $ \world -> do
                    upperConflicts world facts

                    ran <- state world (starting "upper")

                    ran.code `shouldBe` 0
                    foldMap Text.unpack (printed "prompt" ran) `shouldContain` told

    it "an item in conflict where GitHub does not tell of the changes asked for" $ \world -> do
        upperConflicts world changesAsked
        lowerGained world
        change world (\hub -> hub {down = Just "HTTP 502"})

        ran <- unchanged world (state world (starting "upper"))

        (ran.code, take 1 ran.err)
            `shouldBe` ( 1
                       ,
                           [ "state chief: item upper, its PR "
                                <> urlText (Artifact.prUrl upperPull)
                                <> " - HTTP 502"
                           ]
                       )

    describe "an item that needs one whose PR is in another repository" $ do
        it "while that one is open" $ \world -> do
            lowerElsewhere world
            mainGained world
            logsHere world (PrSeen lower onePrInOtherRepo lowerHead (blockedBy NotApproved))

            refusedStart world (starting "upper")
                `shouldReturn` ("state chief: item upper - it waits for lower", [seeRoadmap])

        it "but not once that one merged: it starts from main" $ \world -> do
            lowerElsewhere world
            mainGained world
            logsHere world (PrSeen lower onePrInOtherRepo lowerHead Seen.Merged)

            succeeds world (starting "upper")

            mergedInto upperBranch <$> trackerNow world `shouldReturn` [newMain]

    it "an item whose base would bring back the code taken out of its branch" $ \world -> do
        lowerInReview world
        for_
            [ItemAdded (itemOf other), needing [other] lower, building "s3" lower [other]]
            (logsHere world)
        upperBuilt world
        lowerGained world
        logsHere world (CodeTakenOut upper other (knownNonBlank "rebased"))

        refusedStart world (starting "upper")
            `shouldReturn` ( "state chief: item upper - the start would bring back the code of other, which was taken out of its branch"
                           , ["state roadmap  # shows when other merged: start it then"]
                           )

    it "a 10x at another Fuel than its own" $ \world -> do
        drafted world "log" "10x-engineer" (Branch "epic-log")
        mainGained world

        refusedStart world (replacing "--fuel" "low" (starting "log"))
            `shouldReturn` ( "state chief: --fuel low - the Fuel of a 10x-engineer is always max"
                           , ["chief start item --help"]
                           )

    it "an item whose PR is not to the default branch" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        tracking world $ \t -> (pushed (Branch "trunk") newMain t) {defaultBranch = Branch "trunk"}

        refusedStart world (starting "lower")
            `shouldReturn` ( "state chief: item lower - its PR is to main, not to the default branch"
                           , ["gh pr edit " <> urlText (Artifact.prUrl firstPull) <> " --base trunk"]
                           )

    it "a 10x whose PR's branch is no epic's" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        succeeds world ["roadmap", "change", "lower", "--role", "10x-engineer"]
        mainGained world

        refusedStart world (starting "lower")
            `shouldReturn` ( "state chief: item lower - a 10x-engineer builds an epic, and its PR's branch roadmap-lower names none, as epic-<name> does"
                           , ["state roadmap change --help  # set a PR whose branch does"]
                           )
  where
    outOfStarts =
        ( "state chief: item lower - it is parked: too many starts ended with no finished PR"
        , ["chief roadmap retry --help  # once what stopped it is gone"]
        )
    seeRoadmap = "state roadmap  # where each item stands"
    issue n = "https://github.com/acme/widgets/issues/" <> tshow n
    changesAsked open = open {opinions = [wantsChanges]}
    commented open = (unapproved open) {said = [says approver 100]}
    unapproved open = open {opinions = []}
    ciOkIs outcome open = open {checks = [check "ci-ok" outcome]}
    lintFailed open = open {checks = check "lint" Failed : open.checks}
    onLowerPr why = "state chief: item lower, its PR " <> lowerPrUrl <> " - " <> why
    lowerPrUrl = urlText (Artifact.prUrl firstPull)

-- | The refusal of this start, its words and its fixes, which changed nothing.
refusedStart :: IORef World -> [Text] -> IO (Text, [Text])
refusedStart world = unchanged world . refusal world ""

-- | The item @lower@, its first three agents each ended with no finished PR.
failedThrice :: IORef World -> IO ()
failedThrice world = do
    drafted world "lower" "engineer" lowerBranch
    for_ ["s2", "s3", "s4"] (failedStart world)

-- | A start of @lower@, whose agent, this session, ended with no finished PR.
failedStart :: IORef World -> Text -> IO ()
failedStart world session = do
    succeeds world (starting "lower")
    agentEnded world session lowerTop "lower" []

-- | The item @lower@, a session @s9@ in this state launched on its PR for a round.
roundLaunched :: IORef World -> SessionState -> IO ()
roundLaunched world standing = do
    drafted world "lower" "engineer" lowerBranch
    mainGained world
    succeeds world
        . replacing "--repo" (repoText acme)
        . replacing "--branch" "roadmap-lower"
        $ launchOf "a round"
    modifyIORef' world $ \w -> w {sessions = [(SessionId "s9", standing)]}

-- | 'builtOnLower', the PR of @upper@ in conflict with main, its other facts changed so.
upperConflicts :: IORef World -> (OpenFacts -> OpenFacts) -> IO ()
upperConflicts world facts = do
    builtOnLower world
    upperSeen world Conflicting
    approverSet world
    change world $ \hub ->
        hub
            { repo = acme
            , pulls =
                Map.singleton upperPull.number . pull . UpForMerge $
                    facts approvable {mergeability = Conflicted}
            }

-- | The item @upper@, whose agent built on the open branch of @lower@ and ended.
builtOnLower :: IORef World -> IO ()
builtOnLower world = lowerInReview world >> upperBuilt world

-- | The item @upper@, never started, which needs @lower@, whose PR is in another repository.
lowerElsewhere :: IORef World -> IO ()
lowerElsewhere world = do
    chiefsItem world "lower" "engineer"
    succeeds world ["roadmap", "change", "lower", "--pr", elsewhere]
    draftedOnLower world firstPull
  where
    elsewhere = urlText (Artifact.prUrl onePrInOtherRepo)

-- | The watch saw the PR of @upper@ finished, but for this.
upperSeen :: IORef World -> Obstacle -> IO ()
upperSeen world = logsHere world . PrSeen upper upperPull upperHead . blockedBy
  where
    upperHead = Sha "4444444444444444444444444444444444444444"
