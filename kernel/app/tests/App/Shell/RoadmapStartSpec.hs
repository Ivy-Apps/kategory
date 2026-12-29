{- | @state chief start item@ over the doubles: the JSON it prints, what it
merges on GitHub first and the worktree it places.
-}
module App.Shell.RoadmapStartSpec (spec) where

import App.Testlib.ChiefWorld (approverSet, change)
import App.Testlib.ItemDrafts
import App.Testlib.Starts
import App.Testlib.World
import Control.Monad ((<=<), (>=>))
import Data.Aeson (Value (Null), object, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (Obstacle (Conflicting), RoadmapEvent (PrSeen))
import Facts.Roadmap.Api qualified as Seen (Seen (Merged))
import Facts.Roadmap.Testlib.Fixtures (itemId, lower)
import Processes.Chief.Effects.Sessions (SessionState (Dead))
import Processes.Chief.Logic.Pull (
    Mergeability (Conflicted),
    OpenFacts (..),
    Stage (UpForMerge),
 )
import Processes.Chief.Testlib.GithubPulls (GitHub (..))
import Processes.Chief.Testlib.PullGen (approvable, pull)
import Processes.RoadmapStart.Testlib.DraftReads (acme)
import Shared.Effects.Git (HeadAt (..), LockReason (..))
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Sha (..),
    repoText,
    shaText,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact (prUrl)
import Shared.Testlib.Doubles.Git (Checkouts (..))
import Shared.Testlib.Doubles.Github (Fault (..), Tracker (..))
import Shared.Testlib.Spelled (responded)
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
spec = describe "state chief start item over the doubles" $ before startWorld $ do
    it "prints the start of the item's agent, and says nothing else" $ \world -> do
        drafted world "lower" "engineer" lowerBranch

        ran <- state world (starting "lower")

        shouldSucceedCleanly ran
        printed "case" ran
            `shouldBe` Just
                ( object
                    [ "kind" .= ("launch" :: Text)
                    , "repo" .= repoText acme
                    , "branch" .= ("roadmap-lower" :: Text)
                    , "roadmap"
                        .= object ["item" .= ("lower" :: Text), "bases" .= ([] :: [Text])]
                    ]
                )
        take 2 (promptOf ran)
            `shouldBe` ["/engineer Base: main", pullsFirst "roadmap-lower"]
        promptOf ran
            `shouldContain` ["Fuel: max", "Repository: " <> repoText acme]

    it "merges main into the item's branch on GitHub first" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        mainGained world

        succeeds world (starting "lower")

        mergedInto lowerBranch <$> trackerNow world `shouldReturn` [newMain]

    it "places a locked worktree on the item's branch" $ \world -> do
        drafted world "lower" "engineer" lowerBranch

        succeeds world (starting "lower")

        (tops, checkouts) <- made world
        (tops, checkouts.heads, checkouts.locks)
            `shouldBe` ( [lowerTop]
                       , Map.singleton lowerTop (OnBranch lowerBranch)
                       , Map.singleton lowerTop (Just (LockReason "chief"))
                       )

    it "logs nothing: the launch is logged once the session runs" $ \world -> do
        drafted world "lower" "engineer" lowerBranch

        loggingNothing world (succeeds world (starting "lower"))

    it "builds on an open item it needs: merges that one's head alone, and names it" $ \world -> do
        lowerInReview world

        ran <- state world (starting "upper")

        basesOfStart ran `shouldBe` Just ["lower"]
        mergedInto upperBranch <$> trackerNow world `shouldReturn` [lowerHead]

    it "names an open item again in a restart, as its new head can bring more" $ \world -> do
        lowerInReview world
        upperBuilt world
        lowerGained world

        ran <- state world (starting "upper")

        basesOfStart ran `shouldBe` Just ["lower"]
        mergedInto upperBranch <$> trackerNow world
            `shouldReturn` [lowerHead, newerHead]

    it "merges a merged base's final head before main in a restart" $ \world -> do
        restartable world

        succeeds world (starting "upper")

        mergedInto upperBranch <$> trackerNow world `shouldReturn` [lowerHead, newMain]

    it "names the head that conflicts and those left, in order, before the pull" $ \world -> do
        restartable world
        tracking world (\t -> t {conflicts = [(upperBranch, lowerHead)]})

        ran <- state world (starting "upper")

        ran.code `shouldBe` 0
        take 2 (drop 1 (promptOf ran))
            `shouldBe` [ "GitHub could not merge "
                            <> shaText lowerHead
                            <> " into your branch: it conflicts. After the pull below, merge these in yourself, in this order: "
                            <> shaText lowerHead
                            <> ", "
                            <> shaText newMain
                            <> ". For each: git fetch origin <sha>, then git merge <sha>."
                       , pullsFirst "roadmap-upper"
                       ]

    for_
        [ ("fails", 502, [], "Run the same command again.")
        , ("limits the writes", 429, [("retry-after", "120")], "Wait at least 2 min,")
        ]
        $ \(name, status, sent, advice) ->
            it ("changes nothing and says when to run it again where GitHub " <> name) $ \world -> do
                drafted world "lower" "engineer" lowerBranch
                before' <- made world
                failing
                    world
                    [Just (AnswersWith (responded status sent ""))]

                ran <- loggingNothing world (state world (starting "lower"))

                ran.code `shouldBe` 1
                ran `complainsOf` advice
                ran `complainsOf` "chief start item lower --repo '/work' --fuel max"
                made world `shouldReturn` before'

    it "has a later agent pull first, then take over, in the same worktree" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        succeeds world (starting "lower")
        agentEnded world "s2" lowerTop "lower" []

        ran <- state world (starting "lower")

        printed "worktree" ran `shouldBe` Just lowerTop
        take 2 (drop 1 (promptOf ran))
            `shouldBe` [ pullsFirst "roadmap-lower"
                       , "You take over: an earlier agent ended before the PR was finished. Go on from what the branch holds."
                       ]

    it "names an earlier session that opened no run, to prove it dead again" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        succeeds world (starting "lower")
        agentLaunched world "s2" lowerTop "lower" []
        modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Dead)]}

        ran <- state world (starting "lower")

        printed "dead" ran `shouldBe` Just ["s2" :: Text]

    it "has a 10x lead the epic of the item's branch, on its draft PR" $ \world -> do
        drafted world "log" "10x-engineer" (Branch "epic-log")

        ran <- state world (starting "log")

        take 1 (promptOf ran) `shouldBe` ["/10x-engineer Base: main"]
        promptOf ran
            `shouldContain` [ "This work is the epic log. It has its branch, epic-log, and its draft PR, "
                                <> urlText (Artifact.prUrl firstPull)
                                <> ": keep both and make no others."
                            ]

    it
        "has a fresh 10x lead take over a finished PR that conflicts with main, on its branch"
        $ \world -> do
            tenXConflicts world

            ran <- state world (starting "log")

            shouldSucceedCleanly ran
            (printed "worktree" ran, branchOfStart ran)
                `shouldBe` (Just logTop, Just "epic-log")
            take 1 (promptOf ran) `shouldBe` ["/10x-engineer Base: main"]
            take 2 (drop 1 (promptOf ran))
                `shouldBe` [ pullsFirst "epic-log"
                           , "This item was started before. Why again: the PR conflicted with main."
                           ]
            mergedInto logBranch <$> trackerNow world `shouldReturn` [newMain]

    it "tells and logs a repaired item name, its stdout still the start alone" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        before' <- loggedEvents world

        ran <- state world (starting "Lower")

        (ran.code, printed "title" ran) `shouldBe` (0, Just ("Item lower" :: Text))
        take 1 ran.err `shouldBe` ["read <item> Lower as lower"]
        loggedEvents world `gainedSince` before' `shouldReturn` ["input_repaired"]

{- | The item @upper@, whose agent built on the open branch of @lower@ and ended.
Since then @lower@ was squashed into main at 'lowerHead', which main lacks.
-}
restartable :: IORef World -> IO ()
restartable world = do
    drafted world "lower" "engineer" lowerBranch
    draftedOnLower world upperPull
    addWorktree world "/agent"
    agentEnded world "s2" "/agent" "upper" ["lower"]
    tracking world (pushed (Branch "main") newMain . pushed lowerBranch lowerHead)
    logsHere world (PrSeen lower firstPull lowerHead Seen.Merged)

{- | The item @log@, whose 10x lead finished the PR and ended its run. Main then gained
a commit the PR conflicts with, and the watch saw it.
-}
tenXConflicts :: IORef World -> IO ()
tenXConflicts world = do
    drafted world "log" "10x-engineer" logBranch
    succeeds world (starting "log")
    succeeds world $
        ( replacing "--repo" (repoText acme)
            . replacing "--branch" "epic-log"
            . replacing "--worktree" (Text.pack logTop)
            . replacing "--session" "s2"
            $ launchOf "Item log"
        )
            <> ["--roadmap-item", "log"]
    bySession world "s2" logTop $ do
        lead <- startedIn world ["--notes", "/log-notes", "--flow", "10x"]
        takenOverBy world "s2" Null lead
        succeeds world ["override", "gaps", "the", "epic", "is", "merged"]
        succeeds world ["record", "gaps.done"]
    tracking world (pushed logBranch finishedHead)
    mainGained world
    logsHere
        world
        (PrSeen (itemId "log") firstPull finishedHead (blockedBy Conflicting))
    approverSet world
    change world $ \hub ->
        hub
            { repo = acme
            , pulls =
                Map.singleton firstPull.number . pull . UpForMerge $
                    approvable {mergeability = Conflicted}
            }
  where
    finishedHead = Sha (Text.replicate 40 "6")

-- | Where the start places the worktree of 'logBranch'.
logTop :: FilePath
logTop = "/work/.claude/worktrees/chief-epic-log"

logBranch :: Branch
logBranch = Branch "epic-log"

branchOfStart :: Ran -> Maybe Text
branchOfStart = parseMaybe (.: "branch") <=< printed "case"

-- | The open items the start says it builds on.
basesOfStart :: Ran -> Maybe [Text]
basesOfStart = parseMaybe ((.: "roadmap") >=> (.: "bases")) <=< printed "case"

promptOf :: Ran -> [Text]
promptOf = foldMap Text.lines . printed "prompt"

-- | The line that has an agent pull this branch.
pullsFirst :: Text -> Text
pullsFirst branch =
    "Commit what is here, then git pull --no-rebase origin "
        <> branch
        <> ". Never reset, rebase or force push."
