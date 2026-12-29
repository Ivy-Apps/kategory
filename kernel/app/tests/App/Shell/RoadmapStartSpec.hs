{- | @state chief start item@ over the doubles: the JSON it prints, what it
merges on GitHub first and the worktree it places.
-}
module App.Shell.RoadmapStartSpec (spec) where

import App.Testlib.ChiefWorld (gitHubShowsPr)
import App.Testlib.ItemDrafts
import App.Testlib.Starts
import App.Testlib.World
import Data.Aeson (Value (Null), object, (.=))
import Data.Foldable (for_, toList)
import Data.IORef (IORef)
import Data.List (unfoldr)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (RoadmapEvent (PrSeen))
import Facts.Roadmap.Api qualified as Seen (Seen (Merged))
import Facts.Roadmap.Testlib.Fixtures (lower)
import Processes.RoadmapStart.Testlib.DraftReads (acme)
import Run.Event (Event (Roadmap))
import Shared.Effects.Git (HeadAt (..), LockReason (..))
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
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
import Shared.Testlib.Doubles.Github qualified as Github (Commit (..))
import Shared.Testlib.Spelled (httpStatus)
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
        tracking world (pushed (Branch "main") newMain)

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
                    [ Just . AnswersWith . Responded $
                        RestResponse (httpStatus status) (headers sent) ""
                    ]

                ran <- loggingNothing world (state world (starting "lower"))

                ran.code `shouldBe` 1
                ran `complainsOf` advice
                ran `complainsOf` "chief start item lower --repo '/work' --fuel max"
                made world `shouldReturn` before'

    it "has a later agent pull first, then take over, in the same worktree" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        succeeds world (starting "lower")
        agentEnded world lowerTop "lower" []

        ran <- state world (starting "lower")

        printed "worktree" ran `shouldBe` Just lowerTop
        take 2 (drop 1 (promptOf ran))
            `shouldBe` [ pullsFirst "roadmap-lower"
                       , "You take over: an earlier agent ended before the PR was finished. Go on from what the branch holds."
                       ]

    it "has a 10x lead the epic of the item's branch, on its draft PR" $ \world -> do
        drafted world "log" "10x-engineer" (Branch "epic-log")

        ran <- state world (starting "log")

        take 1 (promptOf ran) `shouldBe` ["/10x-engineer Base: main"]
        promptOf ran
            `shouldContain` [ "This work is the epic log. It has its branch, epic-log, and its draft PR, "
                                <> urlText (Artifact.prUrl firstPull)
                                <> ": keep both and make no others."
                            ]

    it "tells and logs a repaired item name, its stdout still the start alone" $ \world -> do
        drafted world "lower" "engineer" lowerBranch
        before' <- loggedEvents world

        ran <- state world (starting "Lower")

        (ran.code, printed "title" ran) `shouldBe` (0, Just ("Item lower" :: Text))
        take 1 ran.err `shouldBe` ["read <item> Lower as lower"]
        loggedEvents world `gainedSince` before' `shouldReturn` ["input_repaired"]

-- | 'draftWorld', its repository the one of the main checkout here.
startWorld :: IO (IORef World)
startWorld = do
    world <- draftWorld
    world <$ withOrigin world ("https://github.com/" <> repoText acme <> ".git")

-- | Chief's roadmap has this item for this role, its draft PR open from this branch.
drafted :: IORef World -> Text -> Text -> Branch -> IO ()
drafted world item role branch = do
    chiefsItem world item role
    succeeds world (drafting item)
    gitHubShowsPr world firstPull branch "OPEN" (repoText acme)

{- | The item @upper@, whose agent built on the open branch of @lower@ and ended.
Since then @lower@ was squashed into main at 'lowerHead', which main lacks.
-}
restartable :: IORef World -> IO ()
restartable world = do
    drafted world "lower" "engineer" lowerBranch
    brief <- briefStored world "/work" notes =<< runOf world
    succeeds world (adding "upper" brief <> ["--after", "lower"])
    succeeds world (drafting "upper")
    gitHubShowsPr world (PrAddress acme 2) upperBranch "OPEN" (repoText acme)
    addWorktree world "/agent"
    agentEnded world "/agent" "upper" ["lower"]
    tracking world (pushed (Branch "main") newMain . pushed lowerBranch lowerHead)
    editLog world . appendEvent . Roadmap $
        PrSeen lower firstPull lowerHead Seen.Merged

-- | The item's launch on these bases is logged, and the run of its session, in this worktree, stopped.
agentEnded :: IORef World -> FilePath -> Text -> [Text] -> IO ()
agentEnded world top item bases = do
    succeeds world $
        ["chief", "launched", "--repo", repoText acme, "--worktree", Text.pack top]
            <> ["--branch", "roadmap-" <> item, "--title", "Item " <> item, "--session", "s2"]
            <> ["--roadmap-item", item]
            <> foldMap (\base -> ["--base", base]) bases
    byOthersSession world top $ do
        run <- startedIn world ["--notes", "/agent-notes"]
        takenOverBy world "s2" Null run
        succeeds world ["stop", "failed", "no access"]

-- | This branch has this new commit on top.
pushed :: Branch -> Sha -> Tracker -> Tracker
pushed branch new tracker =
    tracker
        { refs = (branch, new) : filter ((/= branch) . fst) tracker.refs
        , commits =
            (new, Github.Commit new (toList (lookup branch tracker.refs)) "More")
                : tracker.commits
        }

-- | The heads merged into this branch, the first merged first.
mergedInto :: Branch -> Tracker -> [Sha]
mergedInto branch tracker = reverse (unfoldr merged (lookup branch tracker.refs))
  where
    merged at = do
        commit <- (`lookup` tracker.commits) =<< at
        case commit.parents of
            [before', head'] -> Just (head', Just before')
            _ -> Nothing

starting :: Text -> [Text]
starting item = ["chief", "start", "item", item, "--repo", "/work", "--fuel", "max"]

promptOf :: Ran -> [Text]
promptOf = foldMap Text.lines . printed "prompt"

-- | The line that has an agent pull this branch.
pullsFirst :: Text -> Text
pullsFirst branch =
    "Commit what is here, then git pull --no-rebase origin "
        <> branch
        <> ". Never reset, rebase or force push."

lowerBranch, upperBranch :: Branch
lowerBranch = Branch "roadmap-lower"
upperBranch = Branch "roadmap-upper"

-- | Where the start places the worktree of 'lowerBranch'.
lowerTop :: FilePath
lowerTop = "/work/.claude/worktrees/chief-roadmap-lower"

newMain, lowerHead :: Sha
newMain = Sha (Text.replicate 40 "2")
lowerHead = Sha (Text.replicate 40 "3")
