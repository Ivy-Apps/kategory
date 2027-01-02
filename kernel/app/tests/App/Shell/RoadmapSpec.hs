-- | @state roadmap@ over the doubles: what an edit logs and prints, and what a refused one does not.
module App.Shell.RoadmapSpec (spec) where

import App.Testlib.ChiefWorld (approverFile, approverSet, switchedOn)
import App.Testlib.ItemDrafts (blockedBy, itemsIn, logsHere)
import App.Testlib.World
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api (
    Obstacle (NotApproved),
    RoadmapEvent (PrSeen),
    Seen (SeenUnmerged),
    UnmergedPr (CanMerge),
 )
import Facts.Roadmap.Testlib.Fixtures (
    building,
    lower,
    needsUser,
    onePr,
    seenMerged,
    sha,
 )
import Processes.Chief.Effects.Sessions (SessionState (Dead))
import Processes.Hooks.Api (
    FlagName (..),
    InputRepair (..),
    Observation (InputRepaired),
 )
import Run.Event (Envelope (..), Event (Observed, Roadmap), eventType)
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact qualified as Artifact (
    prUrl,
    shaText,
    urlText,
 )
import Shared.Stored.Words (tshow)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "state roadmap over the doubles" $ before newWorld $ do
    it "lists the items in the order they were added, each with its needs" $ \world -> do
        brief <- briefed world
        for_ [("a", []), ("b", ["--after", "a"]), ("c", [])] $ \(item, needs) ->
            succeeds world (adding item brief <> needs)

        listed <- called world ["roadmap"]

        itemsIn listed `shouldBe` ["a", "b", "c"]
        listed `shouldContain` ["  needs: a"]

    it "moves an item first, and the one being built goes on" $ \world -> do
        brief <- briefedIn chiefOf world
        for_ ["lower", "upper"] $ \item -> succeeds world (adding item brief)
        succeeds world ["roadmap", "change", "lower", "--pr", prUrl]
        logsHere world (building "s9" lower [])
        inWork <- lineOf "lower" <$> called world ["roadmap"]

        succeeds world ["roadmap", "change", "upper", "--first"]

        listed <- called world ["roadmap"]
        (itemsIn listed, lineOf "lower" listed) `shouldBe` (["upper", "lower"], inWork)
        inWork `shouldBe` ["lower: started"]

    it "saves none of a change where one of its events is refused" $ \world -> do
        brief <- briefed world
        for_ ["lower", "upper"] $ \item -> succeeds world (adding item brief)
        succeeds world ["roadmap", "change", "lower", "--pr", prUrl]

        -- The role comes first and is fine, the pull request after it is not.
        (said, _) <-
            loggingNothing world $
                refusal
                    world
                    ""
                    (["roadmap", "change", "upper", "--role", "10x-engineer"] <> ["--pr", prUrl])

        said `shouldSay` "is the pull request of lower"

    describe "lists an item as stopped" $ do
        it "once the run of the session that built it is over" $ \world -> do
            chiefsItem world []
            prOfItem world
            exported world "STATE_SESSION" "s9"
            _ <- inRunWith world [] "/other" otherNotes pure
            sessionExported world
            logsHere world (building "s9" lower [])
            goingOn <- lineOf "lower" <$> called world ["roadmap"]

            closedByChiefIn world otherNotes

            goingOn `shouldBe` ["lower: building"]
            (lineOf "lower" <$> called world ["roadmap"]) `shouldReturn` ["lower: stopped"]

        it "once the session that built it died before it opened a run" $ \world -> do
            chiefsItem world []
            prOfItem world
            logsHere world (building "s9" lower [])

            modifyIORef' world $ \w -> w {sessions = [(SessionId "s9", Dead)]}

            (lineOf "lower" <$> called world ["roadmap"]) `shouldReturn` ["lower: stopped"]

    describe "a flag read as another form" $ do
        it "is printed, and logged beside the edit in one append" $ \world -> do
            brief <- briefed world
            before' <- logged world

            printed <-
                called world (["roadmap", "add", "a", "--brief", brief] <> ["--role", "10x"])

            printed `shouldContain` ["read --role 10x as 10x-engineer"]
            gained <- map (.event) <$> logged world `gainedSince` before'
            sort (map eventType gained) `shouldBe` ["input_repaired", "roadmap_item_added"]
            [repair | Observed (InputRepaired repair) <- gained]
                `shouldBe` [ InputRepair
                                { flag = FlagName "--role"
                                , given = "10x"
                                , readAs = "10x-engineer"
                                }
                           ]

        it "is printed and not logged where the edit is refused" $ \world -> do
            brief <- briefed world

            ran <-
                loggingNothing world $
                    state
                        world
                        ( ["roadmap", "add", "a", "--brief", brief]
                            <> ["--role", "10x", "--after", "nope"]
                        )

            ran.code `shouldBe` 2
            ran `complainsOf` "read --role 10x as 10x-engineer"

    describe "refuses a brief, and leads on with a roadmap command, where its line"
        $ for_
            [ ("holds a URL", urlLine, "holds a URL")
            , ("is a file whose bytes are not stored", bigFileLine, "bytes are not stored")
            , ("is no artifact", startLine, "it is a started line")
            , ("is none of its run", noLine, "the run has no such line")
            ]
        $ \(name, lineIn, why) -> it name $ \world -> do
            brief <- briefed world
            succeeds world (adding "a" brief)
            line <- lineIn world

            for_
                [ (adding "b" line, "state roadmap add ")
                , (["roadmap", "change", "a", "--brief", line], "state roadmap change a ")
                ]
                $ \(argv, leadsOn) -> do
                    (said, fixes) <- loggingNothing world (refusal world "" argv)

                    said `shouldSay` why
                    fixes `shouldSatisfy` all (leadsOn `Text.isPrefixOf`)

    describe "a take of another run's roadmap" $ do
        it "twice gives the same items as once, and the second logs nothing" $ \world -> do
            (from, brief) <- roadmapElsewhere world []
            elsewhere world $ succeeds world (adding "upper" brief <> ["--after", "lower"])
            _ <- startedRun world

            succeeds world ["roadmap", "take", from]
            once <- called world ["roadmap"]
            again <- loggingNothing world (called world ["roadmap", "take", from])

            itemsIn once `shouldBe` ["lower", "upper"]
            again `shouldBe` ["no new items in run " <> from]
            called world ["roadmap"] `shouldReturn` once

        it "brings an item added there later with the next take" $ \world -> do
            (from, brief) <- roadmapElsewhere world []
            _ <- startedRun world
            succeeds world ["roadmap", "take", from]
            elsewhere world $ succeeds world (adding "later" brief)

            printed <- called world ["roadmap", "take", from]

            printed `shouldBe` ["added later"]
            (itemsIn <$> called world ["roadmap"]) `shouldReturn` ["lower", "later"]

        it "saves nothing where an item was started there" $ \world -> do
            (from, _) <- roadmapElsewhere world ["--flow", "fleet"]
            logsElsewhere world (building "s9" lower [])
            _ <- startedRun world

            (said, _) <- loggingNothing world (refusal world "" ["roadmap", "take", from])

            said `shouldSay` "started, merged or left open lower"

        it "brings an item's park into chief's run" $ \world -> do
            (from, _) <- roadmapElsewhere world ["--flow", "fleet"]
            logsElsewhere world needsUser
            _ <- chiefOf world

            succeeds world ["roadmap", "take", from]

            called world ["roadmap"]
                `shouldReturn` ["lower: parked", "  the user does: log in"]

        it "of a parked item is refused outside chief's run, and saves nothing" $ \world -> do
            (from, _) <- roadmapElsewhere world ["--flow", "fleet"]
            logsElsewhere world needsUser
            _ <- startedRun world

            (said, _) <- loggingNothing world (refusal world "" ["roadmap", "take", from])

            said `shouldSay` "only chief's own run logs a park: nothing was taken"

        it "is refused from the run itself" $ \world -> do
            run <- startedRun world

            (said, _) <- loggingNothing world (refusal world "" ["roadmap", "take", run])

            said `shouldSay` "is this run"

    describe "chief's act on an item" $ do
        for_
            [ ("--needs-user", "log in", "the user does: log in", "--user-did")
            , ("--failed", "the build broke", "failed: the build broke", "--changed")
            ]
            $ \(parkedBy, why, shown, releasedBy) ->
                it ("parks it, and its retry ends that: " <> Text.unpack parkedBy) $ \world -> do
                    chiefsItem world []
                    before' <- called world ["roadmap"]

                    succeeds world (onItem "park" [parkedBy, why])
                    parked <- called world ["roadmap"]
                    succeeds world (onItem "retry" [releasedBy, "it is done"])

                    parked `shouldBe` ["lower: parked", "  " <> shown]
                    called world ["roadmap"] `shouldReturn` before'

        it "leaves its finished pull request open, at the head the watch saw" $ \world -> do
            chiefsItem world []
            prOfItem world
            logsHere world (PrSeen lower onePr sha (SeenUnmerged CanMerge))

            printed <- called world (onItem "leave-open" ["the user looks first"])

            printed `shouldContain` ["left open at head " <> Artifact.shaText sha]
            listed <- called world ["roadmap"]
            listed `shouldContain` ["  left open at this head: the user looks first"]

        it "logs the deploy it asked for, then that it is live" $ \world -> do
            mergedItem world

            succeeds world (onItem "deploy" ["requested"])
            asked <- called world ["roadmap"]
            succeeds world (onItem "deploy" ["live"])

            lineOf "lower" asked `shouldBe` ["lower: deploying"]
            (take 2 <$> called world ["roadmap"])
                `shouldReturn` ["lower: merged", "  it is live"]

        it "asks for the deploy, and only then the mode's line starts admin for it" $ \world -> do
            mergedItem world
            mode <- tshow <$> switchedOn world
            let admin =
                    ["chief", "admin", "--order", mode]
                        <> ["/deploy web. Roadmap deploy of lower."]

            unasked <- state world admin
            succeeds world (onItem "deploy" ["requested"])
            asked <- state world admin

            (unasked.code, asked.code) `shouldBe` (2, 0)

        it "logs a deploy that is live, though none was asked for" $ \world -> do
            mergedItem world

            succeeds world (onItem "deploy" ["Live"])

            (take 2 <$> called world ["roadmap"])
                `shouldReturn` ["lower: merged", "  it is live"]

        it "is refused outside chief's run" $ \world -> do
            sessionExported world
            brief <- briefed world
            succeeds world (adding "lower" brief)

            (said, _) <-
                loggingNothing world $
                    refusal world "" (onItem "park" ["--failed", "the build broke"])

            said `shouldSay` "it started or took over no fleet run"

    describe "chief's hub" $ do
        it "is in state next of chief's run, the same in a fresh session" $ \world -> do
            brief <- briefedIn chiefOf world
            succeeds world (adding "lower" brief)
            succeeds world (adding "upper" brief <> ["--after", "lower"])
            for_ [("lower", prUrl), ("upper", "https://github.com/o/r/pull/2")] $ \(item, pr) ->
                succeeds world ["roadmap", "change", item, "--pr", pr]

            printed <- called world ["next"]
            exported world "STATE_SESSION" "s2"
            takenOverBy world "s2" Null =<< runOf world
            fresh <- called world ["next"]

            for_ [printed, fresh] (`shouldContain` hub)

        it
            "sends a ready pull request to the user's word only while no approver file is there"
            $ \world -> do
                chiefsItem world []
                prOfItem world
                logsHere world (PrSeen lower onePr sha (blockedBy NotApproved))
                approverSet world

                withFile <- called world ["next"]
                removeFile world approverFile
                without <- called world ["next"]

                withFile `shouldContain` ["    it is not approved"]
                withFile `shouldContain` ["    leave it open"]
                without
                    `shouldContain` [ "    no approver is set up: merge it as references/pull-requests.md, No approver, says"
                                    ]
                without `shouldSatisfy` notElem "    leave it open"

        it "leaves a ready pull request open while the approver file cannot be read" $ \world -> do
            chiefsItem world []
            prOfItem world
            logsHere world (PrSeen lower onePr sha (blockedBy NotApproved))
            approverSet world
            putBytes world approverFile "\xff"

            printed <- called world ["next"]

            printed `shouldContain` ["    it is not approved"]
            printed `shouldContain` ["    leave it open"]

        it "is not in state show" $ \world -> do
            chiefsItem world []

            shown <- called world ["show"]

            shown `shouldSatisfy` all (not . isHub)

        it "is not in another flow's run" $ \world -> do
            brief <- briefed world
            succeeds world (adding "lower" brief)

            printed <- called world ["next"]

            printed `shouldSatisfy` all (not . isHub)

        it "names the guide only while the autonomous mode is on" $ \world -> do
            chiefsItem world []

            off <- called world ["next"]
            editLog world (appendEvent autonomousMode)
            on <- called world ["next"]

            off `shouldSatisfy` all (not . Text.isInfixOf "autonomous")
            on `shouldContain` ["  mode: autonomous", "    read references/autonomous.md"]
  where
    hub =
        [ "  roadmap: 1 waiting, 1 ready"
        , "  ready: lower"
        , "    on main"
        , "    chief start item lower --repo \"<dir>\" --fuel \"<fuel>\""
        , "  waiting: upper"
        , "    waits for lower"
        ]
    isHub line = any (`Text.isPrefixOf` line) ["  roadmap: ", "  ready: "]

-- | A run here that is not chief's, and the stored file an item is briefed with.
briefed :: IORef World -> IO Text
briefed = briefedIn startedRun

-- | A line of the run here, which this logs where it needs to: none is a brief.
urlLine, bigFileLine, startLine, noLine :: IORef World -> IO Text
urlLine world = do
    succeeds world ["artifact", prUrl, "--kind", "pr", "--tier", "useful"]
    lineHere world . length =<< logged world
bigFileLine world = do
    putFile world "/work/big.md" (Text.replicate 1048577 "a")
    succeeds world ["artifact", "big.md", "--kind", "research", "--tier", "useful"]
    lineHere world . length =<< logged world
startLine world = lineHere world 1
noLine world = lineHere world 99

lineHere :: IORef World -> Int -> IO Text
lineHere world line = (<> ":" <> tshow line) <$> runOf world

-- | The run this starts, and the stored file an item is briefed with.
briefedIn :: (IORef World -> IO Text) -> IORef World -> IO Text
briefedIn started world = briefStored world "/work" notes =<< started world

{- | A run started with these options in a worktree of its own, whose roadmap
has the item @lower@: its id, and the item's brief.
-}
roadmapElsewhere :: IORef World -> [Text] -> IO (Text, Text)
roadmapElsewhere world options =
    inRunWith world options "/other" otherNotes $ \run -> do
        brief <- briefStored world "/other" otherNotes run
        (run, brief) <$ succeeds world (adding "lower" brief)

-- | These calls in the run of 'roadmapElsewhere'; later calls run at @/work@ again.
elsewhere :: IORef World -> IO a -> IO a
elsewhere world calls = atWorktree world "/other" *> calls <* atWorktree world "/work"

logsElsewhere :: IORef World -> RoadmapEvent -> IO ()
logsElsewhere world = editLogIn world otherNotes . appendEvent . Roadmap

-- | Chief's run here, its roadmap the item @lower@ added with these flags.
chiefsItem :: IORef World -> [Text] -> IO ()
chiefsItem world flags = do
    brief <- briefedIn chiefOf world
    succeeds world (adding "lower" brief <> flags)

-- | 'chiefsItem', its pull request merged and its deploy still to come.
mergedItem :: IORef World -> IO ()
mergedItem world = do
    chiefsItem world ["--until", "live"]
    prOfItem world
    logsHere world seenMerged

-- | The pull request the fixtures' events name, set on @lower@.
prOfItem :: IORef World -> IO ()
prOfItem world =
    succeeds
        world
        ["roadmap", "change", "lower", "--pr", Artifact.urlText (Artifact.prUrl onePr)]

-- | @state chief roadmap@: this act on @lower@.
onItem :: Text -> [Text] -> [Text]
onItem act flags = ["chief", "roadmap", act, "lower"] <> flags

lineOf :: Text -> [Text] -> [Text]
lineOf item = filter ((item <> ":") `Text.isPrefixOf`)
