-- | A takeover over the doubles: @state next@ hands out each page of the packet, then the next step.
module App.Shell.TakeoverSpec (spec) where

import App.Testlib.World
import Control.Monad (replicateM)
import Data.Aeson (Value (Null), toJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.IORef (IORef, modifyIORef')
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (EngineEvent (Reopened, Voided))
import Engine.Store.EventRow (EventRow (eventType))
import Processes.Handover.Data.Stored.Handout (Handout (PageOut))
import Run.Event (Event (HandedOut, OfEngine))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Doubles.Console (Stdout (..))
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
spec = describe "a takeover over the doubles" $ before newWorld $ do
    it "hands out every page, then the next step" $ \world -> do
        run <- longRun world
        first <- called world ["init", "--resume", run]
        take 3 first `shouldBe` ["resumed " <> run, "run " <> run, "page 1 of 3"]
        second <- called world ["next"]
        third <- called world ["next"]
        map (take 1) [second, third] `shouldBe` [["page 2 of 3"], ["page 3 of 3"]]
        map nextPage [first, second, third] `shouldBe` replicate 3 ["next"]
        step <- called world ["next"]
        pageLines step `shouldBe` []
        handouts world
            `shouldReturn` ["taken_over", "page_out", "page_out", "last_page_out"]

    it "refuses a piped page once, naming the command" $ \world -> do
        _ <- onPageOne world
        writingTo world ToPipe
        refused <- state world ["next"]
        (refused.code, refused.out) `shouldBe` (2, [])
        fixLines refused.err `shouldSatisfy` any ("&& state next" `Text.isSuffixOf`)
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "prints page 1 again after a piped init" $ \world -> do
        run <- longRun world
        writingTo world ToPipe
        succeeds world ["init", "--resume", run]
        writingTo world ToFile
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 1 of 3"]

    it "leaves a page due that could not be written" $ \world -> do
        _ <- onPageOne world
        writingTo world ToFullDisk
        _ <- state world ["next"]
        writingTo world ToFile
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "prints the ready list of next --json while a page is due, counting none" $ \world -> do
        run <- longRun world
        readyList <- called world ["next", "--json"]
        succeeds world ["init", "--resume", run]

        called world ["next", "--json"] `shouldReturn` readyList
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "loses no text of a long packet between its pages" $ \world -> do
        run <- longRun world
        first <- called world ["init", "--resume", run]
        rest <- replicateM 2 (called world ["next"])
        let noteIn = Text.length . Text.takeWhileEnd (== 'n')
        sum (map noteIn (foldMap (filter ("nnnn" `Text.isSuffixOf`)) (first : rest)))
            `shouldBe` 40000

    it "leaves the successor its pages, whatever its predecessor runs" $ \world -> do
        exported world "STATE_SESSION" "s1"
        run <- onPageOne world
        exported world "STATE_SESSION" "s2"
        succeeds world ["init", "--resume", run]
        exported world "STATE_SESSION" "s1"
        step <- called world ["next"]
        pageLines step `shouldBe` []
        exported world "STATE_SESSION" "s2"
        page <- called world ["next"]
        take 1 page `shouldBe` ["page 2 of 3"]

    it "starts the pages over at a new takeover" $ \world -> do
        run <- onPageOne world
        succeeds world ["next"]
        again <- called world ["init", "--resume", run]
        page <- called world ["next"]
        map pageLines [again, page] `shouldBe` [["page 1 of 3"], ["page 2 of 3"]]

    describe "by the plain init a respawned lead repeats" $ do
        it "hands a tasked child's fresh agent every page, then the next step" $ \world -> do
            parent <- tenXAtFanOut world
            child <- spawnedChildOf world parent
            succeeds world longNote
            succeeds world userHandover
            first <- called world (childInit [] parent)
            take 3 first `shouldBe` ["resumed " <> child, "run " <> child, "page 1 of 3"]
            nextTwoPages world `shouldReturn` [["page 2 of 3"], ["page 3 of 3"]]
            step <- called world ["next"]
            pageLines step `shouldBe` []

        it "starts over while pages are left, whoever asks" $ \world -> do
            exported world "STATE_SESSION" "s1"
            _ <- onPageOne world
            succeeds world ["next"]
            exported world "STATE_SESSION" "s2"
            again <- called world plainInit
            page <- called world ["next"]
            map pageLines [again, page] `shouldBe` [["page 1 of 3"], ["page 2 of 3"]]

        it "takes nothing over once every page is out" $ \world -> do
            run <- startedIn world ["--goal", "ship"]
            succeeds world userHandover
            succeeds world plainInit
            again <- called world plainInit
            again `shouldBe` ["resumed " <> run, "run " <> run, "next: state next"]
            handouts world `shouldReturn` ["taken_over", "last_page_out"]

        it "puts back a file the run's notes dir lost" $ \world -> do
            _ <- startedIn world ["--goal", "ship"]
            putFile world "/notes/plan.md" "the plan\n"
            succeeds
                world
                ["artifact", "/notes/plan.md", "--kind", "notes", "--tier", "useful"]
            succeeds world userHandover
            removeFile world "/notes/plan.md"
            taken <- called world plainInit
            taken `shouldContain` ["restored 1 files"]
            fileBytes world "/notes/plan.md" `shouldReturn` Just "the plan\n"

        it "takes no child over that its parent refuses" $ \world -> do
            parent <- tenXAtFanOut world
            _ <- spawnedChildOf world parent
            atWorktree world "/work"
            succeeds world ["stop", "failed", "the", "plan", "is", "wrong"]
            -- As when the first init failed to write the parent's log: a retry writes it.
            editLog world (filter (\row -> row.eventType /= ("spawned" :: Text)))
            atWorktree world childWorktree
            succeeds world userHandover
            refused <- state world (childInit [] parent)
            (refused.code, refused.out) `shouldBe` (2, [])
            refused `complainsOf` "stopped"
            events <- loggedEventsIn world "/child"
            events `shouldSatisfy` notElem "taken_over"

    describe "where the bind hook did not run at the takeover" $ do
        it "brings another session's successor through its pages to the next step" $ \world -> do
            run <- longRun world
            exported world "STATE_SESSION" "s1"
            takenOverBy world "s1" Null run
            succeeds world userHandover
            exported world "STATE_SESSION" "s2"
            held <- state world ["next"]
            held `complainsOf` "waits for this session to take it over"

            succeeds world ["init", "--resume", run]
            pages <- nextTwoPages world
            step <- called world ["next"]

            pages `shouldBe` [["page 2 of 3"], ["page 3 of 3"]]
            pageLines step `shouldBe` []

        it "lets a child lead respawned in its parent's session lead and spawn" $ \world -> do
            parent <- tenXAtFanOut world
            exported world "STATE_SESSION" "s1"
            child <- spawnedChildOf world parent
            limited world
            let byChild =
                    editedEvent $
                        KeyMap.insert "cwd" (toJSON childWorktree)
                            . KeyMap.insert "agent" (subagentOf "engineer" "e1")
                spawns = denialOf <$> hook world "route" (byChild (spawned "implementer"))
            hookSucceeds world "bind" (byChild (initRanBy Null ("run " <> child <> "\n")))
            hookSucceeds world "context" (byChild (contextAt 90 150))
            succeeds world userHandover
            held <- spawns
            held `shouldSatisfy` isJust

            succeeds world (childInit [] parent)
            step <- called world ["next"]
            spawn <- spawns

            step `shouldSatisfy` (not . any ("handover" `Text.isInfixOf`))
            spawn `shouldBe` Nothing

    it "restarts the agents of another session's lead as it takes the run over" $ \world -> do
        run <- tenXAtFanOut world
        takenOverBy world "s1" Null run
        _ <- spawnedChildOf world run
        atWorktree world "/work"
        led <- loggedEvents world
        exported world "STATE_SESSION" "s2"
        succeeds world ["init", "--resume", run]
        loggedEvents world `gainedSince` led
            `shouldReturn` ["restarted", "taken_over", "last_page_out"]

    it
        "keeps the agents of a successor no bind names as it takes the run over again"
        $ \world -> do
            run <- tenXAtFanOut world
            takenOverBy world "s1" Null run
            exported world "STATE_SESSION" "s2"
            succeeds world ["init", "--resume", run]
            _ <- spawnedChildOf world run
            atWorktree world "/work"
            led <- loggedEvents world
            succeeds world ["init", "--resume", run]
            loggedEvents world `gainedSince` led
                `shouldReturn` ["taken_over", "last_page_out"]

    it
        "restarts the agents of a successor no bind names as the bound lead takes the run back"
        $ \world -> do
            run <- tenXAtFanOut world
            takenOverBy world "s1" Null run
            exported world "STATE_SESSION" "s2"
            succeeds world ["init", "--resume", run]
            _ <- spawnedChildOf world run
            atWorktree world "/work"
            led <- loggedEvents world
            exported world "STATE_SESSION" "s1"
            succeeds world ["init", "--resume", run]
            loggedEvents world `gainedSince` led
                `shouldReturn` ["restarted", "taken_over", "last_page_out"]

    it "logs no takeover for a run that moves" $ \world -> do
        _ <- startedRun world
        addWorktree world "/target"
        succeeds world ["move", "/target"]
        loggedEvents world `shouldReturn` ["started", "worktree_moved"]

    it
        "refuses a packet that no longer replays, naming the takeover that starts over"
        $ \world -> do
            run <- onPageOne world
            taken <- length . takeWhile (/= "taken_over") <$> loggedEvents world
            -- Line 2 breaks the log up to the takeover, and a later void mends the whole one.
            editLog world $ \rows ->
                appendEvent (OfEngine (Voided 2 "in error")) $
                    appendEvent (OfEngine (Reopened "why")) (take 1 rows) <> drop 2 rows
            refused <- state world ["next"]
            (refused.code, refused.out, fixLines refused.err)
                `shouldBe` (2, [], ["state init --resume " <> run])
            refused
                `complainsOf` ("does not replay up to line " <> tshow (taken + 1) <> " - ")

    it "prints the last page when an older cut had more, then the next step" $ \world -> do
        _ <- onPageOne world
        editLog world (appendEvent pageOut . appendEvent pageOut . appendEvent pageOut)
        page <- called world ["next"]
        step <- called world ["next"]
        take 1 page `shouldBe` ["page 3 of 3"]
        pageLines step `shouldBe` []
  where
    pageOut = HandedOut PageOut
    plainInit = ["init", "--notes", "/notes"]

-- | A run whose packet takes three pages, taken over with page 1 out: its id.
onPageOne :: IORef World -> IO Text
onPageOne world = do
    run <- longRun world
    run <$ succeeds world ["init", "--resume", run]

-- | The page line of each of the next two calls.
nextTwoPages :: IORef World -> IO [[Text]]
nextTwoPages world = replicateM 2 (take 1 <$> called world ["next"])

handouts :: IORef World -> IO [Text]
handouts world =
    filter (`elem` ["taken_over", "page_out", "page_refused", "last_page_out"])
        <$> loggedEvents world

writingTo :: IORef World -> Stdout -> IO ()
writingTo world target = modifyIORef' world (\w -> w {stdoutTo = target})
