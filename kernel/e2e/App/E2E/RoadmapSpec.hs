{- | @state roadmap@ on the built @state@ binary: an architect's run writes a
roadmap, and chief's run takes it and steers it while its items are built.
-}
module App.E2E.RoadmapSpec (spec) where

import App.E2E.Drive (flowRun)
import App.E2E.Harness
import Data.Foldable (for_, traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import System.FilePath ((</>))
import Test.Hspec (
    Spec,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = stateSpec $ \bin _ -> describe "state roadmap" $ do
    let roadmap repo = called bin repo . ("roadmap" :) . words
        listed repo = roadmap repo ""

    it "lists an architect's items in order, each with its status" $ \repo -> do
        _ <- flowRun bin repo "architect"
        add <- briefedAdd bin repo

        traverse_ (roadmap repo . add) ["log", "handover --after log", "docs"]

        listed repo
            `shouldReturn` [ "log: no draft PR"
                           , "handover: no draft PR"
                           , "  needs: log"
                           , "docs: no draft PR"
                           ]

    it "gives chief the same roadmap when it takes an architect's twice" $ \repo -> do
        (architect, run) <- chiefAndArchitect bin repo
        add <- briefedAdd bin architect
        traverse_ (roadmap architect . add) ["log", "handover --after log"]

        first <- roadmap repo ("take " <> run)
        once <- listed repo
        again <- roadmap repo ("take " <> run)

        first `shouldBe` ["added log", "added handover"]
        again `shouldBe` ["no new items in run " <> Text.pack run]
        statuses once `shouldBe` ["log: no draft PR", "handover: no draft PR"]
        listed repo `shouldReturn` once

    it
        "brings chief a later item with the next take, and tells what the architect changed"
        $ \repo -> do
            (architect, run) <- chiefAndArchitect bin repo
            add <- briefedAdd bin architect
            _ <- roadmap architect (add "log")
            _ <- roadmap repo ("take " <> run)
            _ <- roadmap architect (add "docs")
            _ <- roadmap architect "change log --role 10x-engineer"

            taken <- roadmap repo ("take " <> run)

            taken
                `shouldBe` [ "added docs"
                           , "log differs, and stays as it is here"
                           , "  role here: engineer; there: 10x-engineer"
                           , "  to make it as there: state roadmap change log --role 10x-engineer"
                           ]
            statuses
                <$> listed repo
                `shouldReturn` ["log: no draft PR", "docs: no draft PR"]

    it "refuses a cycle, an unknown item and a reused id, each with its fix" $ \repo -> do
        _ <- flowRun bin repo "architect"
        add <- briefedAdd bin repo
        traverse_
            (roadmap repo)
            [add "log", add "handover --after log", add "old", "drop old"]
        before' <- listed repo

        for_
            [ ("change log --after handover", "in a cycle", "state roadmap change ")
            , ("change nope --first", "the roadmap never had this item", "state roadmap  # ")
            , (add "log", "an item of that id already", "state roadmap change log ")
            , (add "old", "a dropped id is never used again", "state roadmap add ")
            ]
            $ \(edit, why, fix) -> do
                ran <- state bin repo ("roadmap" : words edit)

                (edit, ran.code, ran.out) `shouldBe` (edit, 2, [])
                ran.err `shouldSatisfy` mentions why
                ran.err `shouldSatisfy` any (("fix: " <> fix) `Text.isPrefixOf`)
        listed repo `shouldReturn` before'

    it "follows chief's edits, and a merge, at once while an item is built" $ \repo -> do
        run <- flowRun bin repo "fleet"
        add <- briefedAdd bin repo
        traverse_
            (roadmap repo)
            [ add "api"
            , add "ui --after api"
            , add "docs --after ui"
            , add "old"
            , drafted "api" 1
            , drafted "ui" 2
            , drafted "docs" 3
            ]
        loggedByHand bin repo run $
            OlderEvent
                1
                "roadmap_item_building"
                "{\"item\":\"api\",\"session_id\":\"s9\",\"bases\":[]}"
        statuses
            <$> listed repo
            `shouldReturn` ["api: started", "ui: waiting", "docs: waiting", "old: no draft PR"]

        traverse_
            (roadmap repo)
            [ add "cli"
            , drafted "cli" 4
            , "change docs --after none --first"
            , "drop old"
            ]
        statuses
            <$> listed repo
            `shouldReturn` ["docs: ready", "api: started", "ui: waiting", "cli: ready"]

        loggedByHand bin repo run . OlderEvent 1 "roadmap_pr_seen" $
            "{\"item\":\"api\",\"pr_url\":\""
                <> Text.pack (pullUrl 1)
                <> "\",\"head_sha\":\"0123456789abcdef0123456789abcdef01234567\",\"seen\":{\"kind\":\"merged\"}}"
        statuses
            <$> listed repo
            `shouldReturn` ["docs: ready", "api: merged", "ui: ready", "cli: ready"]

    it "says how it read a role in a short form" $ \repo -> do
        _ <- flowRun bin repo "architect"
        brief <- storedBrief bin repo

        printed <- roadmap repo ("add log --role 10x --brief " <> brief)

        printed `shouldContain` ["read --role 10x as 10x-engineer"]

-- | Chief's run in the repo, and an architect's in a worktree of its own: that worktree and its run.
chiefAndArchitect :: FilePath -> Repo -> IO (Repo, String)
chiefAndArchitect bin repo = do
    _ <- flowRun bin repo "fleet"
    architect <- worktree repo "w1"
    run <-
        startedIn bin architect ["--notes", repo.root </> "n1", "--flow", "architect"]
    pure (architect, Text.unpack run)

-- | The @add@ of an item, and the flags after its id, for an engineer with a brief this run stored.
briefedAdd :: FilePath -> Repo -> IO (String -> String)
briefedAdd bin repo = do
    brief <- storedBrief bin repo
    pure (\item -> "add " <> item <> " --role engineer --brief " <> brief)

-- | The @change@ that gives an item its draft pull request, of this number: without one, none is ready.
drafted :: String -> Int -> String
drafted item number = "change " <> item <> " --pr " <> pullUrl number

pullUrl :: Int -> String
pullUrl number = "https://github.com/o/r/pull/" <> show number

-- | A brief the worktree's run stored, as its log line names it.
storedBrief :: FilePath -> Repo -> IO String
storedBrief bin repo = do
    writeFile (repo.work </> "brief.md") "the brief\n"
    _ <-
        called
            bin
            repo
            ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    run <- runOf bin repo
    line <- logLines bin repo
    pure (Text.unpack run <> ":" <> show line)

-- | This event after the last line of the worktree's run, as chief logs it of its start or its watch.
loggedByHand :: FilePath -> Repo -> Text -> OlderEvent -> IO ()
loggedByHand bin repo run event = do
    lines' <- logLines bin repo
    appendByHand repo run (lines' + 1) event

-- | Where each item of a listing stands, in its order: the lines that are not indented.
statuses :: [Text] -> [Text]
statuses = filter (not . Text.isPrefixOf " ")
