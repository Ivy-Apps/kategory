-- | @state show --find@ on the built @state@ binary and its real store.
module App.E2E.SearchSpec (spec) where

import App.E2E.Harness
import Data.Foldable (for_)
import Data.Maybe (mapMaybe)
import Data.Text qualified as Text
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = stateSpec $ \bin _ -> describe "show --find" $ do
    it "lists the fleet run found by its lead's name" $ \repo -> do
        fleet <- startedIn bin repo ["--notes", repo.notes, "--flow", "fleet"]
        elsewhere <- worktree repo "w1"
        _ <- startedIn bin elsewhere ["--notes", repo.root </> "n1"]

        found <- called bin repo ["show", "--find", "chief"]

        [ (run, status, flow)
          | [run, _, status, _, flow, _, _] <- map (Text.splitOn "\t") found
          ]
            `shouldBe` [(fleet, "active", "fleet")]

    it
        "prints a query that a shell runs as it is, and that finds each word in any case"
        $ \repo -> do
            _ <- startedRun bin repo
            let planted =
                    ["It's here", "a \"Cold\" start", "under $HOME/x", "`date` ran", "50%_off now"]
            for_ (planted <> ["50 is far off"]) $ \text ->
                called bin repo ["note", "--topic", "t", "--tier", "useful", text]

            missed <-
                called
                    bin
                    repo
                    [ "show"
                    , "--find"
                    , "it's \"cold\" $home `DATE` 50%_OFF"
                    , "--since"
                    , "2099-01-01"
                    ]
            found <- traverse (shellLine bin repo) (readyQueries missed)

            [(ran.code, map (last . Text.splitOn "\t") ran.out) | ran <- found]
                `shouldBe` [(0, "text" : map Text.pack (reverse planted))]

    it "exits 0 with no hit, as does the query it prints" $ \repo -> do
        _ <- startedRun bin repo

        missed <- state bin repo ["show", "--find", "zebra"]
        found <- traverse (shellLine bin repo) (readyQueries missed.out)

        (missed.code, take 2 missed.out)
            `shouldBe` ( 0
                       ,
                           [ "window: every day"
                           , "no run holds any of these words: try other words"
                           ]
                       )
        map (.code) found `shouldBe` [0]
  where
    readyQueries = mapMaybe (Text.stripPrefix "or search every stored text: ")
