-- | Chief's hub in @state next@, on the built @state@ binary and its real store.
module App.E2E.RoadmapHubSpec (spec) where

import App.E2E.Drive (contextHandover, flowRun)
import App.E2E.Harness
import App.Testlib.World (adding)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldContain, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin -> describe "chief's hub" $ do
    it "names each ready item with its base, the same after a handover" $ \repo -> do
        (run, brief) <- chiefsRun bin hookBin repo
        for_
            [ ("done", 1, [])
            , ("lower", 2, [])
            , ("upper", 3, ["--after", "lower"])
            , ("solo", 4, [])
            ]
            (added bin repo brief)
        for_
            [ started "done"
            , seen "done" 1 "{\"kind\":\"merged\"}"
            , started "lower"
            , seen "lower" 2 "{\"kind\":\"cannot\",\"why\":{\"kind\":\"not_approved\"}}"
            ]
            (logged bin repo run)

        printed <- called bin (session "s1" repo) ["next"]
        fresh <- handedOverTo "s2" bin hookBin repo run

        for_ [printed, fresh] $ \hub -> do
            hub `shouldContain` ["  roadmap: 1 merged, 1 in review, 2 ready"]
            hub
                `shouldContain` (["  ready: upper", "    on the branches of lower"] <> start "upper")
            hub `shouldContain` (["  ready: solo", "    on main"] <> start "solo")

    it "tells a fresh session that a deploy was asked for already" $ \repo -> do
        (run, brief) <- chiefsRun bin hookBin repo
        added bin repo brief ("site", 1, ["--until", "live"])
        for_
            [started "site", seen "site" 1 "{\"kind\":\"merged\"}"]
            (logged bin repo run)
        _ <-
            called
                bin
                (session "s1" repo)
                ["chief", "roadmap", "deploy", "site", "requested"]

        fresh <- handedOverTo "s2" bin hookBin repo run

        fresh
            `shouldContain` ["  deploying: site", "    its deploy was asked for already"]

    it "names the guide only while the autonomous mode is on" $ \repo -> do
        (run, brief) <- chiefsRun bin hookBin repo
        added bin repo brief ("solo", 1, [])

        off <- called bin (session "s1" repo) ["next"]
        logged bin repo run $
            OlderEvent
                1
                "instructed"
                "{\"instruction_kind\":\"autonomous\",\"text\":\"decide for me\"}"
        on <- called bin (session "s1" repo) ["next"]

        off `shouldSatisfy` (not . mentions "references/autonomous.md")
        on `shouldContain` ["  mode: autonomous", "    read references/autonomous.md"]
  where
    start item = ["    chief start item " <> item <> " --fuel \"<fuel>\""]

-- | A fleet run with a goal, led by session @s1@: its id, and a brief it stored.
chiefsRun :: FilePath -> FilePath -> Repo -> IO (Text, Text)
chiefsRun bin hookBin repo = do
    run <- flowRun bin repo "fleet"
    _ <- resumedBy "s1" bin hookBin repo run
    _ <- called bin repo ["record", "instructed", "goal", "ship the roadmap"]
    Text.writeFile (repo.work </> "brief.md") "the brief\n"
    _ <-
        called
            bin
            repo
            ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    stored <- logLines bin repo
    pure (run, run <> ":" <> Text.pack (show stored))

-- | This item added to the roadmap with this brief and these flags, its pull request of this number set.
added :: FilePath -> Repo -> Text -> (Text, Int, [String]) -> IO ()
added bin repo brief (item, number, flags) =
    for_
        [ map Text.unpack (adding item brief) <> flags
        , ["roadmap", "change", Text.unpack item, "--pr", prOf number]
        ]
        (void . called bin (session "s1" repo))

-- | The run handed over and resumed by this session: what its @state next@ prints.
handedOverTo :: String -> FilePath -> FilePath -> Repo -> Text -> IO [Text]
handedOverTo next bin hookBin repo run = do
    _ <- called bin (session "s1" repo) contextHandover
    _ <- resumedBy (Text.pack next) bin hookBin repo run
    called bin (session next repo) ["next"]

session :: String -> Repo -> Repo
session = exporting "STATE_SESSION"

-- | This event at the end of the run's log, as chief's start or its watch logs it.
logged :: FilePath -> Repo -> Text -> OlderEvent -> IO ()
logged bin repo run event = do
    lines' <- logLines bin repo
    appendByHand repo run (lines' + 1) event

started :: Text -> OlderEvent
started item =
    OlderEvent
        1
        "roadmap_item_building"
        ( "{\"item\":\""
            <> item
            <> "\",\"session_id\":\"of-"
            <> item
            <> "\",\"bases\":[]}"
        )

-- | The watch saw the item's pull request, of this number, so.
seen :: Text -> Int -> Text -> OlderEvent
seen item number as =
    OlderEvent 1 "roadmap_pr_seen" $
        Text.concat
            [ "{\"item\":\"" <> item
            , "\",\"pr_url\":\"" <> Text.pack (prOf number)
            , "\",\"head_sha\":\"" <> Text.replicate 40 "a"
            , "\",\"seen\":" <> as <> "}"
            ]

prOf :: Int -> String
prOf number = "https://github.com/o/r/pull/" <> show number
