-- | @state chief@ on the built @state@ binary, real git and a scripted @gh@.
module App.E2E.ChiefSpec (spec) where

import App.E2E.Drive (bridgeWorktree, flowRun, ownRepoRun, relayWorktreeOf)
import App.E2E.Harness
import App.Testlib.ChiefWorld (headings)
import App.Testlib.World (sentFields)
import Control.Monad (replicateM, void, (<=<))
import Data.Aeson (Value (Null), object, (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Pair)
import Data.Foldable (traverse_)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (UTCTime (..), fromGregorian)
import Processes.Chief.Api (
    Activity (Resting),
    OpenFacts (..),
    Opinion (..),
    Outcome (Unfinished),
    PullFacts (..),
    PullsQuery (..),
    RepoFacts (..),
    Stage (..),
    openPrsQuery,
    pullsQueries,
 )
import Processes.Chief.Testlib.GithubPulls (
    GitHub (..),
    answer,
    noPulls,
    openAnswer,
 )
import Processes.Chief.Testlib.LineageGen (live, running)
import Processes.Chief.Testlib.PullGen qualified as PullGen
import Shared.Effects.Github (RateLimit (..))
import Shared.Stored.StepArtifact (Sha (..))
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Testlib.Files (modeOf)
import System.Directory (findExecutable)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin ->
    describe "chief" $ do
        it "lists what is open: the agents that run and the PRs, by repository" $ \repo -> do
            (_, engineer) <- fleetAndEngineer bin hookBin repo
            handedOverBy "s2" bin hookBin engineer
            head' <- committed engineer
            chief <- approvedOnGitHub repo head' head'

            opened <- state bin chief ["chief", "open", "o/r", "o/gone"]

            (opened.code, opened.err) `shouldBe` (1, [])
            map (Text.splitOn "\t") opened.out `shouldSatisfy` \case
                [ ["agent", led, "engineer", "o/r", "finished", "idle", "s2", "\\N"]
                    , ["pr", url, "ready", "running", holder, "PR 1"]
                    , ["error", "o/gone", _]
                    , [fix]
                    ] -> led == holder && url == prUrl && "fix: " `Text.isPrefixOf` fix
                _ -> False

        it
            "merges a PR handed over and approved, its agent busy, once chief judged what changed since the approval"
            $ \repo -> do
                (run, engineer) <- fleetAndEngineer bin hookBin repo
                approved <- committed engineer
                head' <- committed engineer
                handedOverBy "s2" bin hookBin engineer
                chief <- approvedOnGitHub repo approved head'

                asked <- state bin chief ["chief", "merge", prUrlString]
                asked.code `shouldBe` 2
                patch <-
                    maybe (fail (show asked.err)) (pure . Text.unpack) $
                        listToMaybe (mapMaybe (Text.stripPrefix "change: ") asked.err)
                Text.readFile patch >>= (`shouldSatisfy` Text.isInfixOf "\n+line\n")
                modeOf patch `shouldReturn` 0o600

                let judged = ["--judged", Text.unpack head', "one more line"]
                sessionsDo repo "busy"
                merged <- called bin chief (["chief", "merge", prUrlString] <> judged)
                sessionsDo repo "idle"
                take 1 merged `shouldBe` ["merged " <> prUrl <> " " <> head']
                notes <- filter (mentions "chief-merge" . pure) <$> dumpOf bin repo run
                map
                    (\note -> all (`Text.isInfixOf` note) [approved, head', "one more line"])
                    notes
                    `shouldBe` [True]
                watched bin chief `shouldReturn` ["an agent is done"]

        it "wakes for the merge of a roadmap item's approved PR that no run holds" $ \repo -> do
            (run, engineer) <- fleetAndEngineer bin hookBin repo
            head' <- committed engineer
            chief <- approvedOnGitHub repo head' head'
            brief <- Text.unpack <$> storedBrief bin chief
            traverse_
                (called bin chief)
                [ ["roadmap", "add", "login", "--brief", brief, "--role", "engineer"]
                , ["roadmap", "change", "login", "--pr", prUrlString]
                ]

            -- No agent was started for it, so it is ready until GitHub is read twice.
            prints <- replicateM 2 (watchPrints bin chief)

            map headings prints `shouldBe` replicate 2 ["a roadmap item waits for you"]
            map (mentions ("chief merge '" <> prUrl <> "'")) prints `shouldBe` [False, True]
            seen <- filter (mentions "roadmap_pr_seen" . pure) <$> dumpOf bin chief run
            length seen `shouldBe` 1

        it "lets chief end the session of a finished run whose PR is open" $ \repo -> do
            (_, engineer) <- fleetAndEngineer bin hookBin repo
            handedOverBy "s2" bin hookBin engineer
            run <- runOf bin engineer
            -- The archive asks origin itself which commits it holds.
            _ <- gitOut repo ["config", "remote.origin.url", repo.root </> "origin.git"]
            head' <- revision engineer "HEAD"
            chief <- approvedOnGitHub repo head' head'

            passed <- succeeded =<< state bin chief ["chief", "archive", Text.unpack run]

            Aeson.decodeStrictText (Text.concat passed)
                `shouldBe` Just
                    ( object
                        [ "session" .= ("s2" :: Text)
                        , "harness" .= ("claude-code" :: Text)
                        , "transcript" .= transcriptOf repo
                        , "unfinished" .= True
                        , "refuse_if_live" .= Null
                        ]
                    )

        it
            "revives a 10x in its relay's worktree of the repository it was launched in, locked, and leaves no lock once archived"
            $ \repo -> do
                bridge <- bridgeWorktree repo
                (tenX, run) <- ownRepoRun bin hookBin repo bridge ["--flow", "10x"]
                _ <- resumedBy "s2" bin hookBin tenX run
                fleet <- flowRun bin repo "fleet"
                _ <- resumedBy "s1" bin hookBin repo fleet
                let chief = exporting "STATE_SESSION" "s1" repo
                    relayDir = relayWorktreeOf repo run

                revived <- called bin chief ["chief", "start", "revive", Text.unpack run]

                textField "worktree" revived `shouldBe` Just (Text.pack relayDir)
                lockedWorktrees repo `shouldReturn` [Text.pack relayDir]
                _ <- resumedBy "s3" bin hookBin repo {work = relayDir} run
                _ <-
                    called bin (exporting "STATE_SESSION" "s3" tenX) ["stop", "failed", "no access"]
                _ <-
                    called
                        bin
                        chief
                        ["chief", "archive", Text.unpack run, "--ended", "gone", "--session", "s3"]
                lockedWorktrees repo `shouldReturn` []

        it
            "logs each message chief sent once, by its command or by the hook that sees it sent"
            $ \repo -> do
                (run, engineer) <- fleetAndEngineer bin hookBin repo
                handedOverBy "s2" bin hookBin engineer
                head' <- committed engineer
                chief <- approvedOnGitHub repo head' head'
                Aeson.encodeFile
                    (repo.root </> "activity.json")
                    (object [activity "idle", "address" .= ("uds:/s2" :: Text)])
                asked <- runOf bin engineer
                _ <- called bin chief ["chief", "tell", Text.unpack asked, "go on"]

                said <-
                    traverse
                        ( \(call, text) ->
                            hook
                                hookBin
                                chief
                                "sent"
                                (hookEvent chief Null (sentFields call "uds:/s2" text))
                        )
                        [("c1", "go on"), ("c2", "stop"), ("c2", "stop")]

                [(ran.code, ran.out) | ran <- said] `shouldBe` replicate 3 (0, [])
                lines' <- filter (mentions "chief_acted" . pure) <$> dumpOf bin chief run
                map (\line -> filter (`Text.isInfixOf` line) ["go on", "stop"]) lines'
                    `shouldBe` [["go on"], ["stop"]]

        it
            "starts no child with a descriptor it was started with, as the watch lock is one"
            $ \repo -> do
                realGit <- maybe (fail "no git on PATH") pure =<< findExecutable "git"
                let told = repo.root </> "told"
                writeExecutable (repo.root </> "bin" </> "git") . unlines $
                    [ "#!/bin/sh"
                    , "if [ -e /dev/fd/9 ]; then echo held; else echo free; fi >> '" <> told <> "'"
                    , "exec '" <> realGit <> "' \"$@\""
                    ]

                _ <-
                    succeeded
                        =<< shellLine
                            bin
                            repo
                            ("exec 9> ../lock; git --version; state init --notes " <> Text.pack repo.notes)

                -- The shell's own git holds it, so the look at it can tell.
                (byShell, byState) <- splitAt 1 . Text.lines <$> Text.readFile told
                (byShell, nub byState) `shouldBe` (["held"], ["free"])

-- | The text of this field of a printed JSON object.
textField :: Text -> [Text] -> Maybe Text
textField name = Map.lookup name . texts <=< Aeson.decodeStrictText . Text.concat
  where
    texts = Map.mapMaybe (\case Aeson.String text -> Just text; _ -> Nothing)

-- | The worktrees of the repo that git shows locked.
lockedWorktrees :: Repo -> IO [Text]
lockedWorktrees repo =
    mapMaybe top . Text.splitOn "\n\n" . Text.pack
        <$> gitOut repo ["worktree", "list", "--porcelain"]
  where
    top block = case Text.lines block of
        first' : rest
            | any ("locked" `Text.isPrefixOf`) rest -> Text.stripPrefix "worktree " first'
        _ -> Nothing

-- | On GitHub's @o/r@: chief's fleet run, led by session @s1@, and a worktree for an engineer.
fleetAndEngineer :: FilePath -> FilePath -> Repo -> IO (Text, Repo)
fleetAndEngineer bin hookBin repo = do
    originNamed repo "r"
    run <- flowRun bin repo "fleet"
    _ <- resumedBy "s1" bin hookBin repo run
    engineer <- worktree repo "w1"
    pure (run, engineer)

-- | One more commit of one line: its sha.
committed :: Repo -> IO Text
committed repo = commitLine repo *> revision repo "HEAD"

-- | A run of this session in this worktree hands 'prUrl' over and finishes.
handedOverBy :: Text -> FilePath -> FilePath -> Repo -> IO ()
handedOverBy session bin hookBin repo = do
    run <- startedIn bin repo ["--notes", repo.root </> "n1"]
    traverse_
        (called bin repo)
        [ ["record", "fuel.set", "max"]
        , ["override", "ready", "to", "hand", "over"]
        , ["record", "ready.done", prUrlString]
        ]
    _ <- resumedBy session bin hookBin repo run
    void $ called bin repo ["record", "gaps.done"]

-- | What each item is that a watch prints.
watched :: FilePath -> Repo -> IO [Text]
watched bin = fmap headings . watchPrints bin

{- | What a watch prints. An item GitHub tells of takes a minute of real time:
the watch prints it once a second read tells it too. A watch has no end of its
own, so one that prints nothing in three minutes fails.
-}
watchPrints :: FilePath -> Repo -> IO [Text]
watchPrints bin repo =
    timeout (180 * 1000000) (state bin repo ["chief", "watch"])
        >>= maybe (fail "chief watch printed no item in 180 s") succeeded

{- | The repo as chief's session @s1@ sees it: every session is idle, only
@s1@ and @s2@ run, and @gh@ shows no repository @o/gone@. It
shows the PR approved at the first commit, its head at the second, with a check
still running that GitHub does not require. Merged at that head, @gh@ shows it
so from then on.
-}
approvedOnGitHub :: Repo -> Text -> Text -> IO Repo
approvedOnGitHub repo approved head' = do
    mainHead <- revision repo "main"
    approvedPull repo mainHead approved head'
    idleSessions repo
    writeFile (repo.root </> "approver") "ana\n"
    pure
        . exporting "STATE_SESSION" "s1"
        . exporting "CHIEF_SESSIONS" (repo.root </> "sessions")
        . exporting "STATE_APPROVER_FILE" (repo.root </> "approver")
        $ repo

{- | A @gh@ showing the PR on this main, approved at one commit and its head at
the other, and merging it at that head alone.
-}
approvedPull :: Repo -> Text -> Text -> Text -> IO ()
approvedPull repo mainHead approved head' = do
    shows' "now.json" (answer query now)
    shows'
        "open.json"
        (openAnswer (openPrsQuery (ofRepo :| [Artifact.Repo "o" "gone"])) now)
    shows' "merged.json" (answer query (hubAt (MergedAt farOff)))
    shows'
        "state.json"
        ( object
            [ "data"
                .= object
                    [ "repository"
                        .= object
                            ["pullRequest" .= object ["state" .= ("OPEN" :: Text), "headRefOid" .= head']]
                    ]
            ]
        )
    writeExecutable (repo.root </> "bin" </> "gh") $
        scriptIn
            repo.root
            [ "case \"$*\" in"
            , "'api graphql '*'query OpenPrs('*) cat open.json;;"
            , "'api graphql '*'query PrState('*) cat state.json;;"
            , "'api graphql '*) cat now.json;;"
            , "'pr merge "
                <> prUrlString
                <> " --squash --match-head-commit "
                <> Text.unpack head'
                <> "') cp merged.json now.json;;"
            , "*) echo \"unknown: $*\" >&2; exit 1;;"
            , "esac"
            ]
  where
    shows' file = Aeson.encodeFile (repo.root </> file)
    ofRepo = Artifact.Repo "o" "r"
    query = (NonEmpty.head . pullsQueries ofRepo . NonEmpty.singleton $ 1).request
    farOff = UTCTime (fromGregorian 2099 1 1) 0
    hubAt stage =
        ( noPulls
            ofRepo
            PullGen.repo {mainHead = Sha mainHead, required = []}
            (RateLimit 5000 farOff)
        )
            { pulls = Map.singleton 1 (PullFacts (Sha head') stage)
            }
    now =
        hubAt . UpForMerge $
            PullGen.approvable
                { checks = [PullGen.check "check" Unfinished]
                , opinions = [PullGen.approval {commit = Just (Sha approved)}]
                }

-- | A sessions program: @s1@ and @s2@ run, and each is idle.
idleSessions :: Repo -> IO ()
idleSessions repo = do
    Aeson.encodeFile (repo.root </> "live.json") . liveJson $
        running "/config" [live session Resting | session <- ["s1", "s2"]]
    sessionsDo repo "idle"
    writeExecutable (repo.root </> "sessions") $
        scriptIn
            repo.root
            ["case \"$1\" in live) cat live.json;; *) cat activity.json;; esac"]

-- | Each session does this from now on, as the sessions program tells of one asked for by name.
sessionsDo :: Repo -> Text -> IO ()
sessionsDo repo kind =
    Aeson.encodeFile (repo.root </> "activity.json") (object [activity kind])

-- | The field a sessions program tells what a session does by.
activity :: Text -> Pair
activity kind = "activity" .= object ["kind" .= kind]

-- | A shell script that runs in this directory.
scriptIn :: FilePath -> [String] -> String
scriptIn dir steps = unlines (["#!/bin/sh", "cd '" <> dir <> "' || exit 1"] <> steps)
