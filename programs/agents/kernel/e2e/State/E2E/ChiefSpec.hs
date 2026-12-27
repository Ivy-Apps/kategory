-- | @state chief@ on the built @state@ binary, real git and a scripted @gh@.
module State.E2E.ChiefSpec (spec) where

import Control.Monad (void)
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
import Doubles.GitHubPulls (GitHub (..), answer, noPulls, openAnswer)
import Effects.Gh (RateLimit (..))
import State.Cli.Shell.ChiefWorld (headings)
import State.Cli.Shell.World (sentFields)
import State.E2E.Drive (flowRun)
import State.E2E.Harness
import State.Protocol.LineageGen (live, running)
import State.Protocol.LiveSessions (Activity (Resting))
import State.Protocol.Pull (
    OpenFacts (..),
    Opinion (..),
    Outcome (Unfinished),
    PullFacts (..),
    RepoFacts (..),
    Stage (..),
 )
import State.Protocol.Pull.OpenPrs (openPrsQuery)
import State.Protocol.Pull.Query (PullsQuery (..), pullsQueries)
import State.Protocol.PullGen qualified as PullGen
import State.Step.Artifact (Sha (..))
import State.Step.Artifact qualified as Artifact
import System.Directory (findExecutable)
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus, intersectFileModes)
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
            "merges a PR handed over and approved once chief judged what changed since the approval"
            $ \repo -> do
                (run, engineer) <- fleetAndEngineer bin hookBin repo
                approved <- committed engineer
                head' <- committed engineer
                handedOverBy "s2" bin hookBin engineer
                chief <- approvedOnGitHub repo approved head'

                watched bin chief `shouldReturn` ["a PR is approved"]

                asked <- state bin chief ["chief", "merge", prUrlString]
                asked.code `shouldBe` 2
                patch <-
                    maybe (fail (show asked.err)) (pure . Text.unpack) $
                        listToMaybe (mapMaybe (Text.stripPrefix "change: ") asked.err)
                Text.readFile patch >>= (`shouldSatisfy` Text.isInfixOf "\n+line\n")
                mode <- fileMode <$> getFileStatus patch
                intersectFileModes mode 0o777 `shouldBe` 0o600

                let judged = ["--judged", Text.unpack head', "one more line"]
                merged <- called bin chief (["chief", "merge", prUrlString] <> judged)
                take 1 merged `shouldBe` ["merged " <> prUrl <> " " <> head']
                notes <- filter (mentions "chief-merge" . pure) <$> dumpOf bin repo run
                map
                    (\note -> all (`Text.isInfixOf` note) [approved, head', "one more line"])
                    notes
                    `shouldBe` [True]
                watched bin chief `shouldReturn` ["an agent is done"]

        it "lets chief end the session of a finished run whose PR is open" $ \repo -> do
            (_, engineer) <- fleetAndEngineer bin hookBin repo
            handedOverBy "s2" bin hookBin engineer
            run <- runOf bin engineer
            -- The archive asks origin itself which commits it holds.
            _ <- gitOut repo ["config", "remote.origin.url", repo.root </> "origin.git"]
            head' <- Text.strip . Text.pack <$> gitOut engineer ["rev-parse", "HEAD"]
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
            "logs each message chief sent once, by its command or by the hook that sees it sent"
            $ \repo -> do
                (run, engineer) <- fleetAndEngineer bin hookBin repo
                handedOverBy "s2" bin hookBin engineer
                head' <- committed engineer
                chief <- approvedOnGitHub repo head' head'
                Aeson.encodeFile
                    (repo.root </> "idle.json")
                    (object [idle, "address" .= ("uds:/s2" :: Text)])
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

{- | What each item is that a watch prints. One GitHub tells of takes a minute of
real time: the watch prints it once a second read tells it too. A watch has no
end of its own, so one that prints nothing in three minutes fails.
-}
watched :: FilePath -> Repo -> IO [Text]
watched bin repo =
    timeout (180 * 1000000) (state bin repo ["chief", "watch"])
        >>= maybe (fail "chief watch printed no item in 180 s") (fmap headings . succeeded)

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
    Aeson.encodeFile (repo.root </> "idle.json") (object [idle])
    writeExecutable (repo.root </> "sessions") $
        scriptIn
            repo.root
            ["case \"$1\" in live) cat live.json;; *) cat idle.json;; esac"]

-- | The field a sessions program tells an idle session by.
idle :: Pair
idle = "activity" .= object ["kind" .= ("idle" :: Text)]

-- | A shell script that runs in this directory.
scriptIn :: FilePath -> [String] -> String
scriptIn dir steps = unlines (["#!/bin/sh", "cd '" <> dir <> "' || exit 1"] <> steps)
