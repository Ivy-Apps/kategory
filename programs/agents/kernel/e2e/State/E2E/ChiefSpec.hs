-- | @state chief@ on the built @state@ binary, real git and a scripted @gh@.
module State.E2E.ChiefSpec (spec) where

import Control.Monad ((<=<))
import Data.Aeson (object, (.=))
import Data.Aeson qualified as Aeson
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
import State.E2E.Harness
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
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus, intersectFileModes)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin ->
    describe "chief" $ do
        it "lists what is open: the agents that run and the PRs, by repository" $ \repo -> do
            git repo ["config", "remote.origin.url", "https://github.com/o/r.git"]
            run <- startedIn bin repo ["--notes", repo.notes, "--flow", "fleet"]
            _ <- resumedBy "s1" bin hookBin repo run
            engineer <- worktree repo "w1"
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
                git repo ["config", "remote.origin.url", "https://github.com/o/r.git"]
                run <- startedIn bin repo ["--notes", repo.notes, "--flow", "fleet"]
                _ <- resumedBy "s1" bin hookBin repo run
                engineer <- worktree repo "w1"
                approved <- committed engineer
                head' <- committed engineer
                handedOverBy "s2" bin hookBin engineer
                chief <- approvedOnGitHub repo approved head'

                watchedKinds bin chief >>= (`shouldBe` ["approved"])

                asked <- state bin chief ["chief", "merge", prUrlString]
                asked.code `shouldBe` 2
                patch <-
                    maybe (fail (show asked.err)) (pure . Text.unpack) $
                        listToMaybe (mapMaybe (Text.stripPrefix "change: ") asked.err)
                Text.readFile patch >>= (`shouldSatisfy` Text.isInfixOf "\n+line\n")
                mode <- fileMode <$> getFileStatus patch
                intersectFileModes mode 0o777 `shouldBe` 0o600
                watchedKinds bin chief >>= (`shouldBe` ["approved"])

                let judged = ["--judged", Text.unpack head', "one more line"]
                merged <-
                    succeeded =<< state bin chief (["chief", "merge", prUrlString] <> judged)
                take 1 merged `shouldBe` ["merged " <> prUrl <> " " <> head']
                notes <- filter (mentions "chief-merge" . pure) <$> dumpOf bin repo run
                map
                    (\note -> all (`Text.isInfixOf` note) [approved, head', "one more line"])
                    notes
                    `shouldBe` [True]
                watchedKinds bin chief >>= (`shouldBe` ["merged"])

-- | One more commit of one line: its sha.
committed :: Repo -> IO Text
committed repo =
    commitLine repo
        *> (Text.strip . Text.pack <$> gitOut repo ["rev-parse", "HEAD"])

-- | A run of this session in this worktree hands 'prUrl' over and finishes.
handedOverBy :: Text -> FilePath -> FilePath -> Repo -> IO ()
handedOverBy session bin hookBin repo = do
    run <- startedIn bin repo ["--notes", repo.root </> "n1"]
    mapM_
        (succeeded <=< state bin repo)
        [ ["record", "fuel.set", "max"]
        , ["override", "ready", "to", "hand", "over"]
        , ["record", "ready.done", prUrlString]
        ]
    _ <- resumedBy session bin hookBin repo run
    _ <- succeeded =<< state bin repo ["record", "gaps.done"]
    pure ()

-- | What watch prints of PRs: each row's kind.
watchedKinds :: FilePath -> Repo -> IO [Text]
watchedKinds bin repo =
    filter (`notElem` ["finished", "snapshot"]) . map (Text.takeWhile (/= '\t'))
        <$> (succeeded =<< state bin repo ["chief", "watch"])

{- | The repo as chief's session @s1@ sees it: every session is idle, only
@s1@ and @s2@ run, and @gh@ shows no repository @o/gone@. It
shows the PR approved at the first commit, its head at the second, with a check
still running that GitHub does not require. Merged at that head, @gh@ shows it
so from then on.
-}
approvedOnGitHub :: Repo -> Text -> Text -> IO Repo
approvedOnGitHub repo approved head' = do
    mainHead <- Text.strip . Text.pack <$> gitOut repo ["rev-parse", "main"]
    let ofRepo = Artifact.Repo "o" "r"
        query = (NonEmpty.head (pullsQueries ofRepo (NonEmpty.singleton 1))).request
        farOff = UTCTime (fromGregorian 2099 1 1) 0
        hubAt stage =
            ( noPulls
                ofRepo
                PullGen.repo {mainHead = Sha mainHead, required = []}
                (RateLimit 5000 farOff)
            )
                { pulls = Map.singleton 1 (PullFacts (Sha head') stage)
                }
        shows' file = Aeson.encodeFile (repo.root </> file)
        now =
            hubAt . UpForMerge $
                PullGen.approvable
                    { checks = [PullGen.check "check" Unfinished]
                    , opinions = [PullGen.approval {commit = Just (Sha approved)}]
                    }
    shows' "now.json" (answer query now)
    shows'
        "open.json"
        (openAnswer (openPrsQuery (ofRepo :| [Artifact.Repo "o" "gone"])) now)
    shows' "merged.json" (answer query (hubAt (MergedAt farOff)))
    writeExecutable (repo.root </> "bin" </> "gh") . unlines $
        [ "#!/bin/sh"
        , "cd '" <> repo.root <> "' || exit 1"
        , "case \"$*\" in"
        , "'api graphql '*'query OpenPrs('*) cat open.json;;"
        , "'api graphql '*) cat now.json;;"
        , "'pr merge "
            <> prUrlString
            <> " --squash --match-head-commit "
            <> Text.unpack head'
            <> "') cp merged.json now.json;;"
        , "*) echo \"unknown: $*\" >&2; exit 1;;"
        , "esac"
        ]
    Aeson.encodeFile (repo.root </> "live.json") $
        object
            [ "root" .= t "/config"
            , "sessions"
                .= [ object ["sessionId" .= t session, "cwd" .= t "/w", "activity" .= idle]
                   | session <- ["s1", "s2"]
                   ]
            ]
    Aeson.encodeFile (repo.root </> "idle.json") (object ["activity" .= idle])
    writeExecutable (repo.root </> "sessions") . unlines $
        [ "#!/bin/sh"
        , "cd '" <> repo.root <> "' || exit 1"
        , "case \"$1\" in live) cat live.json;; *) cat idle.json;; esac"
        ]
    writeFile (repo.root </> "approver") "ana\n"
    pure
        . exporting "STATE_SESSION" "s1"
        . exporting "CHIEF_SESSIONS" (repo.root </> "sessions")
        . exporting "STATE_APPROVER_FILE" (repo.root </> "approver")
        $ repo
  where
    idle = object ["kind" .= t "idle"]
    t = id :: Text -> Text
