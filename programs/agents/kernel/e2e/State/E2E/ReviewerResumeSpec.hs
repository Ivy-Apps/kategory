{- | The e2e scenarios of a reviewer that left assigned files unread, on the
built @state@ binary and its hooks: resumed where the harness continues
agents, else followed by a fresh successor. The expiry path needs a clock
the binary does not take: the World specs of @state await@
(@ReviewRunSpec@) drive it.
-}
module State.E2E.ReviewerResumeSpec (spec) where

import Control.Monad (void, (<=<))
import Data.Aeson (Value (Null))
import Data.Foldable (for_, traverse_)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World (plantedReviewers, readyReview, reviewerRole)
import State.E2E.Harness
import System.Directory (createDirectory)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = stateSpec $ \bin hookBin -> do
    describe "a reviewer that left assigned files unread" $ do
        it
            "is resumed where the harness continues agents, its findings landing in the same review, which completes"
            $ \plain -> do
                let repo = exporting "STATE_CONTINUER" "SendMessage" plain
                    lead = called bin repo
                    fired = hooked hookBin repo
                    blockers = worker "a-blockers@api" "blockers-reviewer"
                run <- skippedFiles bin hookBin repo
                advised <- lead ["next"]

                _ <- fired "begin" (agentStarted repo blockers)
                _ <-
                    fired
                        "handback"
                        ( reportedBy
                            repo
                            blockers
                            ( readyReview
                                ["src/Ui.hs", "src/Wire.hs"]
                                [ "F1 src/Ui.hs:1 Minor the label is cut"
                                , "   a long name overflows"
                                , "   Fix: wrap the label"
                                ]
                            )
                        )
                landed <- lead ["await"]
                spans <- eventsOf ["span_started", "span_bound"] repo run
                findings <-
                    lead ["sql", "SELECT finding_id, path FROM findings ORDER BY finding_id"]
                _ <-
                    lead
                        [ "record"
                        , "triage.done"
                        , "--decide"
                        , "1.blockers.1=kept:minor:other"
                        , "--verdict"
                        , "R1=met"
                        ]
                _ <- lead ["record", "handback.done"]
                done <- lead ["next"]
                types <- loggedTypes bin repo

                map (take 4 . Text.words) (filter ("RESUME " `Text.isPrefixOf`) advised)
                    `shouldBe` [["RESUME", "a-blockers@api", "--reviewer", "blockers@api"]]
                take 1 landed `shouldBe` ["RUN one option below"]
                let blockersSpans =
                        [ span'
                        | ("span_bound", payload) <- spans
                        , field "agent" payload == Just "a-blockers@api"
                        , Just span' <- [field "span" payload]
                        ]
                -- Its first span, then the continuation that resumes it.
                ( length blockersSpans
                    , [c | ("span_started", payload) <- spans, Just c <- [field "continues" payload]]
                    )
                    `shouldBe` (2, take 1 blockersSpans)
                findings `shouldBe` ["finding_id\tpath", "1.blockers.1\tsrc/Ui.hs"]
                (filter (== "reviewer_stopped") types, take 1 done)
                    `shouldBe` ([], ["HANDBACK READY R1=met findings: 1.blockers.1"])

        it "is followed by a fresh successor where the harness continues no agent" $ \repo -> do
            _ <- skippedFiles bin hookBin repo
            advised <- called bin repo ["next"]

            ( filter ("SPAWN " `Text.isPrefixOf`) advised
                , filter ("RESUME " `Text.isPrefixOf`) advised
                )
                `shouldBe` (["SPAWN blockers-reviewer --reviewer blockers@api background: no"], [])

{- | A review run here, at Balanced, past its plan on one shard, api,
assigned three files: its blockers reviewer, agent @a-blockers\@api@, hands
back READY having read only @src/Api.hs@, its other reviewers every file,
each spawned and handed back by its hooks. The run's id.
-}
skippedFiles :: FilePath -> FilePath -> Repo -> IO Text
skippedFiles bin hookBin repo = do
    createDirectory (repo.work </> "src")
    for_ assigned $ \path -> writeFile (repo.work </> Text.unpack path) "module M where\n"
    git repo ["add", "src"]
    git repo ["commit", "-q", "-m", "change"]
    run <-
        initBound
            bin
            hookBin
            repo
            Null
            repo
            ["--notes", repo.notes, "--flow", "review", "--base", "main", "--child"]
    plannedShard bin hookBin repo
    tasks <- called bin repo ["tasks"]
    traverse_ (reviewedBy hookBin repo) (plantedReviewers tasks)
    pure run

-- | The files the shard api assigns.
assigned :: [Text]
assigned = ["src/Api.hs", "src/Ui.hs", "src/Wire.hs"]

{- | The run taken from its start past its plan, its risks researched: one
shard, api, of the 'assigned' files.
-}
plannedShard :: FilePath -> FilePath -> Repo -> IO ()
plannedShard bin hookBin repo = do
    traverse_
        lead
        [["record", "fuel.set", "balanced"], ["next"], ["record", "risk.research"]]
    _ <- fired "spawn" (spawnedWith repo "skeptic" "a-skeptic" "Research it.\n")
    _ <- fired "bind" (spawnResult repo Null "skeptic" "a-skeptic")
    _ <-
        fired
            "handback"
            (reportedBy repo (worker "a-skeptic" "skeptic") "READY\nThe facts.\n")
    traverse_
        lead
        [ ["record", "risk.enough"]
        , ["record", "risk/notes.done"]
        , ["requirement", "add", "--source", "plan", "The change holds"]
        , ["shard", "add", "api", "--title", "the api", "--why", "it changes"]
            <> foldMap (\path -> ["--assign", Text.unpack path]) assigned
        , ["record", "review_plan.done", "code", "R1"]
        ]
  where
    lead = called bin repo
    fired = hooked hookBin repo

{- | This planted reviewer spawned, bound and handed back READY by its hooks:
the blockers one having read the first 'assigned' file, any other all.
-}
reviewedBy :: FilePath -> Repo -> Text -> IO ()
reviewedBy hookBin repo reviewer = do
    _ <-
        fired
            "spawn"
            (spawnedWith repo role agent ("Reviewer: " <> reviewer <> "\nReview it.\n"))
    _ <- fired "bind" (spawnResult repo Null role agent)
    void $
        fired
            "handback"
            ( reportedBy
                repo
                (worker agent role)
                (readyReview read' ["none"] <> Text.unlines judged)
            )
  where
    fired = hooked hookBin repo
    role = reviewerRole reviewer
    agent = "a-" <> reviewer
    read'
        | "blockers" `Text.isPrefixOf` reviewer = take 1 assigned
        | otherwise = assigned
    judged
        | "G1" `Text.isPrefixOf` reviewer = ["## Requirements", "R1 Met it holds"]
        | otherwise = []

-- | What a @state@ call that must succeed printed.
called :: FilePath -> Repo -> [String] -> IO [Text]
called bin repo = succeeded <=< state bin repo

-- | What this hook, which must succeed, printed on the event.
hooked :: FilePath -> Repo -> String -> String -> IO [Text]
hooked hookBin repo name = succeeded <=< hook hookBin repo name
