{- | Chief's own answer on a line of a repo's file, on the built binaries and real git.
Chief's folder is one repo and the asked run's worktree is another.
-}
module State.E2E.ProvenAnswerSpec (spec) where

import Data.Aeson (Value (Null), object, (.=))
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import State.E2E.Drive
import State.E2E.Harness
import System.Directory (createDirectoryIfMissing, findExecutable)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = stateSpec $ \bin hookBin -> describe "chief's answer on a line of origin's main" $ do
    it "proves it in the asked run's repo, whatever repo chief's folder is" $ \repo -> do
        asked <- launchedAsking bin hookBin repo
        tip <- originHolds asked "# Rules\nWe use sqlite, always.\n"

        _ <- succeeded =<< onSqlite bin asked

        opinions <-
            (\rows -> [n | (n, _, "span_ended", _, _, _, _, _) <- rows])
                <$> storedRows asked.chief asked.chiefRun
        eventsOf ["answered"] asked.at asked.run
            `shouldReturn` [
                               ( "answered"
                               , object
                                    [ "qid" .= asked.qid
                                    , "reply" .= ("chose" :: Text)
                                    , "answer" .= ("A" :: Text)
                                    , "by" .= object ["kind" .= ("user" :: Text)]
                                    , "decided_by"
                                        .= object
                                            [ "kind" .= ("proven" :: Text)
                                            , "run" .= asked.chiefRun
                                            , "source"
                                                .= object
                                                    [ "kind" .= ("repo_file" :: Text)
                                                    , "repo" .= ("acme/widget" :: Text)
                                                    , "revision" .= tip
                                                    , "path" .= ("docs/rules.md" :: Text)
                                                    , "line" .= (2 :: Int)
                                                    ]
                                            , "quote" .= ("use sqlite" :: Text)
                                            , "opinion" .= maximum opinions
                                            ]
                                    ]
                               )
                           ]

    for_
        [ ("", \_ -> pure ())
        ,
            ( ", though a local branch is named origin/main"
            , \asked -> git asked.at ["branch", "origin/main"]
            )
        ,
            ( ", though a tag main on origin names it"
            , \asked ->
                git asked.origin ["fetch", "-q", asked.at.work, "HEAD:refs/tags/main"]
            )
        ]
        $ \(shadowed, shadow) ->
            it ("refuses a line only an unpushed commit holds" <> shadowed) $ \repo -> do
                asked <- launchedAsking bin hookBin repo
                _ <- rulesCommitted asked.at "We use sqlite, always.\n"
                shadow asked

                refusesSqlite bin asked

    it "refuses a line main's tip dropped, which the local origin/main still has" $ \repo -> do
        asked <- launchedAsking bin hookBin repo
        _ <- originHolds asked "We use sqlite, always.\n"
        git asked.at ["fetch", "-q", "origin"]
        _ <- originHolds asked "We use postgres.\n"

        refusesSqlite bin asked

    it "leaves the worktree's FETCH_HEAD alone when it fetches main's tip" $ \repo -> do
        asked <- launchedAsking bin hookBin repo
        git asked.at ["fetch", "-q", "origin"]
        let fetchHead = Text.readFile (asked.at.work </> ".git" </> "FETCH_HEAD")
        before <- fetchHead
        tip <- originHolds asked "We use sqlite, always.\n"

        _ <- succeeded =<< onSqlite bin asked

        -- The answer did fetch: the worktree has the tip now.
        gitOut asked.at ["cat-file", "-t", Text.unpack tip] `shouldReturn` "commit\n"
        fetchHead `shouldReturn` before

{- | Chief's fleet run, and the run of an agent it launched that asked the user
which store. A second opinion on the question agrees on A.
-}
data Asked = Asked
    { chief :: Repo
    , chiefRun :: Text
    , at :: Repo
    -- ^ The asked run's worktree, a clone of 'origin'.
    , run :: Text
    , qid :: Text
    , origin :: Repo
    -- ^ The bare repo GitHub's @acme/widget@ stands for.
    , upstream :: Repo
    -- ^ Where what lands on origin's main is committed.
    }

-- | Each repo's main holds a rules file with no word of sqlite.
launchedAsking :: FilePath -> FilePath -> Repo -> IO Asked
launchedAsking bin hookBin repo = do
    chief <- exporting "STATE_SESSION" "s1" <$> githubServed repo
    _ <- rulesCommitted chief "Chief's own rules.\n"
    git
        chief {work = repo.root </> "origin.git"}
        ["fetch", "-q", repo.work, "feat:main"]

    let upstream = chief {work = repo.root </> "upstream"}
        origin = chief {work = githubOf repo </> "acme" </> "widget.git"}
        at = exporting "STATE_SESSION" "s2" chief {work = repo.root </> "widget"}
        inRoot = git chief {work = repo.root}
    inRoot ["init", "-q", "-b", "main", upstream.work]
    _ <- rulesCommitted upstream "No rules yet.\n"
    inRoot ["clone", "-q", "--bare", upstream.work, origin.work]
    inRoot ["clone", "-q", "git@github.com:acme/widget.git", at.work]

    chiefRun <- fleetRun bin hookBin chief
    run <- startedIn bin at ["--notes", repo.root </> "widget-notes"]
    qid <- askedQid bin at "Design" ["--to", "user", "which", "store?"]
    _ <-
        succeeded
            =<< state
                bin
                chief
                ( ["chief", "launched", "--repo", "acme/widget", "--worktree", at.work]
                    <> ["--branch", "main", "--title", "the store", "--session", "s2"]
                )
    for_
        [
            ( "spawn"
            , spawnedWith chief role "o1" ("Question " <> qid <> ": which store?\n")
            )
        , ("bind", spawnResult chief Null role "o1")
        , ("handback", reportedBy chief (worker "o1" role) ("READY " <> qid <> " A\n"))
        ]
        $ \(name, event) -> succeeded =<< hook hookBin chief name event
    pure Asked {chief, chiefRun, at, run, qid, origin, upstream}
  where
    role = "second-opinion"

{- | The repo, its calls reaching GitHub's repos under 'githubOf' in place of
the network: an @ssh@ that runs git's command there. The origin URL stays
GitHub's, which the kernel reads the repo's name from.
-}
githubServed :: Repo -> IO Repo
githubServed repo = do
    sh <- maybe (fail "no sh on PATH") pure =<< findExecutable "sh"
    createDirectoryIfMissing True (githubOf repo)
    let ssh = repo.root </> "bin" </> "ssh"
    writeExecutable ssh . unlines $
        [ "#!" <> sh
        , "for command; do :; done"
        , "cd '" <> githubOf repo <> "' && eval \"$command\""
        ]
    pure (exporting "GIT_SSH_COMMAND" ssh repo)

githubOf :: Repo -> FilePath
githubOf repo = repo.root </> "github"

-- | The rules file, committed in this worktree with this text: the commit.
rulesCommitted :: Repo -> Text -> IO Text
rulesCommitted repo text = do
    createDirectoryIfMissing True (repo.work </> "docs")
    Text.writeFile (repo.work </> "docs" </> "rules.md") text
    git repo ["add", "docs/rules.md"]
    git repo ["commit", "-q", "-m", "rules"]
    Text.strip . Text.pack <$> gitOut repo ["rev-parse", "HEAD"]

-- | Origin's main moves on to a rules file with this text, no clone told: its new tip.
originHolds :: Asked -> Text -> IO Text
originHolds asked text = do
    tip <- rulesCommitted asked.upstream text
    tip <$ git asked.origin ["fetch", "-q", asked.upstream.work, "main:main"]

-- | Chief answers A, by the rule to use sqlite, from its own folder.
onSqlite :: FilePath -> Asked -> IO Ran
onSqlite bin asked =
    state
        bin
        asked.chief
        ( ["answer", Text.unpack asked.qid, "A"]
            <> ["--quote", "use sqlite", "--file", "docs/rules.md"]
        )

-- | The answer is refused for its quote, and neither run logs a line.
refusesSqlite :: FilePath -> Asked -> IO ()
refusesSqlite bin asked = do
    before <- logged

    ran <- onSqlite bin asked

    (ran.code, ran.out) `shouldBe` (2, [])
    ran.err `shouldSatisfy` mentions "in docs/rules.md on origin's main"
    logged `shouldReturn` before
  where
    logged = traverse (storedRows asked.chief) [asked.chiefRun, asked.run]
