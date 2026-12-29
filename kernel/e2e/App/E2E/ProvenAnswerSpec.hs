{- | Chief's own answer on proof, on the built binaries and real git. Chief's
folder is one repo and the asked run's worktree is another.
-}
module App.E2E.ProvenAnswerSpec (spec) where

import App.E2E.Drive
import App.E2E.Harness
import App.E2E.Testlib.StoreRows (storedRows)
import Data.Aeson (object, (.=))
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import System.Directory (createDirectoryIfMissing, findExecutable)
import System.FilePath ((</>))
import Test.Hspec (
    Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldReturn,
    shouldSatisfy,
 )

spec :: Spec
spec = onMain *> onPermission

onMain :: Spec
onMain = stateSpec $ \bin hookBin -> describe "chief's answer on a line of origin's main" $ do
    it "proves it in the asked run's repo, whatever repo chief's folder is" $ \repo -> do
        asked <- launchedAsking bin hookBin repo
        tip <- originHolds asked "# Rules\nWe use sqlite, always.\n"

        _ <- succeeded =<< onSqlite bin asked

        opinion <- newestOfChief asked "span_ended"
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
                                            , "opinion" .= opinion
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

onPermission :: Spec
onPermission = stateSpec $ \bin hookBin -> describe "chief's confirm of a 10x's plan" $ do
    it
        "stands on the user's permission with no second opinion, until the user takes it back"
        $ \repo -> do
            asked <- launchedAtConfirm bin hookBin repo
            refusesConfirm bin asked asked.qid
            permission <- instructed bin asked ["You may confirm plans tonight."]
            let plan = asked.at.notes </> "plan.md"
            writeFile plan "the plan, edited since"

            _ <- succeeded =<< onTonight bin asked asked.qid

            eventsOf ["answered"] asked.at asked.run >>= \case
                [(_, answered)] ->
                    (field "source" =<< field "decided_by" answered)
                        `shouldBe` Just
                            ( object
                                [ "kind" .= ("instructed" :: Text)
                                , "seq" .= permission
                                , "plan_path" .= plan
                                , "plan_sha256" .= editedSha
                                ]
                            )
                other -> expectationFailure ("not one answer: " <> show other)
            shown <- called bin asked.at ["show"]
            shown `shouldSatisfy` mentions "(chief, on its own: \"confirm plans tonight\""

            -- The 10x asks again, and the user takes the permission back.
            again <- askedQid bin asked.at "Confirm" ["--to", "user", "and now?"]
            _ <-
                instructed bin asked ["Ask me about each plan.", "--replaces", show permission]

            refusesConfirm bin asked again

    it "stands on the autonomous mode's line alone, until the user turns it off" $ \repo -> do
        asked <- launchedAtConfirm bin hookBin repo
        _ <-
            called
                bin
                asked.chief
                ["chief", "autonomous", "on", "go on, confirm plans tonight"]

        _ <- succeeded =<< onTonight bin asked asked.qid

        again <- askedQid bin asked.at "Confirm" ["--to", "user", "and now?"]
        _ <- called bin asked.chief ["chief", "autonomous", "off", "I'm back"]
        refusesConfirm bin asked again
  where
    refusesConfirm bin asked qid =
        refusesAlone
            asked
            "holds it as Confirm, a kind only the user answers"
            (onTonight bin asked qid)

    -- The SHA-256 of "the plan, edited since".
    editedSha :: Text
    editedSha = "0380a97ed953078faa5ae84ee7fa8f3f9bcc33867c2357f7ebbd3362dfda6cdd"

{- | Chief's fleet run, and the run of an agent it launched that asked the user
which store.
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

{- | The launched agent asked which store as a design question, and a second
opinion on it agrees on A.
-}
launchedAsking :: FilePath -> FilePath -> Repo -> IO Asked
launchedAsking bin hookBin repo = do
    asked <- launchedAfter (\_ -> pure ()) "engineer" "Design" bin hookBin repo
    asked <$ agreed hookBin asked.chief "o1" asked.qid "which store?"

-- | The launched agent is a 10x that registered a plan and asked at its confirm, with no second opinion.
launchedAtConfirm :: FilePath -> FilePath -> Repo -> IO Asked
launchedAtConfirm bin = launchedAfter planned "10x" "Confirm" bin
  where
    planned at = do
        plan <- writtenPlan at
        for_
            [ startAt "plan"
            , ["record", "plan.done", plan]
            , ["override", "confirm", "the", "test", "asks", "here"]
            ]
            $ called bin at

{- | The launched agent did this in its run of this flow, then asked which store,
as this kind. Each repo's main holds a rules file with no word of sqlite.
-}
launchedAfter ::
    (Repo -> IO ()) -> String -> String -> FilePath -> FilePath -> Repo -> IO Asked
launchedAfter prepare flow kind bin hookBin repo = do
    chief <- exporting "STATE_SESSION" "s1" <$> githubServed repo
    _ <- rulesCommitted chief "Chief's own rules.\n"
    git
        chief {work = repo.root </> "origin.git"}
        ["fetch", "-q", repo.work, "feat:main"]

    let upstream = chief {work = repo.root </> "upstream"}
        origin = chief {work = githubOf repo </> "acme" </> "widget.git"}
        at =
            exporting
                "STATE_SESSION"
                "s2"
                chief {work = repo.root </> "widget", notes = repo.root </> "widget-notes"}
        inRoot = git chief {work = repo.root}
    inRoot ["init", "-q", "-b", "main", upstream.work]
    _ <- rulesCommitted upstream "No rules yet.\n"
    inRoot ["clone", "-q", "--bare", upstream.work, origin.work]
    inRoot ["clone", "-q", "git@github.com:acme/widget.git", at.work]

    chiefRun <- fleetRun bin hookBin chief
    run <- startedIn bin at ["--notes", at.notes, "--flow", flow]
    prepare at
    qid <- askedQid bin at kind ["--to", "user", "which", "store?"]
    _ <-
        called
            bin
            chief
            ( ["chief", "launched", "--repo", "acme/widget", "--worktree", at.work]
                <> ["--branch", "main", "--title", "the store", "--session", "s2"]
            )
    pure Asked {chief, chiefRun, at, run, qid, origin, upstream}

-- | This second-opinion agent of chief's agrees on A, the answer to this question.
agreed :: FilePath -> Repo -> Text -> Text -> Text -> IO ()
agreed hookBin chief agent qid question =
    workedThrough
        hookBin
        chief
        Subagent
            { role = "second-opinion"
            , agent
            , prompt = "Question " <> qid <> ": " <> question <> "\n"
            , report = "READY " <> qid <> " A\n"
            }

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
    revision repo "HEAD"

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

-- | Chief answers A to this question, by a permission to confirm plans tonight.
onTonight :: FilePath -> Asked -> Text -> IO Ran
onTonight bin asked qid =
    state
        bin
        asked.chief
        ["answer", Text.unpack qid, "A", "--quote", "confirm plans tonight"]

-- | Chief logs a permission of the user's, by these arguments: its seq.
instructed :: FilePath -> Asked -> [String] -> IO Int
instructed bin asked argv = do
    _ <- called bin asked.chief (["record", "instructed", "permission"] <> argv)
    newestOfChief asked "instructed"

-- | The seq of the newest event of this type in chief's run, which has one.
newestOfChief :: Asked -> Text -> IO Int
newestOfChief asked kind =
    maximum . (\rows -> [n | (n, _, of', _, _, _, _, _) <- rows, of' == kind])
        <$> storedRows (storeOf asked.chief) asked.chiefRun

-- | 'onSqlite' is refused for its quote.
refusesSqlite :: FilePath -> Asked -> IO ()
refusesSqlite bin asked =
    refusesAlone asked "in docs/rules.md on origin's main" (onSqlite bin asked)

-- | The answer is refused with these words, and neither run logs a line.
refusesAlone :: Asked -> Text -> IO Ran -> IO ()
refusesAlone asked why answer = do
    before <- logged

    ran <- answer

    (ran.code, ran.out) `shouldBe` (2, [])
    ran.err `shouldSatisfy` mentions why
    logged `shouldReturn` before
  where
    logged = traverse (storedRows (storeOf asked.chief)) [asked.chiefRun, asked.run]
