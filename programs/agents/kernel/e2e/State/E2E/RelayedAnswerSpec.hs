-- | The user's answers relayed by chief, from the ask to the agent's next work, on the built binaries.
module State.E2E.RelayedAnswerSpec (spec) where

import Data.Aeson (Value (Null), object, (.=))
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import State.E2E.Drive
import State.E2E.Harness
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = stateSpec $ \bin hookBin -> describe "chief's relayed answer" $ do
    it "answers two runs by their codes, each logging the user's words" $ \repo -> do
        (alpha, beta) <- twoAsking bin hookBin repo

        answered <-
            relayed bin repo (alpha.code <> " A, " <> beta.code <> " 3") "A and 3"

        answered
            `shouldBe` [ "answered: "
                            <> asking.qid
                            <> " \"which store?\" -> \""
                            <> reply
                            <> "\" in run "
                            <> asking.run
                       | (asking, reply) <- [(alpha, "A"), (beta, "3")]
                       ]
        for_ [(alpha, "A"), (beta, "3")] $ \(asking, reply :: Text) ->
            eventsOf ["answered"] repo asking.run
                `shouldReturn` [
                                   ( "answered"
                                   , object
                                        [ "qid" .= asking.qid
                                        , "reply" .= ("chose" :: Text)
                                        , "answer" .= reply
                                        , "by" .= object ["kind" .= ("user" :: Text)]
                                        , "decided_by"
                                            .= object
                                                [ "kind" .= ("user_said" :: Text)
                                                , "words" .= ("A and 3" :: Text)
                                                ]
                                        ]
                                   )
                               ]

    it "reports an answer unmoved past a new session, until its agent records work" $ \repo -> do
        (alpha, beta) <- twoAsking bin hookBin repo
        let unmoved asking = ["unmoved", asking.code, asking.qid, asking.run, "user"]
        _ <- relayed bin repo (alpha.code <> " A, " <> beta.code <> " 3") "A and 3"
        answered <- waiting bin repo

        _ <- resumedBy "s2" bin hookBin alpha.at alpha.run
        resumed <- waiting bin repo
        _ <- driveOn bin alpha.at [Record ["fuel.set", "max"]]
        worked <- waiting bin repo

        (answered, resumed, worked)
            `shouldBe` ([unmoved alpha, unmoved beta], [unmoved alpha, unmoved beta], [unmoved beta])

    it "replaces chief's own answer, and tells the agent what was replaced" $ \repo -> do
        (alpha, _) <- twoAsking bin hookBin repo
        next <- (+ 1) . length <$> dumpOf bin repo alpha.run
        -- No command writes chief's own answer yet.
        appendByHand repo alpha.run next $
            OlderEvent
                1
                "answered"
                ( "{\"qid\":\""
                    <> alpha.qid
                    <> "\",\"reply\":\"chose\",\"answer\":\"A\",\"by\":{\"kind\":\"user\"},\"decided_by\":{\"kind\":\"proven\",\"run\":\"f1\",\"source\":{\"kind\":\"instructed\",\"seq\":3},\"quote\":\"no new verb\",\"opinion\":17}}"
                )

        _ <- relayed bin repo (alpha.code <> " B") "B, not A"

        shown <- succeeded =<< state bin alpha.at ["show"]
        take 2 (drop 1 (dropWhile (/= "answered:") shown))
            `shouldBe` [ "  "
                            <> alpha.qid
                            <> " Design: which store? - \"B\" (the user, through chief: \"B, not A\")"
                       , "    replaced: chief had answered \"A\". Check what you did with it"
                       ]

    it "denies a subagent the relayed answer, and lets its lead run it" $ \repo -> do
        (alpha, _) <- twoAsking bin hookBin repo
        let command = "state answer \"" <> alpha.code <> " A\" --said \"A\""
            decisionFor agent =
                replyField "decision"
                    <$> (succeeded =<< hook hookBin repo "route" (ranIn repo agent command))

        subagent <- decisionFor (worker "a1" "implementer")
        lead <- decisionFor Null

        (subagent, lead) `shouldBe` (Just "deny", Nothing)

-- | A root run waiting on the user: its worktree, and its question's id and code.
data Asking = Asking {at :: Repo, run :: Text, qid :: Text, code :: Text}

{- | Chief's fleet run, led by the session @s1@, and a run in each of two
GitHub repos that asked the user which store.
-}
twoAsking :: FilePath -> FilePath -> Repo -> IO (Asking, Asking)
twoAsking bin hookBin repo = do
    _ <- fleetRun bin hookBin repo
    (,) <$> asking "alpha" "A" <*> asking "beta" "B"
  where
    asking name letter = do
        -- Worktrees share the config: each run's start reads the origin set last.
        git
            repo
            ["config", "remote.origin.url", "https://github.com/o/" <> name <> ".git"]
        at <- worktree repo name
        run <- startedIn bin at ["--notes", repo.root </> (name <> "-notes")]
        qid <- askedQid bin at "Design" ["--to", "user", "which", "store?"]
        pure Asking {at, run, qid, code = letter <> Text.takeWhileEnd (/= ':') qid}

-- | These answers, relayed by chief's session with the user's words: what it printed.
relayed :: FilePath -> Repo -> Text -> String -> IO [Text]
relayed bin repo answers said =
    succeeded
        =<< state
            bin
            (exporting "STATE_SESSION" "s1" repo)
            ["answer", Text.unpack answers, "--said", said]

-- | The rows of @state report waiting@: each one's kind, code, question id, run and last cell.
waiting :: FilePath -> Repo -> IO [[Text]]
waiting bin repo =
    map ((\cells -> take 4 cells <> take 1 (reverse cells)) . Text.splitOn "\t")
        <$> (succeeded =<< state bin repo ["report", "waiting"])
