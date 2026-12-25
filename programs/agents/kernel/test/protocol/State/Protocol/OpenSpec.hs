module State.Protocol.OpenSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Protocol.Lineage (Member (..))
import State.Protocol.LineageGen (
    at,
    engineer,
    finished,
    led,
    live,
    note,
    one,
    ready,
    running,
    stopped,
    stoppedShort,
 )
import State.Protocol.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession,
 )
import State.Protocol.Open
import State.Protocol.Pull.OpenPrs (
    Author (..),
    NoPrs (RepoNotShown),
    OpenPr (..),
    OpenPrs (..),
 )
import State.Protocol.Pull.OpenPrs qualified as OpenPrs (NoPrs (Unread))
import State.Protocol.Pull.Reads (UnreadRoot, unreadRoot)
import State.Protocol.PullGen (api, web)
import State.Protocol.Waiting (
    Ending (..),
    OpenQuestion (..),
    Relayed (..),
    Root (..),
 )
import State.Run.Ask (
    Above (TheUser),
    Kind (Pick),
    QId (..),
    Reply (Chose),
 )
import State.Run.Event (
    Asker (Itself),
    Decider (UserSaid),
    Event (Forwarded, QuestionParked),
    SessionId (..),
 )
import State.Run.Event qualified as Event (Event (Answered))
import State.Run.EventGen (
    asksWhich,
    oneLine,
    run,
    runId,
    start,
    verbatim,
 )
import State.Show (tshow)
import State.Step.Artifact (PrAddress (..), Repo (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Open" $ do
    describe "the agents" $ do
        it "are the sessions that run, each once, but chief's own" . hedgehog $ do
            ids <-
                forAll (Gen.list (Range.constant 0 8) (Gen.element ["chief", "a", "b", "c"]))
            cover 20 "one open in two processes" (length ids > length (distinct ids))
            map (.session) (agentsOf [] [] [live name Resting | name <- ids])
                === map SessionId (filter (/= "chief") (distinct ids))

        it "tell of two processes of a session the one that needs the user, or works" $
            [ agent.activity
            | pair <- [[Resting, Working "busy"], [AtDialog "permission", Working "busy"]]
            , agent <- agentsOf [] [] (map (live "a") pair)
            ]
                `shouldBe` [Working "busy", AtDialog "permission"]

        it "show the run that goes on of several, else the newest" $
            [ map runName (agentsOf roots [] [live "a" Resting])
            | roots <-
                [ [ledRun "r1" [], ledRun "r2" [stopped]]
                , [ledRun "r1" [], ledRun "r2" []]
                , [ledRun "r1" [stopped], ledRun "r2" [stopped]]
                , []
                ]
            ]
                `shouldBe` [[Just "r1"], [Just "r2"], [Just "r2"], [Nothing]]

        it "say how the run ended" $
            [ step
            | events <- [finished, [stopped]]
            , Agent {run = InRun _ step} <-
                agentsOf [ledRun "r1" events] [] [live "a" Resting]
            ]
                `shouldBe` [Ended EndFinished, Ended stoppedShort]

        it "leave out the session that took over last a run that does not read" $
            [ (agent.session, agent.run)
            | agent <-
                agentsOf
                    [Unread (runId "u1")]
                    [unreadBy ["a", "b"]]
                    [live "a" Resting, live "b" (AtDialog "permission")]
            ]
                `shouldBe` [(SessionId "a", NoRun)]

        it "show the run that goes on, or is newer, beside one that does not read" $
            [ map runName (agentsOf members [unreadBy ["a"]] [live "a" Resting])
            | members <-
                [ [ledRun "r1" [], Unread (runId "u1")]
                , [Unread (runId "u1"), ledRun "r1" [stopped]]
                , [ledRun "r1" [stopped], Unread (runId "u1")]
                ]
            ]
                `shouldBe` [[Just "r1"], [Just "r1"], []]

        it "do not tell again of a question that has its own row" $
            [ agent.activity
            | events <- [asked, []]
            , agent <- agentsOf [ledRun "r1" events] [] [live "a" (Asking "Which?")]
            ]
                `shouldBe` [Resting, Asking "Which?"]

        it "tell of a new question while an older one is parked" $
            [ agent.activity
            | agent <-
                agentsOf
                    [ledRun "r1" (asked <> [QuestionParked (QId run 2) (oneLine "later")])]
                    []
                    [live "a" (Asking "Where?")]
            ]
                `shouldBe` [Asking "Where?"]

    it "shows the questions of every root oldest first, then the unmoved answers so" $
        [ shown
        | row <-
            rowsAt
                0
                [ ledRun "r1" (note : note : asked)
                , ledRun "r2" (note : asked)
                , ledRun "r3" (note : asked <> [answer])
                , ledRun "r4" (asked <> [answer])
                ]
                (Whole (running "/t" []))
                NoRepo
        , Just shown <- [asking row]
        ]
            `shouldBe` [ ("question", runId "r2")
                       , ("question", runId "r1")
                       , ("unmoved", runId "r4")
                       , ("unmoved", runId "r3")
                       ]

    it "shows a question and counts the run when its session is gone" $
        kinds
            (rowsAt (24 * 60 * 60 + 60) [ledRun "r1" asked] (Whole (running "/t" [])) NoRepo)
            `shouldBe` ["question", "dead 1 0", "no_repo"]

    it "counts a dead run that was at work today as too young" $
        kinds (rowsAt 60 [ledRun "r1" [note]] (Whole (running "/t" [])) NoRepo)
            `shouldBe` ["dead 0 1", "no_repo"]

    it "counts every dead run, the young ones and those chief may close" $
        [ kinds
            ( rowsAt
                since
                [ledRun "r1" [note], ledRun "r2" [note]]
                (Whole (running "/t" []))
                NoRepo
            )
        | since <- [60, 24 * 60 * 60 + 60]
        ]
            `shouldBe` [["dead 0 2", "no_repo"], ["dead 2 0", "no_repo"]]

    it "gives a run that does not read no row and no count, its session gone or not" $
        [ openRows
            (addUTCTime (48 * 60 * 60) (at 3))
            (SessionId "chief")
            []
            [Unread (runId "u1")]
            [unreadBy ["a", "b"]]
            (Whole (running "/t" sessions))
            NoRepo
        | sessions <- [[], [live "b" Resting]]
        ]
            `shouldBe` [[NoRepoRow], [NoRepoRow]]

    it "shows a session with no run, as the admin one, as a plain row and no more" $
        rowsAt (48 * 60 * 60) [] (Whole (running "/t" [live "admin" Resting])) NoRepo
            `shouldBe` [AgentRow (Agent NoRun Resting (SessionId "admin") Nothing Nothing), NoRepoRow]

    it "counts no run as dead when not every session is told, and shows the rest" $
        [ kinds (rowsAt (48 * 60 * 60) [ledRun "r1" asked] (Partial "why" told') NoRepo)
        | told' <- [[], [live "b" Resting]]
        ]
            `shouldBe` [ ["question", "error", "no_repo"]
                       , ["question", "agent", "error", "no_repo"]
                       ]

    describe "the PRs" $ do
        it
            "each has a row with its run, Dependabot's share one, and those past the list a count"
            $ rowsNaming
                [web]
                0
                [engineer "r1" (ready one)]
                (Whole (running "/t" []))
                ( Answered
                    ( (api, Right (OpenPrs 9 [pr 1, pr 2, bot 3, bot 4]))
                        :| [(web, Left RepoNotShown)]
                    )
                )
                `shouldBe` [ PrRow (pr 1) (Just (runId "r1"))
                           , PrRow (pr 2) Nothing
                           , DependabotRow api (3 :| [4])
                           , MoreRow api 5
                           , ErrorRow (RepoFault web RepoNotShown)
                           ]

        it
            "have no error for a repository not shown that only a run named, but one it failed on has"
            $ [ rowsNaming
                    named
                    0
                    [engineer "r1" (ready one)]
                    (Whole (running "/t" []))
                    (Answered (pure (api, Left why)))
              | named <- [[], [Repo "Acme" "API"]]
              , why <- [RepoNotShown, OpenPrs.Unread "GitHub failed"]
              ]
                `shouldBe` [ []
                           , [ErrorRow (RepoFault api (OpenPrs.Unread "GitHub failed"))]
                           , [ErrorRow (RepoFault api RepoNotShown)]
                           , [ErrorRow (RepoFault api (OpenPrs.Unread "GitHub failed"))]
                           ]

        it "are all told, each in a row or a count" . hedgehog $ do
            prs <- forAll (Gen.list (Range.linear 0 8) genPr)
            past <- forAll (Gen.int (Range.linear 0 3))
            let rows =
                    rowsAt
                        0
                        []
                        (Whole (running "/t" []))
                        (Answered (pure (api, Right (OpenPrs (length prs + past) prs))))
            sum (map told rows) === length prs + past

        it "are asked of each repository once, whatever its case, a run's too" $
            reposAsked
                [web, Repo "Acme" "WEB"]
                [engineer "r1" (ready one), engineer "r2" [note]]
                `shouldBe` [web, api]
  where
    asking = \case
        QuestionRow open -> Just ("question" :: Text, open.root.run)
        UnmovedRow relayed -> Just ("unmoved", relayed.root.run)
        AgentRow _ -> Nothing
        DeadRow _ _ -> Nothing
        PrRow _ _ -> Nothing
        DependabotRow _ _ -> Nothing
        MoreRow _ _ -> Nothing
        NoRepoRow -> Nothing
        ErrorRow _ -> Nothing
    told = \case
        PrRow _ _ -> 1
        DependabotRow _ numbers -> length numbers
        MoreRow _ count -> fromIntegral count
        QuestionRow _ -> 0
        UnmovedRow _ -> 0
        AgentRow _ -> 0
        DeadRow _ _ -> 0
        NoRepoRow -> 0
        ErrorRow _ -> 0
    runName agent = case agent.run of
        InRun root _ -> lookup root.run [(runId name, name) | name <- ["r1", "r2"]]
        NoRun -> Nothing

agentsOf :: [Member] -> [UnreadRoot] -> [LiveSession] -> [Agent]
agentsOf members unread sessions =
    [ agent
    | AgentRow agent <-
        openRows
            (at 0)
            (SessionId "chief")
            []
            members
            unread
            (Whole (running "/t" sessions))
            NoRepo
    ]

rowsAt ::
    NominalDiffTime -> [Member] -> Listing -> Pulls -> [Row]
rowsAt = rowsNaming []

-- | With these repositories named.
rowsNaming ::
    [Repo] ->
    NominalDiffTime ->
    [Member] ->
    Listing ->
    Pulls ->
    [Row]
rowsNaming named since members =
    openRows (addUTCTime since start') (SessionId "chief") named members []
  where
    start' = at 3 :: UTCTime

kinds :: [Row] -> [Text]
kinds = map $ \case
    QuestionRow _ -> "question"
    UnmovedRow _ -> "unmoved"
    AgentRow _ -> "agent"
    DeadRow closable young -> "dead " <> tshow closable <> " " <> tshow young
    PrRow _ _ -> "pr"
    DependabotRow _ _ -> "dependabot"
    MoreRow _ _ -> "more"
    NoRepoRow -> "no_repo"
    ErrorRow _ -> "error"

-- | A run that session @a@ leads.
ledRun :: Text -> [Event] -> Member
ledRun name events = led (runId name) start [(SessionId "a", event) | event <- events]

-- | The log of run @u1@, which does not read: these sessions took it over in turn.
unreadBy :: [Text] -> UnreadRoot
unreadBy sessions =
    unreadRoot
        (runId "u1")
        [ "{\"type\":\"session_started\",\"session_id\":\"" <> name <> "\"}"
        | name <- sessions
        ]

asked :: [Event]
asked = [asksWhich qid Pick Itself, Forwarded qid TheUser]
  where
    qid = QId run 2

-- | The answer to 'asked', given through chief.
answer :: Event
answer = Event.Answered (QId run 2) (Chose "A") TheUser (UserSaid (verbatim "A"))

distinct :: [Text] -> [Text]
distinct ids = filter (`elem` ids) ["a", "b", "c", "chief"]

pr, bot :: Int -> OpenPr
pr number = OpenPr (PrAddress api (fromIntegral number)) "Fix" False SomeoneElse Nothing
bot number = (pr number) {author = Dependabot}

genPr :: Gen OpenPr
genPr = Gen.choice [pr <$> number, bot <$> number]
  where
    number = Gen.int (Range.linear 1 99)
