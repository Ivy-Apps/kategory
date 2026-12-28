{- | The @state sql@ lines of chief's skill, taken from its files and run on a
real store. The runs its summary marks as launched by chief are the ones the
kernel's own rule ('launchedBy') names, and it dates a run as 'lastActivity' does.
-}
module Processes.Chief.QueriesSpec (spec) where

import App.Store.Log (Log)
import App.Store.Log qualified as Log
import Control.Monad (filterM)
import Data.Char (isAsciiLower)
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.List (group, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Effectful (Eff, (:>))
import Engine.Graph.Step (StateName (..))
import Engine.Run.Stored.Event (AgentLaunch (..), EngineEvent (..), Start)
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Principal (Link (..), Parent (..), Principal (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Questions.Api (QuestionEvent (..))
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Question (Above (TheUser), Kind (Pick))
import Facts.Workgraph.Api (WorkgraphEvent (..))
import Facts.Workgraph.Testlib.SliceGen (sliceOf)
import Hedgehog (Gen, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (Lineage (..))
import Processes.Chief.Logic.ProvenAnswer (launchedBy)
import Processes.Chief.Testlib.LineageGen (
    finished,
    sessionBy,
    sessionEnd,
    stopped,
 )
import Processes.Hooks.Data.Stored.Observation (
    Observation (WakeArmed),
    Quiet (..),
 )
import Run.Caller qualified as Caller
import Run.Event
import Run.Fold qualified as Fold
import Run.Stall (lastActivity)
import Run.State qualified as State
import Run.Testlib.EventGen (asksWhich)
import Run.Testlib.LogLines (fuelSet, inSession, lineOf, start)
import Run.Testlib.ObservationGen (genObservation)
import Run.Testlib.RunGen (flowGraph, tenXLog)
import Run.Testlib.SessionGen (launchIn)
import Run.Testlib.Store.Fixtures (atStore, cellsOf, column, writeLogs)
import Shared.Stored.FlowName (FlowName (..), LedFlow (..))
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.Id (SessionId (..), runIdText)
import Shared.Stored.QId (QId (..))
import Shared.Stored.StepArtifact (
    PlanCall (..),
    Repo (..),
    RunFlow (..),
    Shape (..),
    runFlowName,
 )
import Shared.Stored.StepArtifact qualified as Artifact (Task (..))
import Shared.Stored.Trigger (Trigger (ByInit))
import Shared.Testlib.Spelled (runId, sliceId, verbatim)
import Shared.Testlib.TaskFixtures (plainTask)
import System.Directory (doesFileExist, listDirectory)
import System.Environment (getEnv)
import System.FilePath (takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "the queries of chief's skill" $ do
    it "are all taken from its files, and each runs with no SQL error" $ do
        files <- traverse Text.readFile =<< skillFiles
        let queries = foldMap queriesIn files
        length queries `shouldBe` sum (map (Text.count opening) files)

        answers <- onStore seeds (traverse (Log.sql . filled) queries)

        [(query, refusal) | (query, Left refusal) <- zip queries answers] `shouldBe` []

    it "are two in state.md, and only the second takes the agent's run id" $ do
        (summary, depth) <- stateQueries
        map placeholders [summary, depth "mine"] `shouldBe` [[], []]
        depth "mine" `shouldNotBe` depth "users"

    describe "the summary" $ do
        it "lists each active lead run that reads, and marks the ones chief launched" $ do
            (summary, _) <- stateQueries
            marks <- onStore seeds (marksIn summary)

            marks
                `shouldBe` Map.fromList
                    [ ("mine", True)
                    , ("mine-again", False)
                    , ("users", False)
                    , ("voided", False)
                    , ("revived", True)
                    , ("earlier", True)
                    , ("tenx", True)
                    ]

        it "marks the runs the kernel's own rule names" $ do
            (summary, _) <- stateQueries
            (marks, named) <- onStore seeds ((,) <$> marksIn summary <*> kernelMarks)
            marks `shouldBe` named

        it
            "tells the open question, the title, the repository of a 10x and the newest session"
            $ do
                (summary, _) <- stateQueries
                table <- onStore seeds (rowsOf summary)
                let cell name of' = lookup of' (zip (column "run" table) (column name table))
                cell "question" "mine" `shouldBe` Just "mine:2 Which?"
                cell "question" "users" `shouldBe` Just "\\N"
                cell "title" "mine" `shouldBe` Just "Fix the login redirect"
                cell "title" "users" `shouldBe` Just "\\N"
                cell "repo" "tenx" `shouldBe` Just "acme/api"
                cell "session" "revived" `shouldBe` Just "s-new"
                cell "goal" "users" `shouldBe` Just "Fix the login"

        it
            "dates a run by its tree's last act, not its session's end or a wake, newest first"
            $ do
                (summary, _) <- stateQueries
                table <-
                    onStore
                        [ runIn
                            "cut"
                            start
                            "s-cut"
                            [sessionBy (ByInit Nothing), Observed (WakeArmed (Quiet 1800)), sessionEnd]
                        , runIn "cut-child" (childOf "cut") "s-child" [fuelSet Balanced]
                        , runIn "asleep" start "s-asleep" []
                        , runIn "busy" start "s-busy" (replicate 2 (goal "Go on" Nothing))
                        ]
                        (rowsOf summary)

                zip (column "run" table) (column "last_act" table)
                    `shouldBe` [ ("busy", "2025-11-21T00:00:03.000Z")
                               , ("cut", "2025-11-21T00:00:02.000Z")
                               , ("asleep", "2025-11-21T00:00:01.000Z")
                               ]

    describe "one agent in depth" $ do
        it "shows a 10x's tasks" $ do
            (_, depth) <- stateQueries
            rows <- onStore seeds (cellsOf <$> rowsOf (depth "tenx"))
            [text | ["task", _, text] <- rows] `shouldBe` ["Task t1", "Task t2"]

        it "shows an open question, the goal in force and no dropped slice" $ do
            (_, depth) <- stateQueries
            [mine, users] <-
                onStore seeds (traverse (fmap cellsOf . rowsOf . depth) ["mine", "users"])
            [row | row@("question" : _) <- mine]
                `shouldBe` [["question", "mine:2 awaiting_answer", "Which?"]]
            [text | ["goal", _, text] <- users] `shouldBe` ["Fix the login"]
            [at | ["slice", at, _] <- users] `shouldBe` ["s1 open"]
            [at | ["run", at, _] <- users] `shouldBe` ["engineer active at slice"]

    modifyMaxSuccess (const 60) $
        it "the_summary_marks_the_runs_launchedBy_names" . hedgehog $ do
            made <- forAll (Gen.list (Range.constant 1 8) genMade)
            (summary, _) <- evalIO stateQueries
            let logs = zipWith logOfMade [1 :: Int ..] made
            (marks, named) <-
                evalIO (onStore logs ((,) <$> marksIn summary <*> kernelMarks))
            let marked n = Map.lookup (nameOf n) marks == Just True
                agents = [(n, by, revival) | (n, Agent _ by revival) <- zip [1 :: Int ..] made]
                launchesOf wanted = [by | Chief' launched <- made, (by, how) <- launched, how == wanted]
            cover 20 "a marked run" (or marks)
            cover 10 "a marked run, revived" (or [marked n | (n, _, Just _) <- agents])
            cover 10 "a run whose launch was voided" $
                or [by `elem` launchesOf Taken && not (marked n) | (n, by, _) <- agents]
            cover 10 "two runs of a launched session" $
                any
                    ((> 1) . length)
                    (group (sort [by | (_, by, _) <- agents, by `elem` launchesOf Stands]))
            marks === named

    modifyMaxSuccess (const 30)
        $ it "the_summary_dates_a_run_as_lastActivity_does_but_for_session_starts"
            . hedgehog
        $ do
            laters <-
                forAll (Gen.list (Range.singleton 20) (Gen.list (Range.constant 0 4) genLater))
            (summary, _) <- evalIO stateQueries
            let logs =
                    [ runIn (nameOf n) start "s" later
                    | (n, later) <- zip [1 ..] laters
                    ]
                dated = lastActivity . withoutSessionStarts
            table <- evalIO (onStore logs (rowsOf summary))
            Map.fromList
                ( zip
                    (column "run" table)
                    (map (iso8601ParseM . Text.unpack) (column "last_act" table))
                )
                === Map.fromList
                    [(nameOf n, Just (dated logged)) | (n, logged) <- zip [1 ..] logs]

-- | Every file of the skill that an agent reads.
skillFiles :: IO [FilePath]
skillFiles = do
    skill <- getEnv "CHIEF_SKILL"
    names <-
        traverse
            (\dir -> map (dir </>) <$> listDirectory dir)
            [skill, skill </> "references"]
    filterM doesFileExist (foldMap (filter ((== ".md") . takeExtension)) names)

-- | The summary of state.md, and its other query for the agent of this run id.
stateQueries :: IO (Text, Text -> Text)
stateQueries = do
    skill <- getEnv "CHIEF_SKILL"
    text <- Text.readFile (skill </> "references" </> "state.md")
    case queriesIn text of
        [summary, depth] -> pure (summary, \agent -> Text.replace "<agent>" agent depth)
        other -> fail ("state.md holds " <> show (length other) <> " queries, not 2")

opening :: Text
opening = "state sql \""

-- | Each query of a text, up to the quote that closes it on its line.
queriesIn :: Text -> [Text]
queriesIn = mapMaybe closed . drop 1 . Text.splitOn opening
  where
    closed after = case Text.breakOn "\"" (Text.takeWhile (/= '\n') after) of
        (_, "") -> Nothing
        (query, _) -> Just query

-- | The @\<word>@ placeholders of a query.
placeholders :: Text -> [Text]
placeholders query =
    [ "<" <> word <> ">"
    | after <- drop 1 (Text.splitOn "<" query)
    , let (word, rest) = Text.span (\c -> isAsciiLower c || c == '-') after
    , not (Text.null word)
    , ">" `Text.isPrefixOf` rest
    ]

-- | A number stands in for a run id in quotes and for a bare seq.
filled :: Text -> Text
filled query = foldr (`Text.replace` "1") query (placeholders query)

rowsOf :: (Log :> es) => Text -> Eff es Text
rowsOf query = either (error . show) id <$> Log.sql query

marksIn :: (Log :> es) => Text -> Eff es (Map Text Bool)
marksIn summary = do
    table <- rowsOf summary
    pure . Map.fromList . zip (column "run" table) . map (== "yes") $
        column "by_chief" table

-- | Each active lead run of the store that reads, and whether 'launchedBy' takes it as chief's.
kernelMarks :: (Log :> es) => Eff es (Map Text Bool)
kernelMarks = do
    logs <- fmap catMaybes . traverse wholeLog =<< Log.roots
    let launched =
            foldMap
                (launches . map (.event) . fst . Fold.unvoided . toList)
                (filter ((== Just FleetFlow) . flowOf) logs)
        ownIn owns session = Map.findWithDefault Caller.NoOwnRun session owns
    owns <-
        Map.fromList
            <$> traverse (\launch -> (launch.session,) <$> ownOf launch.session) launched
    pure $
        Map.fromList
            [ (runIdText state.run, isRight (launchedBy launched (ownIn owns) root))
            | logged <- logs
            , Just flow <- [flowOf logged]
            , flow /= FleetFlow
            , Right state <- [Fold.replay (flowGraph flow) logged]
            , not (State.over state)
            , let root = Lineage logged state []
            ]
  where
    wholeLog of' =
        Log.readUntil of' Nothing >>= \case
            Right Log.Logged {events = first : rest} -> pure (Just (first :| rest))
            _ -> pure Nothing
    ownOf session =
        Caller.ownRun session . catMaybes
            <$> (traverse Log.firstEvent =<< Log.ofSession session)
    flowOf logged = case (NonEmpty.head logged).event of
        OfEngine (Started from) -> Just (runFlowName from.flow)
        _ -> Nothing

onStore :: [NonEmpty Envelope] -> (forall es. (Log :> es) => Eff es a) -> IO a
onStore logs program = withSystemTempDirectory "chief-queries" $ \dir -> do
    atStore dir (writeLogs logs)
    atStore dir program

-- | A run by the user but for its principal, started in this session, then these sessions' lines.
runBy :: Text -> Start -> Text -> [(Text, Event)] -> NonEmpty Envelope
runBy name from session later =
    NonEmpty.zipWith
        (\n (by, event) -> inSession (SessionId by) (lineOf (runId name) n event))
        (1 :| [2 ..])
        ((session, OfEngine (Started from)) :| later)

-- | 'runBy' whose every line is of the session it started in.
runIn :: Text -> Start -> Text -> [Event] -> NonEmpty Envelope
runIn name from session = runBy name from session . map (session,)

fleet :: Text -> [Event] -> NonEmpty Envelope
fleet name = runIn name start {Event.flow = Leads Fleet} "s-chief"

childOf :: Text -> Start
childOf parent =
    start
        { Event.principal = ByRole (Parent (runId parent) Direct) OwnPr ChildConfirms
        }

-- | The user's goal, and the seq of the one it replaces.
goal :: Text -> Maybe Natural -> Event
goal text = OfNote . Instructed (Instruction GoalInstruction (verbatim text) Nothing)

launching :: Text -> Event
launching = OfEngine . Launched . launchIn . SessionId

-- | The run stopped, then went on in this other session.
revivedIn :: Text -> Text -> [(Text, Event)]
revivedIn old new =
    [ (old, sessionBy (ByInit Nothing))
    , (old, stopped)
    , (new, OfEngine (Reopened "go on"))
    , (new, sessionBy (ByInit Nothing))
    ]

seeds :: [NonEmpty Envelope]
seeds =
    [ fleet "chief-old" [launching "s-earlier", stopped]
    , runIn "earlier" start "s-earlier" []
    , fleet
        "chief"
        ( map
            launching
            ["s-mine", "s-voided", "s-revived", "s-tenx", "s-unread", "s-finished"]
            <> [OfEngine (Voided 3 "a slip")]
        )
    , runIn
        "mine"
        start
        "s-mine"
        [asksWhich asked Pick Itself, OfQuestion (Forwarded asked TheUser)]
    , -- Only the first run a launched session starts is the one chief launched.
      runIn "mine-again" start "s-mine" []
    , runIn
        "users"
        start
        "s-users"
        [ fuelSet Balanced
        , goal "Fix the sign-up" Nothing
        , goal "Fix the login" (Just 3)
        , goal "Fix the logout" Nothing
        , OfEngine (Voided 5 "a slip")
        , OfEngine (Overridden (StateName "slice") "the plan is agreed")
        , OfWorkgraph (SliceAdded (sliceOf "s1" []))
        , OfWorkgraph (SliceAdded (sliceOf "s2" []))
        , OfWorkgraph (SliceDropped (sliceId "s2"))
        ]
    , runIn "voided" start "s-voided" []
    , runBy "revived" start "s-revived" (revivedIn "s-revived" "s-new")
    , runIn
        "tenx"
        start {Event.flow = Leads TenX}
        "s-tenx"
        (map (.event) (NonEmpty.tail (tenXLog tasks [])))
    , runIn "child" (childOf "tenx") "s-tenx" []
    , -- The log's end with no way there: the fold refuses it.
      runIn "unread" start "s-unread" (drop 1 finished)
    , runIn "finished" start "s-finished" (fuelSet Balanced : finished)
    ]
  where
    asked = QId (runId "mine") 2
    tasks = inApi "t1" :| [inApi "t2"]
    inApi name = (plainTask name []) {Artifact.repo = Just (Repo "acme" "api")}

-- | A run of a generated store.
data Made
    = -- | A lead's run: who started it, in which session, and the one it was revived in.
      Agent Starter Text (Maybe Text)
    | -- | A chief's run: the sessions it launched.
      Chief' [(Text, Launching)]
    deriving stock (Show)

data Starter = AUser | ACaller
    deriving stock (Bounded, Enum, Show)

-- | Whether a launch stands, or a later line took it back.
data Launching = Stands | Taken
    deriving stock (Bounded, Enum, Eq, Show)

genMade :: Gen Made
genMade =
    Gen.frequency
        [ (3, Agent <$> Gen.enumBounded <*> genSession <*> Gen.maybe genSession)
        ,
            ( 2
            , Chief'
                <$> Gen.list (Range.constant 1 4) ((,) <$> genSession <*> Gen.enumBounded)
            )
        ]
  where
    genSession = Gen.element ["s1", "s2", "s3"]

-- | A later line of a run that stays active: any observation, an act or a session's start.
genLater :: Gen Event
genLater =
    Gen.frequency
        [ (3, Observed <$> genObservation)
        , (1, Gen.element [goal "Go on" Nothing, sessionBy (ByInit Nothing)])
        ]

{- | The log with no session's start. The kernel takes one as an act, but the
summary does not: a session that comes back by itself must not hide a cut run.
-}
withoutSessionStarts :: NonEmpty Envelope -> NonEmpty Envelope
withoutSessionStarts (first :| rest) = first :| filter (not . starts . (.event)) rest
  where
    starts = \case
        OfEngine (SessionStarted _) -> True
        _ -> False

nameOf :: Int -> Text
nameOf n = "r" <> Text.pack (show n)

logOfMade :: Int -> Made -> NonEmpty Envelope
logOfMade n = \case
    Agent by session revival ->
        runBy
            (nameOf n)
            start {Event.principal = principal by}
            session
            (foldMap (revivedIn session) revival)
    Chief' launched ->
        fleet (nameOf n) $
            map (launching . fst) launched
                <> [OfEngine (Voided seq' "a slip") | (seq', (_, Taken)) <- zip [2 ..] launched]
  where
    principal = \case
        AUser -> ByUser OwnPr
        ACaller -> ByCaller OwnPr
