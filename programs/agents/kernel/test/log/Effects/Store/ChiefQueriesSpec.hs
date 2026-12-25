{- | The @state sql@ lines of chief's skill, taken from its files and run on a
real store. The runs its summary marks as launched by chief are the ones the
kernel's own rule ('launchedBy') names.
-}
module Effects.Store.ChiefQueriesSpec (spec) where

import Control.Monad (filterM)
import Data.Char (isAsciiLower)
import Data.Either (isRight)
import Data.Foldable (for_, toList)
import Data.List (group, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Effectful (Eff, (:>))
import Effects.Log (Log, locked)
import Effects.Log qualified as Log
import Effects.Store.Fixtures (atStore, cellsOf, column)
import Hedgehog (Gen, cover, evalIO, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Fuel (Fuel (Balanced))
import State.FlowName (LedFlow (..))
import State.Protocol.Caller qualified as Caller
import State.Protocol.Lineage (Lineage (..))
import State.Protocol.LineageGen (finished, sessionBy, stopped)
import State.Protocol.ProvenAnswer (launchedBy)
import State.Run.Ask (
    Above (TheUser),
    Kind (Pick),
    Link (Direct),
    Parent (..),
    Principal (..),
    QId (..),
 )
import State.Run.Event hiding (Url)
import State.Run.Event qualified as Event (Start (..))
import State.Run.EventGen (
    asksWhich,
    fuelSet,
    inSession,
    launchIn,
    lineOf,
    runId,
    sliceId,
    sliceOf,
    start,
    verbatim,
 )
import State.Run.Fold qualified as Fold
import State.Run.RunGen (flowGraph, plainTask, tenXLog)
import State.Run.Trigger (Trigger (ByInit))
import State.Step.Artifact (PlanCall (..), Shape (OwnPr))
import State.Step.Artifact qualified as Artifact (Task (..))
import System.Directory (doesFileExist, listDirectory)
import System.Environment (getEnv)
import System.FilePath (takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)

spec :: Spec
spec = describe "the queries of chief's skill" $ do
    it "are all taken from its files, and each runs with no SQL error" $ do
        files <- traverse Text.readFile =<< skillFiles
        let queries = concatMap queriesIn files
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
            take 1 [at | ["run", at, _] <- users]
                `shouldSatisfy` all ("engineer active at " `Text.isPrefixOf`)

    modifyMaxSuccess (const 60) $
        it "the_summary_marks_the_runs_launchedBy_names" . hedgehog $ do
            made <- forAll (Gen.list (Range.linear 1 8) genMade)
            (summary, _) <- evalIO stateQueries
            let logs = zipWith logOfMade [1 :: Int ..] made
            (marks, named) <-
                evalIO (onStore logs ((,) <$> marksIn summary <*> kernelMarks))
            let marked n = Map.lookup (nameOf n) marks == Just True
                agents = [(n, by, revival) | (n, Agent _ by revival) <- zip [1 :: Int ..] made]
                launchesOf wanted = [by | Chief' fleet <- made, (by, how) <- fleet, how == wanted]
            cover 20 "a marked run" (or marks)
            cover 10 "a marked run, revived" (or [marked n | (n, _, Just _) <- agents])
            cover 10 "a run whose launch was voided" $
                or [by `elem` launchesOf Taken && not (marked n) | (n, by, _) <- agents]
            cover 10 "two runs of a launched session" $
                any
                    ((> 1) . length)
                    (group (sort [by | (_, by, _) <- agents, by `elem` launchesOf Stands]))
            marks === named

-- | Every file of the skill that an agent reads.
skillFiles :: IO [FilePath]
skillFiles = do
    skill <- getEnv "CHIEF_SKILL"
    names <-
        traverse
            (\dir -> map (dir </>) <$> listDirectory dir)
            [skill, skill </> "references"]
    filterM doesFileExist (filter ((== ".md") . takeExtension) (concat names))

-- | The summary of state.md, and its other query for the agent of this run id.
stateQueries :: IO (Text, Text -> Text)
stateQueries = do
    skill <- getEnv "CHIEF_SKILL"
    queriesIn <$> Text.readFile (skill </> "references" </> "state.md") >>= \case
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
    pure
        ( Map.fromList
            (zip (column "run" table) (map (== "yes") (column "by_chief" table)))
        )

-- | Each active lead run of the store that reads, and whether 'launchedBy' takes it as chief's.
kernelMarks :: (Log :> es) => Eff es (Map Text Bool)
kernelMarks = do
    logs <- fmap catMaybes . traverse wholeLog =<< Log.roots
    let launched =
            concat
                [ launches (map (.event) (fst (Fold.unvoided (toList logged))))
                | logged <- logs
                , flowOf logged == Just FleetFlow
                ]
    owns <-
        Map.fromList
            <$> traverse (\session -> (session,) <$> ownOf session) (map (.session) launched)
    pure $
        Map.fromList
            [ ( runIdText state.run
              , isRight
                    (launchedBy launched (\s -> Map.findWithDefault Caller.NoOwnRun s owns) root)
              )
            | logged <- logs
            , Just flow <- [flowOf logged]
            , flow /= FleetFlow
            , Right state <- [Fold.replay (flowGraph flow) logged]
            , not (Fold.over state)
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
        Started from -> Just (runFlowName from.flow)
        _ -> Nothing

onStore :: [NonEmpty Envelope] -> (forall es. (Log :> es) => Eff es a) -> IO a
onStore logs program = withSystemTempDirectory "chief-queries" $ \dir -> do
    atStore
        dir
        ( for_
            logs
            (\logged -> locked (NonEmpty.head logged).run (const (toList logged, ())))
        )
    atStore dir program

-- | A run by the user but for its principal, started in this session, then these sessions' lines.
runBy :: Text -> Start -> Text -> [(Text, Event)] -> NonEmpty Envelope
runBy name from session later =
    NonEmpty.zipWith
        (\n (by, event) -> inSession (SessionId by) (lineOf (runId name) n event))
        (1 :| [2 ..])
        ((session, Started from) :| later)

fleet :: Text -> [Event] -> NonEmpty Envelope
fleet name = runBy name start {Event.flow = Leads Fleet} "s-chief" . map ("s-chief",)

launching :: Text -> Event
launching = Launched . launchIn . SessionId

-- | The run stopped, then went on in this other session.
revivedIn :: Text -> Text -> [(Text, Event)]
revivedIn old new =
    [ (old, sessionBy (ByInit Nothing))
    , (old, stopped)
    , (new, Reopened "go on")
    , (new, sessionBy (ByInit Nothing))
    ]

seeds :: [NonEmpty Envelope]
seeds =
    [ fleet "chief-old" [launching "s-earlier", stopped]
    , runBy "earlier" start "s-earlier" []
    , fleet
        "chief"
        ( map
            launching
            ["s-mine", "s-voided", "s-revived", "s-tenx", "s-unread", "s-finished"]
            <> [Voided 3 "a slip"]
        )
    , runBy
        "mine"
        start
        "s-mine"
        (map ("s-mine",) [asksWhich asked Pick Itself, Forwarded asked TheUser])
    , -- Only the first run a launched session starts is the one chief launched.
      runBy "mine-again" start "s-mine" []
    , runBy
        "users"
        start
        "s-users"
        ( map
            ("s-users",)
            [ fuelSet Balanced
            , Instructed
                (Instruction GoalInstruction (verbatim "Fix the login") Nothing)
                Nothing
            , Overridden (StateName "slice") "the plan is agreed"
            , SliceAdded (sliceOf "s1" [])
            , SliceAdded (sliceOf "s2" [])
            , SliceDropped (sliceId "s2")
            ]
        )
    , runBy "voided" start "s-voided" []
    , runBy "revived" start "s-revived" (revivedIn "s-revived" "s-new")
    , runBy
        "tenx"
        start {Event.flow = Leads TenX}
        "s-tenx"
        (map (("s-tenx",) . (.event)) (NonEmpty.tail (tenXLog tasks [])))
    , runBy
        "child"
        start
            { Event.principal = ByRole (Parent (runId "tenx") Direct) OwnPr ChildConfirms
            }
        "s-tenx"
        []
    , -- The log's end with no way there: the fold refuses it.
      runBy "unread" start "s-unread" (map ("s-unread",) (drop 1 finished))
    , runBy
        "finished"
        start
        "s-finished"
        (map ("s-finished",) (fuelSet Balanced : finished))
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
            , Chief' <$> Gen.list (Range.linear 0 4) ((,) <$> genSession <*> Gen.enumBounded)
            )
        ]
  where
    genSession = Gen.element ["s1", "s2", "s3"]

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
                <> [Voided seq' "a slip" | (seq', (_, Taken)) <- zip [2 ..] launched]
  where
    principal = \case
        AUser -> ByUser OwnPr
        ACaller -> ByCaller OwnPr
