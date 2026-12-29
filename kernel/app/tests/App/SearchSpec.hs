module App.SearchSpec (spec) where

import App.Effects.Log qualified as Log
import App.Search (Query (..))
import App.Testlib.Store (atStore, cellsOf, raw, writeLogs)
import Data.Foldable (for_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Database.SQLite.Simple qualified as SQLite
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Child (
    Stop (..),
    StopCause (..),
    StopReason (..),
 )
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    Start (..),
 )
import Engine.Run.Stored.Principal (
    Link (..),
    Op (..),
    Parent (..),
    Principal (..),
 )
import Engine.Store.Query (Bounds (..), parseSince)
import Engine.Store.Search (searchWords)
import Run.Event
import Run.Testlib.EventGen (drafted, goalTold, ruleTold)
import Run.Testlib.LogLines (inSession, noted)
import Shared.Stored.FlowName (LedFlow (..), ReviewedFlow (PrReview))
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    PlanCall (..),
    Repo (..),
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    Url (..),
 )
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (absolutePath, oneLine, runId, spelled, titled)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "App.Search" $ do
    describe "a run's row" $ do
        it
            "tells its last time, status, repository, flow, parent and title under the window line"
            $ do
                let child =
                        logOn "c1" (byRole "p1") (Just (Repo "o" "r")) $
                            ("2026-12-01", goal "Plan the zebra roadmap")
                                :| [("2026-12-02", noted "a note")]
                found <-
                    searched
                        [logOn "p1" user Nothing (onDay (noted "a parent" :| [])), child]
                        "zebra"
                        everyDay
                found
                    `shouldBe` "window: every day\n\
                               \c1\t2026-12-02T00:00:00.000Z\tactive\to/r\tengineer\tp1\tPlan the zebra roadmap\n"

        it
            "titles a run by the title it was given, else its launch, else its goal, else the PR it reviews, else a dash"
            $ do
                let reviewing = Reviews PrReview (ReviewsPr (Url "https://github.com/o/r/pull/7"))
                rows <-
                    zebraRows
                        [ launching "fleet" "2026-12-01" "The launch title"
                        , ownRun "launched" (goal "A goal" :| [zebra])
                        , launchingIn otherSession "fleet2" "2026-12-01" "Another launch title"
                        , inSession otherSession
                            <$> logOn "given" user Nothing (onDay (given "The given title" :| [zebra]))
                        , logOn "goal" user Nothing (onDay (goal "\n A goal \nmore" :| [zebra]))
                        , logWith reviewing "review" user Nothing (onDay (zebra :| []))
                        , zebraOf "bare"
                        ]
                sort [(name, row !! 6) | row@(name : _) <- rows]
                    `shouldBe` [ ("bare", "-")
                               , ("given", "The given title")
                               , ("goal", "A goal")
                               , ("launched", "The launch title")
                               , ("review", "https://github.com/o/r/pull/7")
                               ]

        it "escapes a control character of a title" $ do
            rows <-
                zebraRows [logOn "r1" user Nothing (onDay (goal "red \ESC[31m zebra" :| []))]
            map (!! 6) rows `shouldBe` ["red \\x1b[31m zebra"]

        it "escapes a control character of a title the run was given" $ do
            rows <-
                zebraRows [logOn "r1" user Nothing (onDay (given "red \ESC[31m zebra" :| []))]
            map (!! 6) rows `shouldBe` ["red \\x1b[31m zebra"]

        it "reads the status of a run whose graph lost an edge its log takes" $ do
            rows <-
                zebraRows
                    [logOn "r1" user Nothing (onDay (zebra :| [drafted mempty draft, stopped]))]
            map (!! 2) rows `shouldBe` ["stopped"]

        it "says unknown for a status no replay tells" $ do
            rows <-
                rowsOf
                    <$> searchedWith
                        [("r1", "overridden")]
                        [zebraOf "r1"]
                        "zebra"
                        everyDay
            map (!! 2) rows `shouldBe` ["unknown"]

    it "finds a run by the title it was given" $ do
        found <-
            searched
                [logOn "r1" user Nothing (onDay (given "Peel the kiwi" :| [])), zebraOf "r2"]
                "kiwi"
                everyDay
        rowIds found `shouldBe` ["r1"]

    describe "the window" $ do
        it "holds its start and not its end" $
            idsIn
                (between "2026-12-02" "2026-12-03")
                [onlyOn day | day <- ["2026-12-01", "2026-12-02", "2026-12-03"]]
                >>= (`shouldBe` ["2026-12-02"])

        it "holds a run whose only event in it is a middle one" $ do
            let across =
                    logOn "r1" user Nothing $
                        ("2026-12-01", zebra)
                            :| [("2026-12-05", noted "middle"), ("2026-12-09", noted "last")]
            idsIn (between "2026-12-04" "2026-12-06") [across] >>= (`shouldBe` ["r1"])

        it "is told by its first line, whichever ends it has" $ do
            windows <-
                traverse
                    (fmap (Text.takeWhile (/= '\n')) . searched [] "zebra")
                    [ everyDay
                    , Bounds (Just (day' "2026-12-01")) Nothing
                    , Bounds Nothing (Just (day' "2026-12-02"))
                    , between "2026-12-01" "2026-12-02"
                    ]
            windows
                `shouldBe` [ "window: every day"
                           , "window: from 2026-12-01T00:00:00Z"
                           , "window: before 2026-12-02T00:00:00Z"
                           , "window: from 2026-12-01T00:00:00Z, before 2026-12-02T00:00:00Z"
                           ]

    describe "a launch title" $ do
        it
            "finds the first run the user started in its session, not a later one nor the fleet run"
            $ do
                found <-
                    searched
                        [ launching "fleet" "2026-12-01" "Peel the kiwi"
                        , ownRun "first" (zebra :| [])
                        , ownRun "later" (zebra :| [])
                        ]
                        "kiwi"
                        everyDay
                rowIds found `shouldBe` ["first"]

        it "is the newest launch's when two name one run" $ do
            rows <-
                zebraRows
                    [ launching "a" "2026-12-03" "The newer title"
                    , launching "z" "2026-12-02" "The older title"
                    , ownRun "launched" (zebra :| [])
                    ]
            map (!! 6) rows `shouldBe` ["The newer title"]

    it "finds the fleet run by its lead's name" $ do
        found <-
            searched
                [launching "fleet" "2026-12-01" "A title", onlyOn "2026-12-01"]
                "captain"
                everyDay
        rowIds found `shouldBe` ["fleet"]

    describe "puts the right run first"
        $ for_
            [ ("a goal its child repeats", "oauth token refresh", "token")
            , ("the child by its own note", "keychain prompt", "token-child")
            , ("a line that was voided elsewhere", "flaky listener port", "listener")
            , ("the fleet run by its lead, whom a note names", "captain", "fleet")
            , ("words of a goal", "csv export excel encoding", "csv")
            , ("another form of the words", "webhook retries", "webhook")
            , ("a verb for its noun", "renaming customer columns", "columns")
            , ("a PR by its number", "review pull 412", "review")
            , ("a word near a common one", "news banner", "news")
            , ("a user's later instruction", "dark mode contrast", "dark")
            , ("words spread over a run's texts", "invoice rounding cents", "invoice")
            ]
        $ \(what, words', run) ->
            it (what <> ": " <> Text.unpack words') $ do
                found <- searched pastRuns words' everyDay
                take 1 (rowIds found) `shouldBe` [run]

    it "puts the run with the rare word first when the other word is in most texts" $ do
        found <- searched mostlyBuilds "build keystore" everyDay
        (take 1 (rowIds found), length (rowIds found)) `shouldBe` (["signing"], 4)

    -- Not the order we want: "gradle" should lead. bm25 lets a short text that
    -- repeats one word beat the only text with the rarer one, as "build" is in
    -- too few texts here to lose its weight.
    it
        "known limit: a short text that repeats a word beats the only one with a rarer word"
        $ do
            found <- searched pastRuns "build gradle" everyDay
            take 2 (rowIds found) `shouldBe` ["release", "gradle"]

    it "skips and counts a run it cannot read, and lists the rest" $ do
        found <-
            searchedWith
                [("newer", "no_such_type"), ("broken", "note")]
                (map zebraOf ["newer", "broken", "fine"])
                "zebra"
                everyDay
        (rowIds found, last (Text.lines found))
            `shouldBe` (["fine"], "skipped 2 runs this state cannot read")

    it "lists the 20 best runs and counts the rest" $ do
        found <-
            searched
                [zebraOf ("r" <> tshow n) | n <- [1 .. 23 :: Int]]
                "zebra"
                everyDay
        (length (rowsOf found), last (Text.lines found))
            `shouldBe` (20, "and 3 more: use rarer words or narrow --since")

    describe "a search with no hit" $ do
        it "says to try other words when it has no window, and gives the ready query" $
            searched [] "zebra" everyDay
                >>= ( `shouldBe`
                        "window: every day\nno run holds any of these words: try other words\n"
                            <> readyLine
                    )

        it "says to drop the window it has" $
            searched [] "zebra" (between "2026-12-01" "2026-12-02")
                >>= ( `shouldBe`
                        "window: from 2026-12-01T00:00:00Z, before 2026-12-02T00:00:00Z\n\
                        \no run in this window holds any of these words: drop --since and --until to search every day\n"
                            <> readyLine
                    )

        it "gives a query that finds the word in a text the search does not rank" $ do
            let logs =
                    [ logOn
                        "r1"
                        user
                        Nothing
                        (onDay (OfEngine (Overridden (StateName "plan") "a Zebra by hand") :| []))
                    ]
            (found, rows) <- withSystemTempDirectory "state-search" $ \dir -> do
                atStore dir (writeLogs logs)
                found <- atStore dir (Log.search (queryOf "zebra" everyDay))
                (found,) <$> atStore dir (Log.sql readySql)
            rowIds found `shouldBe` []
            found `shouldSatisfy` Text.isInfixOf readySql
            fmap (drop 1 . cellsOf) rows
                `shouldBe` Right [["r1", "2026-12-01T00:00:00.000Z", "overridden", "a Zebra by hand"]]
  where
    everyDay = Bounds Nothing Nothing
    between from to = Bounds (Just (day' from)) (Just (day' to))
    day' = spelled "a day" parseSince
    idsIn window logs = rowIds <$> searched logs "zebra" window
    rowIds found = [name | name : _ <- rowsOf found]
    -- The hits alone: no other line has a tab.
    rowsOf = filter ((> 1) . length) . cellsOf
    zebraRows logs = rowsOf <$> searched logs "zebra" everyDay
    searched = searchedWith []
    -- What the search prints, over a store with these logs, then a third line of
    -- each named run, of this type, whose payload holds nothing.
    searchedWith strays logs words' window =
        withSystemTempDirectory "state-search" $ \dir -> do
            atStore dir (writeLogs logs)
            for_ strays $ \stray -> raw (dir </> "state") $ \conn ->
                SQLite.execute
                    conn
                    "INSERT INTO events (run_id, seq, schema_version, type, time, data) \
                    \VALUES (?, 3, 1, ?, '2026-12-01T00:00:00.000Z', '{}')"
                    (stray :: (Text, Text))
            atStore dir (Log.search (queryOf words' window))
    queryOf words' window =
        Query
            { words' = spelled "a search" searchWords words'
            , window
            , chief = "captain"
            }
    -- A run of a user's engineer, unless told, whose start is on the first line's day.
    logOn = logWith (Leads Engineer)
    logWith flow name principal repo lines'@((day, _) :| _) =
        NonEmpty.zipWith
            (\n (on, event) -> Envelope Cli n (day' on) (runId name) Nothing Nothing event)
            (1 :| [2 ..])
            ((day, OfEngine (Started (begin flow principal repo))) `NonEmpty.cons` lines')
    begin flow principal repo =
        Start
            flow
            "notes"
            principal
            (Set.fromList [AskUser, Hooks])
            (absolutePath "/work")
            repo
            Nothing
    onDay = fmap ("2026-12-01",)
    onlyOn day = logOn day user Nothing ((day, zebra) :| [])
    zebraOf name = logOn name user Nothing (onDay (zebra :| []))
    user = ByUser OwnPr
    byRole parent = ByRole (Parent (runId parent) Direct) OwnPr ChildConfirms
    session = SessionId "s1"
    ownRun name events =
        inSession session <$> logOn name user Nothing (onDay events)
    otherSession = SessionId "s2"
    given = OfEngine . Titled . oneLine
    launching = launchingIn session
    launchingIn launched name day title =
        logWith (Leads Fleet) name user Nothing . pure . (day,) . OfEngine . Launched $
            AgentLaunch
                (Repo "o" "r")
                (absolutePath "/launched")
                (Branch "work")
                (titled title)
                launched
    -- What the ranked searches look through. A word that names a run stands in
    -- under half of the texts, else bm25 gives it no weight.
    pastRuns =
        [ logOn "token" user Nothing $
            ("2026-12-01", goal tokenGoal)
                :| [ ("2026-12-02", noted "Split the work in two slices, the client first.")
                   , ("2026-12-09", noted "Both slices are merged and the build is green.")
                   ]
        , logOn "token-child" (byRole "token") Nothing $
            ("2026-12-03", goal tokenGoal)
                :| [("2026-12-04", noted "The keychain shows a prompt when the login is locked.")]
        , engineerRun
            "listener"
            "Find out why the listener spec fails one time in ten in CI"
            "It is flaky because two specs bind the same port. Each now asks the system for a free one, and a hundred runs in a row stay green."
        , logOn "mislogged" user Nothing . onDay $
            goal "Print the size of each package after a release"
                :| [ noted "flaky listener port"
                   , OfEngine (Voided 3 "a note of another run")
                   , noted "The sizes go in the release notes."
                   ]
        , logWith (Leads Fleet) "fleet" user Nothing . onDay $
            noted "Three tasks run tonight."
                :| [noted "The second one waits for an answer."]
        , engineerRun
            "gradle"
            "Make the Android job faster"
            "Gradle downloads its wrapper on every run, as nothing keeps its folder between two jobs."
        , engineerRun
            "release"
            "Fix the release build"
            "The build is green. Build it again after the next merge."
        , engineerRun
            "csv"
            "Export the orders as CSV that Excel opens with the right encoding"
            "Excel needs a byte order mark, else it reads the file as Latin-1."
        , engineerRun
            "orders"
            "Show the orders of the last month on one page"
            "The export button stays where it is."
        , engineerRun
            "webhook"
            "Retry a payment webhook that timed out"
            "Each retry waits twice as long as the one before, five at most."
        , engineerRun
            "columns"
            "Rename the customer column that holds the tax number"
            "Old code still reads the old name, so both stay for one deploy."
        , engineerRun
            "customer"
            "Let a customer change the address of an order"
            "The new address counts for orders that are not sent yet."
        , logWith
            (Reviews PrReview (ReviewsPr (Url "https://github.com/o/r/pull/412")))
            "review"
            user
            Nothing
            (onDay (noted "One finding: a lock is held over a network call." :| []))
        , logWith
            (Reviews PrReview (ReviewsPr (Url "https://github.com/o/r/pull/398")))
            "other-review"
            user
            Nothing
            (onDay (noted "No findings. The review took one round." :| []))
        , engineerRun
            "news"
            "Show a banner on the news page while the feed is down"
            "The banner goes away by itself when the feed is back."
        , engineerRun
            "onboarding"
            "Add a new welcome page for new users"
            "The new page asks for a name and a new password."
        , logOn "dark" user Nothing . onDay $
            goal "Let the user pick a theme"
                :| [ ruleTold
                        "The contrast of the buttons is too low in dark mode, fix that too"
                   , noted "The theme is kept per device."
                   ]
        , engineerRun
            "invoice"
            "The total of an invoice differs from the sum of its lines"
            "The rounding is done per line and the cents add up. Round once, at the end."
        , engineerRun
            "backup"
            "Test that a backup can be restored"
            "The captain asked for it. The test restores last night's copy into an empty database."
        ]
    -- "build" stands in 12 of the 18 texts, a run's flow being one, and in none of
    -- the run to find, whose one text with the rare word is long.
    mostlyBuilds =
        [ logOn "signing" user Nothing . onDay $
            goal "Sign the Android app with the key of the new account"
                :| [ noted
                        "The keystore came from the old account, so the store refused the upload. The new one is in place and the next version goes out with it on Monday."
                   ]
        , buildRun
            "nightly"
            "Build the nightly build"
            ["Build is red.", "Build the build again.", "Build is green."]
        , buildRun
            "cache"
            "Cache the build"
            ["Build, then build again.", "The build is fast.", "Build done."]
        , buildRun
            "docs"
            "Build the docs"
            ["Docs build.", "Build twice, one build each.", "The build is merged."]
        ]
    buildRun name aim said = logOn name user Nothing (onDay (goal aim :| map noted said))
    tokenGoal =
        "Refresh the OAuth token before it expires, so a long build is not logged out"
    engineerRun name aim said = logOn name user Nothing (onDay (goal aim :| [noted said]))
    zebra = noted "zebra"
    goal = goalTold
    stopped = OfEngine (Stopped (Stop (Gave Blocked) "out of options"))
    draft = DraftPr (Url "https://github.com/o/r/pull/1") (Branch "main") (Branch "work")
    readyLine = "or search every stored text: state sql \"" <> readySql <> "\"\n"

readySql :: Text
readySql =
    "SELECT e.run_id, e.time, e.type, substr(j.atom, max(1, max(0, \
    \instr(lower(j.atom), lower('zebra'))) - 40), 120) AS text \
    \FROM events e, json_tree(e.data) j \
    \WHERE j.type = 'text' AND (instr(lower(j.atom), lower('zebra')) > 0) \
    \ORDER BY e.position DESC LIMIT 20"
