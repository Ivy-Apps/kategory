module App.SummarySpec (spec) where

import App.RunPart (Part (..))
import App.Summary
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Event (AgentLaunch (..), EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (Link (..), Parent (..), Principal (..))
import Engine.Run.Stored.Span (
    SpanEnding (..),
    SpanOrigin (Fresh),
    TokenWord (ReadyWord),
    Told (Told),
    unreported,
 )
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Kind (Design),
    ProofSource (..),
    QuestionEvent (..),
 )
import Facts.Workgraph.Api (TaskState (..), WorkgraphEvent (..))
import Hedgehog (Gen, annotate, assert, cover, forAll)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Api (Bytes (..), pageLimit)
import Run.Event
import Run.Testlib.EventGen (
    answeredHere,
    asksText,
    genEvent,
    goalTold,
    provenBy,
    userAnswered,
    userSaid,
 )
import Run.Testlib.LogLines (filed, logOf, noted, registered, start, started)
import Run.Testlib.SpanLines (agentBegan)
import Shared.Layout (sectionText)
import Shared.Show (utf8Bytes)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Id (SessionId (..), SpanId (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PlanCall (..),
    Repo (..),
    Shape (..),
    Url (..),
 )
import Shared.Stored.Words (tshow)
import Shared.Testlib.Spelled (absolutePath, oneLine, run, runId, titled, uri)
import Shared.Testlib.TaskFixtures (refTo)
import Test.Hspec (
    Spec,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldNotContain,
 )
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "App.Summary" $ do
    describe "summary" $ do
        it "fits one page, whatever the log holds" . hedgehog $ do
            events <-
                forAll (Gen.choice [Gen.list (Range.constant 1 40) genHeavy, genEveryListFull])
            let shown = summary (logOf (started :| events))
            annotate (Text.unpack shown)
            cover 20 "a list that says how many more" (" more: " `Text.isInfixOf` shown)
            cover 20 "every list full" (Text.count " more: " shown == 4)
            assert (utf8Bytes shown <= pageLimit.count)

        it "shows a run's status, dates, title, links, goal, decisions, notes and files" $
            summaryOf
                [ OfEngine (Titled (oneLine "One page"))
                , goalTold "Add a summary\nof any run"
                , asked "Which base?"
                , OfQuestion (Forwarded question TheUser)
                , userAnswered question (Chose "the epic")
                , noted "Escape before you cut"
                , filed "/work/plan.md"
                , registered (Artifact.Url Artifact.Doc (uri "https://example.com/doc"))
                ]
                `shouldBe` [ "run r7f2  engineer  active"
                           , "started 2025-11-21T00:00:00.000Z, last line 2025-11-21T00:00:08.000Z"
                           , "title: One page"
                           , "links:"
                           , "  https://example.com/doc"
                           , "goal (state show r7f2:2): Add a summary of any run"
                           , "decisions (1): state show r7f2 decisions"
                           , "  r7f2:1 Which base? -> the epic"
                           , "notes (1): state show r7f2 notes"
                           , "  topic: Escape before you cut"
                           , "files (1): state show r7f2 files"
                           , "  plan.md"
                           , "events (9): state show r7f2 events"
                           ]

        it "shows a run whose log no longer replays, its status unknown" $ do
            let shown =
                    summaryOf
                        [OfEngine (Overridden (StateName "no such step") "by hand"), noted "kept"]
            take 1 shown `shouldBe` ["run r7f2  engineer  unknown"]
            shown `shouldContain` ["  topic: kept"]

        it "leaves out an answer the user did not give" $
            for_ notTheUsers $ \answer ->
                filter ("decisions" `Text.isPrefixOf`) (summaryOf [asked "Which base?", answer])
                    `shouldBe` []

        it "leaves out a voided line" $
            summaryOf [noted "wrong", noted "kept", OfEngine (Voided 1 "a slip")]
                `shouldNotContain` ["  topic: wrong"]

        it "keeps the newest rows of a long list and says how many more there are" $ do
            let shown =
                    summaryOf [noted (tshow n <> Text.replicate 200 "x") | n <- [1 .. 100 :: Int]]
                rows = filter ("  topic: " `Text.isPrefixOf`) shown
            take 1 (reverse rows) `shouldBe` ["  topic: 100" <> Text.replicate 200 "x"]
            shown
                `shouldContain` ["  " <> tshow (100 - length rows) <> " more: state show r7f2 notes"]

        it "drops a link too long for the page and never cuts it" $
            summaryOf
                [ moved (InCi (Url "https://github.com/o/r/pull/9"))
                , moved (InCi (Url (Text.replicate 6_000 "u")))
                ]
                `shouldContain` [ "links:"
                                , "  https://github.com/o/r/pull/9"
                                , "  1 more: state show r7f2 events"
                                ]

        it "escapes a control character of a title" $
            summaryOf [OfEngine (Titled (oneLine "red \ESC[31m"))]
                `shouldContain` ["title: red \\x1b[31m"]

        it "names the parent of a child run, whose answers it leaves out" $ do
            let child = start {principal = ByRole (Parent (runId "p4r3") Direct) OwnPr ChildConfirms}
            Text.lines (summary (logOf (OfEngine (Started child) :| [])))
                `shouldContain` [ "parent: p4r3, whose answers are not among the decisions here: state show p4r3"
                                ]

    describe "partSections" $ do
        it
            "prints a whole note: its backslashes, tabs and lines stay, no other control character does"
            $ partOf Notes [noted "a \\n b\tc\n\n  d\ESC[31m\r\x9b"]
                `shouldBe` "topic:\n  a \\n b\tc\n\n    d\\x1b[31m\\x0d\\xc2\\x9b\n"

        it "prints each of the user's answers whole, with the words chief relayed" $
            partOf
                Decisions
                ( [asked "Which base?", userSaid question (Chose "the epic") "my\nwords"]
                    <> notTheUsers
                )
                `shouldBe` "r7f2:1 Which base? ->\n  the epic\n  my\n  words\n"

        it "lists a file once, by its newest line, with the command that loads it" $
            partOf
                Files
                [filed "/work/plan.md", filed "/work/other.md", filed "/work/plan.md"]
                `shouldBe` "files:\n\
                           \/work/other.md (report): state show r7f2:2\n\
                           \/work/plan.md (report): state show r7f2:3\n"

        it "lists an agent the run launched, with the command that loads it" $
            partOf Agents [launched]
                `shouldBe` "agents:\nlaunched A title in o/r: state show r7f2:1\n"

        it "says how each subagent ended, or that it has not" $
            partOf
                Agents
                [ spawned "researcher"
                , spawned "builder"
                , spawned "fixer"
                , ended 2 (WithHandback (Told ReadyWord) "READY it")
                , ended 3 (NoHandback Nothing)
                ]
                `shouldBe` "agents:\n\
                           \researcher, not ended: state show r7f2:1\n\
                           \builder, handed back READY: state show r7f2:2\n\
                           \fixer, ended with no hand-back: state show r7f2:3\n"

        it "lists every line, a voided one marked, with its links" $
            partOf
                Events
                [ noted "wrong"
                , OfEngine (Voided 1 "a slip")
                , moved (InCi (Url "https://github.com/o/r/pull/9"))
                ]
                `shouldBe` "events, one in full: state show r7f2:<number>\n\
                           \0 2025-11-21T00:00:00.000Z started\n\
                           \1 2025-11-21T00:00:01.000Z note (void)\n\
                           \2 2025-11-21T00:00:02.000Z voided (void)\n\
                           \3 2025-11-21T00:00:03.000Z task https://github.com/o/r/pull/9\n"

        it "says so when a run has nothing of a part" $
            partOf Notes [] `shouldBe` "no notes\n"
  where
    summaryOf events = Text.lines (summary (logOf (started :| events)))
    partOf part events = foldMap sectionText (partSections part (logOf (started :| events)))
    notTheUsers =
        [ answeredHere question (Chose "a parent's") (ParentRun (runId "p4r3"))
        , OfQuestion $
            Answered
                question
                (Chose "chief's")
                TheUser
                (provenBy "a quote" (InstructedLine 3))
        ]
    asked text = asksText text question Design Itself
    spawned role = agentBegan Fresh (AgentRole role) "Work."
    ended n ending = OfEngine (SpanEnded (SpanId n) ending unreported Nothing)
    launched =
        OfEngine . Launched $
            AgentLaunch
                (Repo "o" "r")
                (absolutePath "/launched")
                (Branch "work")
                (titled "A title")
                (SessionId "s1")

question :: QId
question = QId run 1

moved :: TaskState -> Event
moved = OfWorkgraph . TaskMoved (refTo "t1")

-- | Any event, or one that holds a text up to well over a page, of characters that print long.
genHeavy :: Gen Event
genHeavy =
    Gen.frequency
        [ (2, genEvent)
        , (2, noted <$> heavy)
        , (1, goalTold <$> heavy)
        , (1, OfEngine . Titled . oneLine <$> heavy)
        , (1, moved . InCi . Url <$> heavy)
        , (1, (\text -> asksText text question Design Itself) <$> heavy)
        , (2, userAnswered question . Other <$> heavy)
        , (1, filed . ("/work/" <>) . Text.unpack <$> heavy)
        ]
  where
    heavy = genLong 1 9_000

-- | More long rows of each list the summary holds than it has room for, under a long title and goal.
genEveryListFull :: Gen [Event]
genEveryListFull = do
    title <- genLong 300 600
    goal <- genLong 3_000 4_000
    rows <- traverse rowOfEach [1 .. 30]
    pure (OfEngine (Titled (oneLine title)) : goalTold goal : concat rows)
  where
    rowOfEach n = do
        let qid = QId run n
            numbered = (tshow n <>)
        text <- genLong 500 800
        url <- Text.replicate <$> Gen.int (Range.constant 100 300) <*> pure "u"
        pure
            [ asksText text qid Design Itself
            , userAnswered qid (Other text)
            , noted text
            , filed ("/work/" <> Text.unpack (numbered text))
            , moved (InCi (Url (numbered url)))
            ]

-- | One character, or word, this many times: some print longer than they are.
genLong :: Int -> Int -> Gen Text
genLong from to =
    Text.replicate
        <$> Gen.int (Range.constant from to)
        <*> Gen.element ["x", "\ESC", "\x9b", "\\", "\128512", "word "]
