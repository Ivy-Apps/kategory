-- | How @show@, @resume@ and a child review tell an answer chief relayed.
module App.Show.RelayedAnswerSpec (spec) where

import App.Resume qualified as Resume
import App.Show (showRun)
import App.Testlib.World (sectionOf)
import Data.Char (isControl)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Facts.Notes.Api (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (..),
 )
import Facts.Questions.Api (QuestionEvent (..), replyWords)
import Facts.Questions.Data.Stored.Asking (Asker (..))
import Facts.Questions.Data.Stored.Decider (Decider (..), ProofSource (..))
import Facts.Questions.Data.Stored.Question (Above (..), Kind (..))
import Facts.Questions.Testlib.QuestionGen (yesOn)
import Facts.Review.Testlib.Fixtures qualified as Review
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Api (sectionText)
import Run.Event
import Run.Table (Steps)
import Run.Testlib.EventGen (answeredHere, asksWhich, provenBy, ruleAbout)
import Run.Testlib.LogLines (fuelSet, logOf, start)
import Run.Testlib.RunGen (childLead, g, happyPath, loadSteps, runUnder)
import Shared.Stored.Artifact (sha256Of)
import Shared.Stored.Fuel (Fuel (Balanced))
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (Repo (..), Sha (..))
import Shared.Stored.Words (breaksLine)
import Shared.Testlib.Spelled (absolutePath, run, runId, verbatim)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "an answer chief relayed" $ do
    steps <- runIO loadSteps
    let answered = itemsUnder "answered:" . shown steps
        answeredIn = answered . userRun

    it "names who decided it, and an answer of the run's own session no one" $
        map
            ( answeredIn
                . (forwarded Itself <>)
                . pure
                . OfQuestion
                . Answered asked b TheUser
            )
            [ InAgentSession
            , said "K52 B"
            , proven (InstructedLine 3)
            , proven
                ( RepoFile
                    (Repo "acme" "app")
                    (Sha "0123456789abcdef0123456789abcdef01234567")
                    (Review.path "docs/x.md")
                    (Review.line 12)
                )
            , proven
                (PermittedPlan 3 (PlanFile (absolutePath "/w/plan.md") (sha256Of "the plan")))
            ]
            `shouldBe` [ ["r7f2:1 Design: Which? - B"]
                       , ["r7f2:1 Design: Which? - \"B\" (the user, through chief: \"K52 B\")"]
                       ,
                           [ "r7f2:1 Design: Which? - \"B\" (chief, on its own: \"no new verb\", instructed f1:3)"
                           ]
                       ,
                           [ "r7f2:1 Design: Which? - \"B\" (chief, on its own: \"no new verb\", acme/app@0123456 docs/x.md:12)"
                           ]
                       ,
                           [ "r7f2:1 Design: Which? - \"B\" (chief, on its own: \"no new verb\", instructed f1:3)"
                           ]
                       ]

    it "names who decided it in a child run too, where it came from the parent run" $
        answered
            ( Logged
                childLead
                [ asks Itself
                , OfQuestion (Forwarded asked parent)
                , OfQuestion (Answered asked b parent (said "K52 B"))
                ]
            )
            `shouldBe` ["r7f2:1 Design: Which? - \"B\" (the user, through chief: \"K52 B\")"]

    it "keeps what a reply that is no option asks of the run" $
        answeredIn
            [ asksOf Pick Itself
            , OfQuestion (Forwarded asked TheUser)
            , OfQuestion (Answered asked (Other "drop it") TheUser (said "K52 drop it"))
            ]
            `shouldBe` [ "r7f2:1 Pick: Which? - \"drop it\" (none of the options: it may be a new request - re-plan for it, or take it up as one) (the user, through chief: \"K52 drop it\")"
                       ]

    describe "that replaced chief's own" $ do
        it "says so when the text differs, and nothing when it is the same" $
            map
                (drop 1 . answeredIn . (`replacedBy` Itself))
                [b, a]
                `shouldBe` [ ["  replaced: chief had answered \"A\". Check what you did with it"]
                           , []
                           ]

        it "names the child run that asked the question, to tell it, and no other asker" $
            map
                (drop 1 . answeredIn)
                [ replacedOn ofChild 4 b (ChildRun child)
                , -- The run's own, about the child's stop: the child never asked it.
                  replacedBy b (ChildRun child)
                , replacedBy b (Subagent (AgentRole "implementer"))
                ]
                `shouldBe` [
                               [ "  replaced: chief had answered \"A\". Check what you did with it and tell run c1"
                               ]
                           , ["  replaced: chief had answered \"A\". Check what you did with it"]
                           , ["  replaced: chief had answered \"A\". Check what you did with it"]
                           ]

    describe "the user's words logged beside" $ do
        it "stand under the answer they are newer than" $
            answeredIn (forwarded Itself <> [answeredHere asked a TheUser, beside])
                `shouldBe` [ "r7f2:1 Design: Which? - A"
                           , "  the user also said, through chief: \"B\" (\"K52 B\")"
                           ]

        it "are left out once a newer answer settled them" $
            answeredIn
                ( forwarded Itself
                    <> [ answeredHere asked a TheUser
                       , beside
                       , OfEngine (Voided 4 "the user came back")
                       , answeredHere asked b TheUser
                       ]
                )
                `shouldBe` ["r7f2:1 Design: Which? - B"]

        it "stand under the run's own ruling" $
            itemsUnder "rulings:" (shown steps (userRun ruledThenSaid))
                `shouldBe` [ "Ruling r7f2:1 Pick: yes - why - cost"
                           , "  the user also said, through chief: \"B\" (\"K52 B\")"
                           ]

        it "print with the question when it holds no answer" $
            answeredIn unanswered
                `shouldBe` ["r7f2:1 Design: Which? - the user said, through chief: \"B\" (\"K52 B\")"]

    it
        "names, in resume's instructions, the question the user's words are about, and the reply"
        $ itemsUnder
            "instructions (2, newest first):"
            ( resumed . userRun $
                forwarded Itself
                    <> [ answeredHere asked a TheUser
                       , besideWith b "K52 B, N7 3"
                       , OfNote
                            ( Instructed
                                (Instruction RuleInstruction (verbatim "no new verb") Nothing)
                                Nothing
                            )
                       ]
            )
            `shouldBe` [ "6 rule \"no new verb\""
                       , "5 rule \"K52 B, N7 3\" (the reply to r7f2:1: \"B\")"
                       ]

    it "reads the same in resume as in show"
        $ for_
            [ forwarded Itself <> [OfQuestion (Answered asked b TheUser (said "K52 B"))]
            , replacedOn ofChild 4 b (ChildRun child)
            , forwarded Itself <> [answeredHere asked a TheUser, beside]
            , ruledThenSaid
            , unanswered
            ]
        $ \events -> do
            let logged = userRun events
                text = shown steps logged
            itemsUnder "decisions (1, oldest first):" (resumed logged)
                `shouldBe` itemsUnder "rulings:" text <> itemsUnder "answered:" text

    it "gives a child review the user's later words, never what was replaced" $ do
        let planned events = userRun (take 12 happyPath <> events)
            decisions = itemsUnder "decisions (1, oldest first):" . Text.unlines . scope
        map
            (decisions . planned)
            [ forwarded Itself <> [answeredHere asked a TheUser, beside]
            , replacedAt (12 + 4) b Itself
            ]
            `shouldBe` [
                           [ "r7f2:1 Design: Which? - A"
                           , "  the user also said, through chief: \"B\" (\"K52 B\")"
                           ]
                       , ["r7f2:1 Design: Which? - \"B\" (the user, through chief: \"K52 B\")"]
                       ]

    it "keeps_any_words_reply_and_quote_on_their_own_line" . hedgehog $ do
        [old, reply, words', quoteWords] <-
            forAll (Gen.list (Range.singleton 4) genWords)
        cover 30 "a line break" (Text.any breaksLine words')
        cover 10 "an escape" (Text.any (== '\ESC') words')
        let
            -- A quote is one line by its type.
            quote = Text.filter (not . breaksLine) quoteWords
            views o r w q =
                [ view (userRun events)
                | view <- [shown steps, resumed]
                , events <-
                    [ forwarded Itself
                        <> [OfQuestion (Answered asked (Chose o) TheUser (provenBy q (InstructedLine 3)))]
                    , forwarded Itself
                        <> [ OfQuestion (Answered asked (Chose o) TheUser (provenBy q (InstructedLine 3)))
                           , OfEngine (Voided 4 "the user answered it")
                           , OfQuestion (Answered asked (Chose r) TheUser (said w))
                           ]
                    , forwarded Itself <> [answeredHere asked a TheUser, besideWith (Chose r) w]
                    ]
                ]
            hostile = views ("x" <> old) ("y" <> reply) words' quote
        map linesOf hostile === map linesOf (views "x" "y" "w" "q")
        assert . not . any (Text.any (\c -> isControl c && c /= '\n')) $ hostile
  where
    a = Chose "A"
    b = Chose "B"
    parent = ParentRun (runId "p1")
    child = runId "c1"
    ofChild = QId child 7
    replacedBy = replacedAt 4
    replacedAt = replacedOn asked
    replacedOn qid n reply from =
        [ asksWhich qid Design from
        , OfQuestion (Forwarded qid TheUser)
        , OfQuestion (Answered qid a TheUser (proven (InstructedLine 3)))
        , OfEngine (Voided n "the user answered it")
        , OfQuestion (Answered qid reply TheUser (said ("K52 " <> replyWords reply)))
        ]
    beside = besideWith b "K52 B"
    ruledThenSaid =
        [ asksOf Pick Itself
        , OfQuestion (RuledOn asked (yesOn Nothing))
        , beside
        ]
    -- Chief's answer undone by hand, after the user's words came beside it.
    unanswered =
        forwarded Itself
            <> [ OfQuestion (Answered asked a TheUser (proven (InstructedLine 3)))
               , beside
               , OfEngine (Voided 4 "undone")
               ]
    -- Every break a reader honours starts a line.
    linesOf = length . Text.split breaksLine

-- | How a run started and what it logged after its fuel.
data Logged = Logged Start [Event]

userRun :: [Event] -> Logged
userRun = Logged start

eventsOf :: Logged -> [Event]
eventsOf (Logged _ events) = fuelSet Balanced : events

logOfRun :: Logged -> NonEmpty Envelope
logOfRun logged@(Logged from _) = logOf (OfEngine (Started from) :| eventsOf logged)

shown :: Steps -> Logged -> Text
shown steps logged@(Logged from _) =
    showRun steps g (runUnder from (eventsOf logged)) (logOfRun logged)

resumed :: Logged -> Text
resumed logged@(Logged from _) =
    foldMap sectionText . Resume.packetSections $
        Resume.Input
            { state = runUnder from (eventsOf logged)
            , logged = logOfRun logged
            , notesDirs = Map.empty
            , bodies = Map.empty
            , logBytes = 0
            }

scope :: Logged -> [Text]
scope logged@(Logged from _) =
    Resume.plannedScope (runUnder from (eventsOf logged)) (logOfRun logged)

-- | The items a view lists under this title, their indent dropped.
itemsUnder :: Text -> Text -> [Text]
itemsUnder title =
    map (Text.drop 2) . drop 1 . sectionOf title . Text.lines

asked :: QId
asked = QId run 1

asks :: Asker -> Event
asks = asksOf Design

asksOf :: Kind -> Asker -> Event
asksOf = asksWhich asked

-- | The question asked and sent up to the user: the next line is at seq 4.
forwarded :: Asker -> [Event]
forwarded from = [asks from, OfQuestion (Forwarded asked TheUser)]

said :: Text -> Decider
said = UserSaid . verbatim

proven :: ProofSource -> Decider
proven = provenBy "no new verb"

-- | The user's words logged beside the answer, as this reply.
besideWith :: Reply -> Text -> Event
besideWith reply words' = OfNote (Instructed (ruleAbout asked reply words') Nothing)

-- | Words of the user's: some break the line, fake one or hold an escape.
genWords :: Gen Text
genWords =
    ("w" <>)
        . Text.concat
        <$> Gen.list
            (Range.constant 0 6)
            ( Gen.element
                [ "\n"
                , "\r"
                , "\x85"
                , "\x2028"
                , "\x2029"
                , "\ESC[2K"
                , "\x9b"
                , "\""
                , "\\"
                , "answered:"
                , " é"
                ]
            )
