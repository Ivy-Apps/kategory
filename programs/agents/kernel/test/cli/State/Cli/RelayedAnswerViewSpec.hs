-- | How @show@, @resume@ and a child review tell an answer chief relayed.
module State.Cli.RelayedAnswerViewSpec (spec) where

import Data.Char (isControl)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.Fuel (Fuel (Balanced))
import State.Cli.Resume qualified as Resume
import State.Cli.View (showRun)
import State.Review.Fixtures qualified as Review
import State.Review.Verification (Quote (..))
import State.Run.Ask (
    Above (..),
    Kind (..),
    Proposal (..),
    QId (..),
    Question (..),
    Weight (Routine),
    replyWords,
 )
import State.Run.Event
import State.Run.EventGen (
    answeredHere,
    fuelSet,
    logOf,
    oneLine,
    run,
    runId,
    start,
    titled,
    verbatim,
 )
import State.Run.RunGen (childLead, g, happyPath, loadSteps, runUnder)
import State.Step.Artifact (breaksLine)
import State.Table (Steps)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "an answer chief relayed" $ do
    steps <- runIO loadSteps
    let answered = itemsUnder "answered:" . shown steps

    it "names who decided it, and an answer of the run's own session no one" $
        map
            ( \decider -> answered (userRun (forwarded Itself <> [Answered asked b TheUser decider]))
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
            ]
            `shouldBe` [ ["r7f2:1 Design: Which? - B"]
                       , ["r7f2:1 Design: Which? - \"B\" (the user, through chief: \"K52 B\")"]
                       ,
                           [ "r7f2:1 Design: Which? - \"B\" (chief, on its own: \"no new verb\", instructed f1:3)"
                           ]
                       ,
                           [ "r7f2:1 Design: Which? - \"B\" (chief, on its own: \"no new verb\", acme/app@0123456 docs/x.md:12)"
                           ]
                       ]

    it "names who decided it in a child run too, where it came from the parent run" $
        answered
            ( Logged
                childLead
                [asks Itself, Forwarded asked parent, Answered asked b parent (said "K52 B")]
            )
            `shouldBe` ["r7f2:1 Design: Which? - \"B\" (the user, through chief: \"K52 B\")"]

    it "keeps what a reply that is no option asks of the run" $
        answered
            ( userRun
                [ asksOf Pick Itself
                , Forwarded asked TheUser
                , Answered asked (Other "drop it") TheUser (said "K52 drop it")
                ]
            )
            `shouldBe` [ "r7f2:1 Pick: Which? - \"drop it\" (none of the options: it may be a new request - re-plan for it, or take it up as one) (the user, through chief: \"K52 drop it\")"
                       ]

    describe "that replaced chief's own" $ do
        it "says so when the text differs, and nothing when it is the same" $
            map
                (\reply -> drop 1 (answered (userRun (replacedBy reply Itself))))
                [b, a]
                `shouldBe` [ ["  replaced: chief had answered \"A\". Check what you did with it"]
                           , []
                           ]

        it "names the child run that put the question, to tell it" $
            drop 1 (answered (userRun (replacedBy b (ChildRun (runId "c1")))))
                `shouldBe` [ "  replaced: chief had answered \"A\". Check what you did with it and tell run c1"
                           ]

    describe "the user's words logged beside" $ do
        it "stand under the answer they are newer than" $
            answered (userRun (forwarded Itself <> [answeredHere asked a TheUser, beside]))
                `shouldBe` [ "r7f2:1 Design: Which? - A"
                           , "  the user also said, through chief: \"B\" (\"K52 B\")"
                           ]

        it "are left out once a newer answer settled them" $
            answered
                ( userRun
                    ( forwarded Itself
                        <> [ answeredHere asked a TheUser
                           , beside
                           , Voided 4 "the user came back"
                           , answeredHere asked b TheUser
                           ]
                    )
                )
                `shouldBe` ["r7f2:1 Design: Which? - B"]

        it "stand under the run's own ruling" $
            itemsUnder "rulings:" (shown steps (userRun ruledThenSaid))
                `shouldBe` [ "Ruling r7f2:1 Pick: yes - why - cost"
                           , "  the user also said, through chief: \"B\" (\"K52 B\")"
                           ]

        it "print with the question when it holds no answer" $
            answered (userRun unanswered)
                `shouldBe` ["r7f2:1 Design: Which? - the user said, through chief: \"B\" (\"K52 B\")"]

    it "reads the same in resume as in show"
        $ for_
            [ forwarded Itself <> [Answered asked b TheUser (said "K52 B")]
            , replacedBy b (ChildRun (runId "c1"))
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
                        <> [Answered asked (Chose o) TheUser (provenBy q (InstructedLine 3))]
                    , forwarded Itself
                        <> [ Answered asked (Chose o) TheUser (provenBy q (InstructedLine 3))
                           , Voided 4 "the user answered it"
                           , Answered asked (Chose r) TheUser (said w)
                           ]
                    , forwarded Itself <> [answeredHere asked a TheUser, besideWith (Chose r) w]
                    ]
                ]
            hostile = views ("x" <> old) ("y" <> reply) words' quote
        map linesOf hostile === map linesOf (views "x" "y" "w" "q")
        assert (not (any (Text.any (\c -> isControl c && c /= '\n')) hostile))
  where
    a = Chose "A"
    b = Chose "B"
    parent = ParentRun (runId "p1")
    replacedBy = replacedAt 4
    replacedAt n reply from =
        forwarded from
            <> [ Answered asked a TheUser (proven (InstructedLine 3))
               , Voided n "the user answered it"
               , Answered asked reply TheUser (said ("K52 " <> replyWords reply))
               ]
    beside = besideWith b "K52 B"
    ruledThenSaid =
        [ asksOf Pick Itself
        , RuledOn
            asked
            (Proposal (oneLine "yes") (oneLine "why") (oneLine "cost") Nothing Routine)
        , beside
        ]
    -- Chief's answer undone by hand, after the user's words came beside it.
    unanswered =
        forwarded Itself
            <> [ Answered asked a TheUser (proven (InstructedLine 3))
               , beside
               , Voided 4 "undone"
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
logOfRun logged@(Logged from _) = logOf (Started from :| eventsOf logged)

shown :: Steps -> Logged -> Text
shown steps logged@(Logged from _) =
    showRun steps g (runUnder from (eventsOf logged)) (logOfRun logged)

resumed :: Logged -> Text
resumed logged@(Logged from _) =
    Resume.packet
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
    map (Text.drop 2)
        . takeWhile ("  " `Text.isPrefixOf`)
        . drop 1
        . dropWhile (/= title)
        . Text.lines

asked :: QId
asked = QId run 1

asks :: Asker -> Event
asks = asksOf Design

asksOf :: Kind -> Asker -> Event
asksOf kind from =
    Asked
        (Asking (Question asked kind (oneLine "Which?")) (StateName "implement") from)
        mempty

-- | The question asked and sent up to the user: the next line is at seq 4.
forwarded :: Asker -> [Event]
forwarded from = [asks from, Forwarded asked TheUser]

said :: Text -> Decider
said = UserSaid . verbatim

proven :: ProofSource -> Decider
proven = provenBy "no new verb"

provenBy :: Text -> ProofSource -> Decider
provenBy quote foundIn = ByProof (Proof (runId "f1") foundIn (Quote (titled quote)) 17)

-- | The user's words logged beside the answer, as this reply.
besideWith :: Reply -> Text -> Event
besideWith reply words' =
    Instructed
        (Instruction RuleInstruction (verbatim words') (Just (About asked reply)))
        Nothing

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
