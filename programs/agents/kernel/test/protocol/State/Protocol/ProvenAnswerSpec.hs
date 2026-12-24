-- | When chief may answer alone, all through 'prove'.
module State.Protocol.ProvenAnswerSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Protocol.Lineage (Lineage (..), Member (..))
import State.Protocol.LineageGen (led, rootOf)
import State.Protocol.ProvenAnswer
import State.Review.Finding (FileAt (..), Path)
import State.Review.Fixtures qualified as Review
import State.Review.Verification (Quote (..))
import State.Run.Ask (Above (..), Kind (..), QId (..), Question (..))
import State.Run.Event hiding (Parked, Proof (..))
import State.Run.Event qualified as Event (Proof (..), SpanStart (..))
import State.Run.EventGen (
    answeredHere,
    inSession,
    launchIn,
    lineOf,
    oneLine,
    runId,
    start,
    titled,
    verbatim,
 )
import State.Run.RunGen (childLead, leadSpawn)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.ProvenAnswer" $ do
    describe "a proven answer" $ do
        it "holds the user's line, the quote and the opinion" $
            judged proven
                `shouldBe` Right
                    (Proven (Event.Proof (runId "f1") (InstructedLine 2) cut 5) "Use tabs in code.")

        it "holds the first line of the file on main that has the quote" $
            judged proven {searched = onMain (Present ["x", "Use tabs here", "Use tabs"])}
                `shouldBe` Right
                    ( Proven
                        (Event.Proof (runId "f1") (RepoFile repo tip file (Review.line 2)) cut 5)
                        "Use tabs here"
                    )

        it "names the newest of the opinions that agree" $
            fmap
                (.proof.opinion)
                (judged (withOpinions ["READY r1:2 A", "READY: r1:2  A "]))
                `shouldBe` Right 7

    describe "the kind" $ do
        it "passes exactly Pick, Design and Scope, in a run below too" . hedgehog $ do
            kind <- forAll Gen.enumBounded
            either Just (const Nothing) (judged proven {root = above [asks kind]})
                === if kind `elem` [Pick, Design, Scope]
                    then Nothing
                    else Just (UsersKind (runId "c1") kind)

        -- A Fact never waits for the user: the fold refuses its forward.
        it "is refused where the root itself holds the user's kind" $
            map
                (\events -> judged proven {root = rootWith events})
                [ forwarded Confirm
                , forwarded Stuck
                , [asks Pick, RetaggedSecurity qid, Forwarded qid TheUser]
                ]
                `shouldBe` map (Left . UsersKind (runId "r1")) [Confirm, Stuck, Security]

        it "is refused where a run below asked it so and closed it" $
            judged
                proven
                    { root =
                        above
                            [ asks Security
                            , Forwarded qid parent
                            , answeredHere qid (Chose "B") parent
                            ]
                    }
                `shouldBe` Left (UsersKind (runId "c1") Security)

        it
            "is Security for good once a run of the lineage raised it, closed there or not"
            $ map
                ( \after -> judged proven {root = above ([asks Pick, RetaggedSecurity qid] <> after)}
                )
                [ []
                , [Forwarded qid parent]
                , [Forwarded qid parent, answeredHere qid (Chose "B") parent]
                ]
                `shouldBe` replicate 3 (Left (UsersKind (runId "c1") Security))

        it "is not known while a run below does not read" $
            judged proven {root = holding [Unread (runId "c1")] (asked Pick [])}
                `shouldBe` Left (BelowUnread (runId "c1" :| []))

    describe "the question" $
        it "must wait for an answer" $
            map
                (\events -> judged proven {root = rootWith events})
                [ [asks Pick]
                , forwarded Pick <> [QuestionParked qid (oneLine "later")]
                , forwarded Pick <> [answeredHere qid (Chose "B") TheUser]
                ]
                `shouldBe` map (Left . NotWaiting) [InTriage, Parked, Closed]

    describe "the run" $ do
        it "must be the first one a session chief launched started for itself" $
            map
                judged
                [ proven {chief = chiefWith "other" ["READY r1:2 A"]}
                , proven {startedThere = [Right (firstOf "r0"), Right (firstOf "r1")]}
                , proven {startedThere = []}
                ]
                `shouldBe` replicate 3 (Left NotLaunchedByChief)

        it "is not known while a run of its session does not read" $
            judged proven {startedThere = [Left (), Right (firstOf "r1")]}
                `shouldBe` Left LaunchUnread

    describe "the opinion" $ do
        it "must have handed back, on this question in its own words" $
            map
                (\brief -> judged proven {chief = chiefOn "a" [(brief, "READY r1:2 A")]})
                ["r1:2 Which one?", "r1:23 Which?", "Which?"]
                `shouldBe` replicate 3 (Left NoOpinion)

        it "is missing while its agent works" $
            judged proven {chief = chiefFrom "a" [opinionOn briefed]}
                `shouldBe` Left NoOpinion

        it "comes from a second-opinion agent only" $
            judged
                proven
                    { chief =
                        chiefFrom
                            "a"
                            [briefing (AgentRole "researcher") briefed, opinionEnded 4 "READY r1:2 A"]
                    }
                `shouldBe` Left NoOpinion

        it "is refused, line 1 as received, unless it is ready with this very pick"
            . hedgehog
            $ do
                line <-
                    forAll . Gen.element $
                        [ "UNSURE r1:2"
                        , "READY r1:2 B"
                        , "READY r1:3 A"
                        , "READY K2 A"
                        , "BLOCKED r1:2 A"
                        , "r1:2 A"
                        , "READY r1:2"
                        , ""
                        ]
                agreeing <- forAll (Gen.int (Range.linear 0 2))
                at <- forAll (Gen.int (Range.linear 0 agreeing))
                let (before, after) = splitAt at (replicate agreeing "READY r1:2 A")
                cover 20 "among agreeing ones" (agreeing > 0)
                judged (withOpinions (before <> [line <> "\nwhy"] <> after))
                    === Left (NotAgreed line)

        it "still counts as an objection once chief voids it and logs another" $
            judged
                proven
                    { chief =
                        chiefFrom "a" $
                            opinionOn briefed
                                : opinionEnded 4 "UNSURE r1:2"
                                : Voided 5 "a slip"
                                : opinionEnded 4 "READY r1:2 A"
                                : [opinionOn briefed, opinionEnded 8 "READY r1:2 A"]
                    }
                `shouldBe` Left (NotAgreed "UNSURE r1:2")

        it "counts by its closing message where it ended with no hand-back" $
            map
                (\ends -> (.proof.opinion) <$> judged proven {chief = chiefFrom "a" ends})
                [ [opinionOn briefed, opinionClosed 4 (Just "UNSURE r1:2\nwhy")]
                    <> [opinionOn briefed, opinionEnded 6 "READY r1:2 A"]
                , [opinionOn briefed, opinionClosed 4 (Just "READY r1:2 A")]
                , [opinionOn briefed, opinionClosed 4 Nothing]
                    <> [opinionOn briefed, opinionEnded 6 "READY r1:2 A"]
                , [opinionOn briefed, opinionClosed 4 Nothing]
                ]
                `shouldBe` [Left (NotAgreed "UNSURE r1:2"), Right 5, Right 7, Left NoOpinion]

        it "counts by the hand-back that replaced its closing message" $
            map
                ( \(closing, handback) ->
                    (.proof.opinion)
                        <$> judged
                            proven
                                { chief =
                                    chiefFrom
                                        "a"
                                        [opinionOn briefed, opinionClosed 4 (Just closing), opinionEnded 4 handback]
                                }
                )
                [("I will hand back.", "READY r1:2 A"), ("READY r1:2 A", "UNSURE r1:2")]
                `shouldBe` [Right 6, Left (NotAgreed "UNSURE r1:2")]

        it
            "is its closing message again once chief voids the hand-back that replaced it"
            $ judged
                proven
                    { chief =
                        chiefFrom
                            "a"
                            [ opinionOn briefed
                            , opinionClosed 4 (Just "UNSURE r1:2")
                            , opinionEnded 4 "READY r1:2 A"
                            , Voided 6 "a slip"
                            ]
                    }
                `shouldBe` Left (NotAgreed "UNSURE r1:2")

        it "proves nothing once chief voids it" $
            judged
                proven
                    { chief =
                        chiefFrom
                            "a"
                            [opinionOn briefed, opinionEnded 4 "READY r1:2 A", Voided 5 "a slip"]
                    }
                `shouldBe` Left NoOpinion

    describe "the quote" $ do
        it "is refused where its source does not hold it" . hedgehog $ do
            texts <- forAll (Gen.list (Range.linear 0 6) genLineWithoutQuote)
            source <- forAll (Gen.element [onMain Absent, onMain (Present texts)])
            judged proven {searched = source} === Left QuoteNotFound

        it "is not found in a brief chief wrote, only in the user's lines" $
            prove proven qid pick (Quote (titled "Which?")) `shouldBe` Left QuoteNotFound

        it "is refused once the user replaced the instruction it quotes" $
            judged
                proven
                    { chief =
                        chiefFrom
                            "a"
                            [ opinionOn briefed
                            , opinionEnded 4 "READY r1:2 A"
                            , Instructed
                                (Instruction RuleInstruction (verbatim "Use spaces in code.") Nothing)
                                (Just 2)
                            ]
                    }
                `shouldBe` Left QuoteNotFound

judged :: Evidence () -> Either Refusal Proven
judged evidence = prove evidence qid pick cut

-- | Everything holds: each test breaks one part.
proven :: Evidence ()
proven = withOpinions ["READY r1:2 A\nbecause"]

withOpinions :: [Text] -> Evidence ()
withOpinions said =
    Evidence
        { chief = chiefWith "a" said
        , root = asked Pick []
        , startedThere = [Right (firstOf "r1")]
        , searched = InstructedLines
        }

-- | Chief's run: it launched this session, then took these opinions, the first ended at seq 5.
chiefWith :: Text -> [Text] -> Lineage
chiefWith session = chiefOn session . map (briefed,)

chiefOn :: Text -> [(Text, Text)] -> Lineage
chiefOn session said =
    chiefFrom session . concat $
        [ [opinionOn brief, opinionEnded n message]
        | (n, (brief, message)) <- zip [4, 6 ..] said
        ]

chiefFrom :: Text -> [Event] -> Lineage
chiefFrom session events =
    rootOf . led (runId "f1") start $
        map
            (SessionId "chief",)
            ( Instructed
                (Instruction RuleInstruction (verbatim "Be brief.\nUse tabs in code.") Nothing)
                Nothing
                : Launched (launchIn (SessionId session))
                : events
            )

opinionOn :: Text -> Event
opinionOn = briefing (AgentRole "second-opinion")

briefing :: AgentRole -> Text -> Event
briefing role brief = case leadSpawn role of
    SpanStarted spawn -> SpanStarted spawn {Event.brief = brief}
    other -> other

-- | The opinion asked at this seq hands this back.
opinionEnded :: Natural -> Text -> Event
opinionEnded n message =
    SpanEnded (SpanId n) (WithHandback (Told ReadyWord) message) unreported Nothing

-- | The opinion asked at this seq stops with no hand-back, leaving this closing message, if any.
opinionClosed :: Natural -> Maybe Text -> Event
opinionClosed n closing = SpanEnded (SpanId n) (NoHandback closing) unreported Nothing

briefed :: Text
briefed = "Question r1:2, as asked:\nWhich?\nRead docs/a.md"

-- | The root run @r1@ of session @a@, its question forwarded to the user.
asked :: Kind -> [Event] -> Lineage
asked kind = rootWith . (forwarded kind <>)

rootWith :: [Event] -> Lineage
rootWith = rootOf . led (runId "r1") start . map (SessionId "a",)

holding :: [Member] -> Lineage -> Lineage
holding children root = root {children}

-- | The run 'childLead' answers to.
parent :: Above
parent = ParentRun (runId "p1")

-- | The root holds the question as a Pick, above a child run of these events.
above :: [Event] -> Lineage
above events =
    holding
        [led (runId "c1") childLead (map (SessionId "a",) events)]
        (asked Pick [])

forwarded :: Kind -> [Event]
forwarded kind = [asks kind, Forwarded qid TheUser]

asks :: Kind -> Event
asks kind =
    Asked
        (Asking (Question qid kind (oneLine "Which?")) (StateName "context") Itself)
        mempty

firstOf :: Text -> Envelope
firstOf name = inSession (SessionId "a") (lineOf (runId name) 0 (Started start))

qid :: QId
qid = QId (runId "r1") 2

pick :: Picked
pick = fromMaybe (error "a label") (parsePicked "A")

cut :: Quote
cut = Quote (titled "Use tabs")

onMain :: FileAt -> Searched
onMain = FileLines repo tip file

repo :: Repo
repo = Repo "acme" "api"

tip :: Sha
tip = Sha "abc123"

file :: Path
file = Review.path "docs/a.md"

-- | A line near the quote, or any other, that does not hold it.
genLineWithoutQuote :: Gen Text
genLineWithoutQuote =
    Gen.filter
        (not . ("Use tabs" `Text.isInfixOf`))
        ( Gen.choice
            [ Gen.element ["", "Use", "tabs", "use tabs", "Use  tabs", "Use tab"]
            , Gen.text (Range.linear 0 20) Gen.alphaNum
            ]
        )
