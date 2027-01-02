-- | When chief may answer alone, all through 'prove'.
module Processes.Chief.Logic.ProvenAnswerSpec (spec) where

import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Graph.Stored.StateName (StateName (..))
import Engine.Run.Stored.Event (EngineEvent (..), Start)
import Engine.Run.Stored.Event qualified as Event (Start (..))
import Engine.Run.Stored.Span (
    SpanEnding (..),
    TokenWord (..),
    Told (..),
    unreported,
 )
import Engine.Run.Stored.Span qualified as Event (SpanStart (..))
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (..),
    NoteEvent (..),
    RankedBy (..),
    Retier (..),
 )
import Facts.Questions.Api (
    Above (..),
    Asker (..),
    Kind (..),
    ProofSource (..),
    QuestionEvent (..),
 )
import Facts.Questions.Api qualified as Event (Proof (..))
import Facts.Review.Testlib.Fixtures qualified as Review
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..))
import Processes.Chief.Logic.ProvenAnswer
import Processes.Chief.Testlib.LineageGen (led, logsFile, rootOf)
import Run.Event
import Run.Testlib.EventGen (answeredHere, asksAt, asksWhich)
import Run.Testlib.LogLines (inSession, lineOf, start)
import Run.Testlib.RunGen (childLead)
import Run.Testlib.SessionGen (launchIn)
import Run.Testlib.SpanLines (leadSpawn)
import Shared.Artifact (sha256Of)
import Shared.Stored.Artifact (FileKind (Notes, Plan))
import Shared.Stored.FilePath (FileAt (..), Path)
import Shared.Stored.FlowName (LedFlow (..))
import Shared.Stored.Id (SessionId (..), SpanId (..))
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Quote (Quote (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (Repo (..), RunFlow (..), Sha (..))
import Shared.Stored.Tier (Tier (Useful))
import Shared.Testlib.Spelled (absolutePath, oneLine, runId, titled, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.ProvenAnswer" $ do
    describe "a proven answer" $ do
        it "holds the user's line, the quote and the opinion" $
            judged proven
                `shouldBe` Right
                    ( Proven
                        (Event.Proof (runId "f1") (InstructedLine 2) cut (Just 5))
                        "Use tabs in code."
                    )

        it "holds the first line of the file on main that has the quote" $
            judged proven {searched = onMain (Present ["x", "Use tabs here", "Use tabs"])}
                `shouldBe` Right
                    ( Proven
                        (Event.Proof (runId "f1") (RepoFile repo tip file (Review.line 2)) cut (Just 5))
                        "Use tabs here"
                    )

        it "names the newest of the opinions that agree" $
            fmap
                (.proof.opinion)
                (judged (withOpinions ["READY r1:2 A", "READY: r1:2  A "]))
                `shouldBe` Right (Just 7)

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
                ,
                    [ asks Pick
                    , OfQuestion (RetaggedSecurity qid)
                    , OfQuestion (Forwarded qid TheUser)
                    ]
                ]
                `shouldBe` map (Left . UsersKind (runId "r1")) [Confirm, Stuck, Security]

        it "is refused where a run below asked it so and closed it" $
            judged
                proven
                    { root =
                        above
                            [ asks Security
                            , OfQuestion (Forwarded qid parent)
                            , answeredHere qid (Chose "B") parent
                            ]
                    }
                `shouldBe` Left (UsersKind (runId "c1") Security)

        it
            "is Security for good once a run of the lineage raised it, closed there or not"
            $ map
                ( \after ->
                    judged
                        proven {root = above ([asks Pick, OfQuestion (RetaggedSecurity qid)] <> after)}
                )
                [ []
                , [OfQuestion (Forwarded qid parent)]
                , [OfQuestion (Forwarded qid parent), answeredHere qid (Chose "B") parent]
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
                , forwarded Pick <> [OfQuestion (QuestionParked qid (oneLine "later"))]
                , forwarded Pick <> [answeredHere qid (Chose "B") TheUser]
                ]
                `shouldBe` map (Left . NotWaiting) [InTriage, Parked, Closed]

    describe "the run" $ do
        it "rules first on a question in triage, whoever launched it" $
            judged proven {root = rootWith [asks Pick], startedThere = []}
                `shouldBe` Left (NotWaiting InTriage)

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
            judged (withChiefLog [opinionOn briefed])
                `shouldBe` Left NoOpinion

        it "comes from a second-opinion agent only" $
            judged
                ( withChiefLog
                    [briefing (AgentRole "researcher") briefed, opinionEnded 4 "READY r1:2 A"]
                )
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
                ( withChiefLog $
                    opinionOn briefed
                        : opinionEnded 4 "UNSURE r1:2"
                        : OfEngine (Voided 5 "a slip")
                        : opinionEnded 4 "READY r1:2 A"
                        : [opinionOn briefed, opinionEnded 8 "READY r1:2 A"]
                )
                `shouldBe` Left (NotAgreed "UNSURE r1:2")

        it "counts by its closing message where it ended with no hand-back" $
            map
                (\ends -> (.proof.opinion) <$> judged (withChiefLog ends))
                [ [opinionOn briefed, opinionClosed 4 (Just "UNSURE r1:2\nwhy")]
                    <> [opinionOn briefed, opinionEnded 6 "READY r1:2 A"]
                , [opinionOn briefed, opinionClosed 4 (Just "READY r1:2 A")]
                , [opinionOn briefed, opinionClosed 4 Nothing]
                    <> [opinionOn briefed, opinionEnded 6 "READY r1:2 A"]
                , [opinionOn briefed, opinionClosed 4 Nothing]
                ]
                `shouldBe` [Left (NotAgreed "UNSURE r1:2"), Right (Just 5), Right (Just 7), Left NoOpinion]

        it "counts by the hand-back that replaced its closing message" $
            map
                ( \(closing, handback) ->
                    (.proof.opinion)
                        <$> judged
                            ( withChiefLog
                                [opinionOn briefed, opinionClosed 4 (Just closing), opinionEnded 4 handback]
                            )
                )
                [("I will hand back.", "READY r1:2 A"), ("READY r1:2 A", "UNSURE r1:2")]
                `shouldBe` [Right (Just 6), Left (NotAgreed "UNSURE r1:2")]

        it
            "is its closing message again once chief voids the hand-back that replaced it"
            $ judged
                ( withChiefLog
                    [ opinionOn briefed
                    , opinionClosed 4 (Just "UNSURE r1:2")
                    , opinionEnded 4 "READY r1:2 A"
                    , OfEngine (Voided 6 "a slip")
                    ]
                )
                `shouldBe` Left (NotAgreed "UNSURE r1:2")

        it "proves nothing once chief voids it" $
            judged
                ( withChiefLog
                    [opinionOn briefed, opinionEnded 4 "READY r1:2 A", OfEngine (Voided 5 "a slip")]
                )
                `shouldBe` Left NoOpinion

    describe "the quote" $ do
        it "is refused where its source does not hold it" . hedgehog $ do
            texts <- forAll (Gen.list (Range.linear 0 6) genLineWithoutQuote)
            source <- forAll (Gen.element [onMain Absent, onMain (Present texts)])
            judged proven {searched = source} === Left QuoteNotFound

        it "is not found in a brief chief wrote, only in the user's lines" $
            prove proven qid pick (Quote (titled "Which?"))
                `shouldBe` Left QuoteNotFound

        it "is refused once the user replaced the instruction it quotes" $
            judged
                ( withChiefLog
                    [ opinionOn briefed
                    , opinionEnded 4 "READY r1:2 A"
                    , OfNote
                        ( Instructed
                            (Instruction RuleInstruction (verbatim "Use spaces in code.") Nothing)
                            (Just 2)
                        )
                    ]
                )
                `shouldBe` Left QuoteNotFound

    describe "a permission of the user's" $ do
        it "carries an open question, whatever else holds of it" . hedgehog $ do
            scene <-
                forAll . genScene $
                    Gen.choice [pure Confirm, Gen.element [Pick, Design, Scope, Security, Stuck]]
            let source = sourceIn scene
            cover 2 "a plan's confirm" (source /= InstructedLine (saidAt scene))
            permitted
                ( evidenceIn
                    scene
                    [saying PermissionInstruction]
                    [OfQuestion (Forwarded qid TheUser)]
                )
                === Right (Proven (Event.Proof (runId "f1") source smallPlans Nothing) permission)

        it "still proves the answer once moved out of the core" $
            permitted
                planned
                    { chief =
                        permitting
                            [saying PermissionInstruction, OfNote (Retiered 5 (Ranked Useful BySorting))]
                    }
                `shouldBe` permitted planned

        it "is found whatever else the user said in the same words, until revoked"
            . hedgehog
            $ do
                before <- forAll genOthers
                after <- forAll genOthers
                cover 20 "said before it" (not (null before))
                let at = 5 + fromIntegral (length before)
                    given = before <> [saying PermissionInstruction] <> after
                permitted planned {chief = permitting given}
                    === Right
                        ( Proven
                            (Event.Proof (runId "f1") (PermittedPlan at planRead) smallPlans Nothing)
                            permission
                        )
                revoke <-
                    forAll
                        (Gen.element (OfEngine (Voided at "a slip") : map (insteadOf at) [minBound ..]))
                permitted planned {chief = permitting (given <> [revoke])}
                    === Left (UsersKind (runId "r1") Confirm)

        it "is no line of another kind, nor one of a file" . hedgehog $ do
            others <- forAll genOthers
            source <- forAll (Gen.element [FileUnread, onMain (Present [permission])])
            for_ [planned {chief = permitting others}, planned {searched = source}] $ \evidence ->
                permitted evidence === Left (UsersKind (runId "r1") Confirm)

        it "answers no question that does not wait for one" $
            map
                (\events -> permitted planned {root = rootWith events})
                [ [asks Confirm]
                , forwarded Confirm <> [OfQuestion (QuestionParked qid (oneLine "later"))]
                , forwarded Confirm <> [answeredHere qid (Chose "B") TheUser]
                ]
                `shouldBe` map (Left . NotWaiting) [InTriage, Parked, Closed]

    describe "the autonomous mode" $ do
        it "carries a question that waits, whatever else holds of it, until it is off"
            . hedgehog
            $ do
                scene <- forAll (genScene Gen.enumBounded)
                -- The fold refuses the forward of a Fact, so one waits in triage only.
                let agentsOwn = scene.kind == Fact && null scene.raised
                    sentUp = [OfQuestion (Forwarded qid TheUser)]
                    parked = OfQuestion (QuestionParked qid (oneLine "later"))
                waits <-
                    forAll . Gen.element $
                        []
                            : [ events
                              | not agentsOwn
                              , events <- [sentUp, sentUp <> [parked]]
                              ]
                cover 5 "its agent's own" agentsOwn
                cover 10 "sent up by the answer" (null waits && not agentsOwn)
                cover 10 "parked" (length waits == 2)
                let judgedOn said = permitted (evidenceIn scene said waits)
                judgedOn [saying AutonomousInstruction]
                    === if agentsOwn
                        then Left AgentsOwn
                        else
                            Right
                                ( Proven
                                    (Event.Proof (runId "f1") (sourceIn scene) smallPlans Nothing)
                                    permission
                                )
                switchOff <-
                    forAll . Gen.element $
                        [ OfEngine (Voided (saidAt scene) "a slip")
                        , insteadOf (saidAt scene) RuleInstruction
                        ]
                let off = judgedOn [saying AutonomousInstruction, switchOff]
                off === judgedOn [saying GoalInstruction, switchOff]
                assert (isLeft off)

        it "answers a parked question though a permission holds the same words" $
            permitted
                planned
                    { chief = permitting (map saying [PermissionInstruction, AutonomousInstruction])
                    , root =
                        rootWith (forwarded Pick <> [OfQuestion (QuestionParked qid (oneLine "later"))])
                    }
                `shouldBe` Right
                    ( Proven
                        (Event.Proof (runId "f1") (InstructedLine 6) smallPlans Nothing)
                        permission
                    )

        it "answers no closed question" $
            permitted
                autonomous
                    { root = rootWith (forwarded Confirm <> [answeredHere qid (Chose "B") TheUser])
                    }
                `shouldBe` Left (NotWaiting Closed)

        it "is on by no line of a file" $
            map
                (\source -> permitted autonomous {searched = source})
                [FileUnread, onMain (Present [permission])]
                `shouldBe` replicate 2 (Left (UsersKind (runId "r1") Confirm))

    describe "the plan of a run" $ do
        it "is of the plan file its run logged last" $
            map
                (planPath . rootWith)
                [ []
                , [logsFile Plan "/w/a.md", logsFile Plan "/w/b.md", logsFile Notes "/w/c.md"]
                ]
                `shouldBe` [Nothing, Just (absolutePath "/w/b.md")]

        it "is of the plan file logged before, once its run voids the last" $
            map
                (planPath . rootWith . ([logsFile Plan "/w/a.md", logsFile Plan "/w/b.md"] <>))
                [ [OfEngine (Voided 3 "a slip")]
                , [OfEngine (Voided 3 "a slip"), OfEngine (Voided 2 "a slip")]
                ]
                `shouldBe` [Just (absolutePath "/w/a.md"), Nothing]

-- | Judged on a quote of the user's permission.
permitted :: Evidence () -> Either Refusal Proven
permitted evidence = prove evidence qid pick smallPlans

-- | The root asks to confirm the plan it logged, and all but its kind allows chief's answer without a permission too.
planned :: Evidence ()
planned =
    proven
        { chief = permitting [saying PermissionInstruction]
        , root = rootWith (logsFile Plan "/w/plan.md" : forwarded Confirm)
        , plan = Just planRead
        }

-- | 'planned', by the autonomous mode's line in the permission's words.
autonomous :: Evidence ()
autonomous = planned {chief = permitting [saying AutonomousInstruction]}

-- | What may hold of a question beside where it waits and what the user said.
data Scene = Scene
    { kind :: Kind
    , raised :: [Event]
    , from :: Asker
    , flow :: LedFlow
    , session :: Text
    , ownRuns :: [Either () Envelope]
    , below :: [Member]
    , opinions :: [Event]
    , planLogged :: [Event]
    , planNow :: Maybe PlanFile
    }
    deriving stock (Show)

genScene :: Gen Kind -> Gen Scene
genScene genKind =
    Scene
        <$> genKind
        <*> Gen.frequency [(3, pure []), (1, pure [OfQuestion (RetaggedSecurity qid)])]
        <*> Gen.element [Itself, Subagent (AgentRole "researcher"), ChildRun (runId "c1")]
        <*> Gen.element [Engineer, TenX, Architect]
        <*> Gen.element ["a", "other"]
        <*> Gen.element [[Right (firstOf "r1")], [], [Left ()]]
        <*> Gen.element [[], [Unread (runId "c1")]]
        <*> Gen.element
            ( [opinionOn briefed]
                : [ [opinionOn briefed, opinionEnded 3 said]
                  | said <- ["READY r1:2 A", "READY r1:2 B"]
                  ]
                    <> [[]]
            )
        <*> Gen.element [[], [logsFile Plan "/w/plan.md"]]
        <*> Gen.element [Nothing, Just planRead]

-- | The scene where chief's run logs these words of the user's, and the asking run these events on the question.
evidenceIn :: Scene -> [Event] -> [Event] -> Evidence ()
evidenceIn scene said waits =
    Evidence
        { chief = launching scene.session (scene.opinions <> said)
        , root =
            holding scene.below . rootFrom start {Event.flow = Leads scene.flow} $
                scene.planLogged
                    <> [asksWhich qid scene.kind scene.from]
                    <> scene.raised
                    <> waits
        , startedThere = scene.ownRuns
        , searched = InstructedLines
        , plan = scene.planNow
        }

-- | The seq of the first of the user's words in the scene.
saidAt :: Scene -> Natural
saidAt scene = 3 + fromIntegral (length scene.opinions)

-- | What those words prove an answer by: with the plan, where the question asks to confirm the one its run logged.
sourceIn :: Scene -> ProofSource
sourceIn scene = case scene.planNow of
    Just readable
        | (scene.kind, scene.raised, scene.from) == (Confirm, [], Itself)
        , not (null scene.planLogged) ->
            PermittedPlan (saidAt scene) readable
    _ -> InstructedLine (saidAt scene)

-- | Chief's run: the launch, an opinion that agrees, then these instructions, the first at seq 5.
permitting :: [Event] -> Lineage
permitting given =
    launching "a" ([opinionOn briefed, opinionEnded 3 "READY r1:2 A"] <> given)

-- | Chief's run: the launch of this session, then these events, the first at seq 3.
launching :: Text -> [Event] -> Lineage
launching session = chiefLogging . (OfEngine (Launched (launchIn (SessionId session))) :)

-- | Chief's run, every line of it by chief's session.
chiefLogging :: [Event] -> Lineage
chiefLogging =
    rootOf
        . led (runId "f1") start {Event.flow = Leads Fleet}
        . map (SessionId "chief",)

saying :: InstructionKind -> Event
saying kind =
    OfNote
        ( Instructed
            (Instruction kind (verbatim ("Listen.\n" <> permission)) Nothing)
            Nothing
        )

-- | Other words of the user's, which replace the instruction at this seq.
insteadOf :: Natural -> InstructionKind -> Event
insteadOf at kind =
    OfNote
        (Instructed (Instruction kind (verbatim "Ask me first.") Nothing) (Just at))

permission :: Text
permission = "You may confirm small plans."

smallPlans :: Quote
smallPlans = Quote (titled "small plans")

-- | The permission's words, said as what permits nothing.
genOthers :: Gen [Event]
genOthers =
    Gen.list
        (Range.linear 0 3)
        ( saying
            <$> Gen.filter
                (`notElem` [PermissionInstruction, AutonomousInstruction])
                Gen.enumBounded
        )

-- | The plan as it is once chief answers.
planRead :: PlanFile
planRead = PlanFile (absolutePath "/w/plan.md") (sha256Of "the plan")

judged :: Evidence () -> Either Refusal Proven
judged evidence = prove evidence qid pick cut

-- | Everything holds: each test breaks one part.
proven :: Evidence ()
proven = withOpinions ["READY r1:2 A\nbecause"]

-- | 'proven', but chief logs these after the launch, the first at seq 4.
withChiefLog :: [Event] -> Evidence ()
withChiefLog events = proven {chief = chiefFrom "a" events}

withOpinions :: [Text] -> Evidence ()
withOpinions said =
    Evidence
        { chief = chiefWith "a" said
        , root = asked Pick []
        , startedThere = [Right (firstOf "r1")]
        , searched = InstructedLines
        , plan = Nothing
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
    chiefLogging $
        OfNote
            ( Instructed
                (Instruction RuleInstruction (verbatim "Be brief.\nUse tabs in code.") Nothing)
                Nothing
            )
            : OfEngine (Launched (launchIn (SessionId session)))
            : events

opinionOn :: Text -> Event
opinionOn = briefing (AgentRole "second-opinion")

briefing :: AgentRole -> Text -> Event
briefing role brief = case leadSpawn role of
    OfEngine (SpanStarted spawn) -> OfEngine (SpanStarted spawn {Event.brief = brief})
    other -> other

-- | The opinion asked at this seq hands this back.
opinionEnded :: Natural -> Text -> Event
opinionEnded n message =
    OfEngine
        (SpanEnded (SpanId n) (WithHandback (Told ReadyWord) message) unreported Nothing)

-- | The opinion asked at this seq stops with no hand-back, leaving this closing message, if any.
opinionClosed :: Natural -> Maybe Text -> Event
opinionClosed n closing = OfEngine (SpanEnded (SpanId n) (NoHandback closing) unreported Nothing)

briefed :: Text
briefed = "Question r1:2, as asked:\nWhich?\nRead docs/a.md"

-- | The root run @r1@ of session @a@, its question forwarded to the user.
asked :: Kind -> [Event] -> Lineage
asked kind = rootWith . (forwarded kind <>)

rootWith :: [Event] -> Lineage
rootWith = rootFrom start

rootFrom :: Start -> [Event] -> Lineage
rootFrom from = rootOf . led (runId "r1") from . map (SessionId "a",)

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
forwarded kind = [asks kind, OfQuestion (Forwarded qid TheUser)]

asks :: Kind -> Event
asks kind = asksAt (StateName "context") "Which?" qid kind Itself

firstOf :: Text -> Envelope
firstOf name = inSession (SessionId "a") (lineOf (runId name) 0 (OfEngine (Started start)))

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
