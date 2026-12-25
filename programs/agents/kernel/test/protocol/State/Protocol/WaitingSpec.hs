-- | What a user's root runs wait on or claim, and the codes that name their questions.
module State.Protocol.WaitingSpec (spec) where

import Data.Char (isAscii)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Protocol.Lineage (HeldPr (..), Lineage (..), Member (..))
import State.Protocol.LineageGen (
    at,
    closedByChief,
    engineer,
    engineerFrom,
    finished,
    holding,
    inSessionOf,
    later,
    leadSession,
    leadTranscript,
    note,
    onRound,
    one,
    openQuestion,
    ready,
    rootOf,
    saidReady,
    sessionEnd,
    stopped,
    tenX,
 )
import State.Protocol.LineageGen qualified as LineageGen
import State.Protocol.Waiting hiding (rootOf)
import State.Run.Ask (Above (..), Kind (Pick), QId (..), Question (..))
import State.Run.ChiefEvent qualified as Chief
import State.Run.Event hiding (Resumed, Url)
import State.Run.Event qualified as Event (
    Start (..),
    TaskState (Merged),
 )
import State.Run.EventGen (
    absolutePath,
    inSession,
    lineOf,
    oneLine,
    provenBy,
    ruleAbout,
    run,
    runId,
    start,
    verbatim,
 )
import State.Run.Fold (RunState (..))
import State.Run.Observation (Observation (WakeArmed), Quiet (..))
import State.Run.RunGen (childLead, leadSpawn, refTo)
import State.Run.SelfResume (SelfResume (Revived))
import State.Run.Trigger (StartSource (Resumed), Trigger (..))
import State.Show (tshow)
import State.Step.Ship (Outcome (GapsDone))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Waiting" $ do
    describe "a code" $ do
        it "takes the first letter of the repo's name, X when there is none" $
            map
                (codeText . codeOf . openQuestion (QId run 52))
                [ Just (Repo "acme" "kategory")
                , Just (Repo "acme" "10-ivy")
                , Just (Repo "acme" "42")
                , Nothing
                ]
                `shouldBe` ["K52", "I52", "X52", "X52"]

        it "parses back from its text, in any case" . hedgehog $ do
            code <- codeOf . snd <$> forAll genQuestion
            map (typedQuestion . ($ codeText code)) [id, Text.toLower]
                === [Just (TypedCode code), Just (TypedCode code)]

        it "parses no text but its own spelling, in any case" . hedgehog $ do
            raw <- forAll genCodeLike
            let parsed = listToMaybe [code | Just (TypedCode code) <- [typedQuestion raw]]
            cover 5 "a code" (isJust parsed)
            cover 20 "no code" (isNothing parsed)
            assert
                (all (\code -> Text.all isAscii raw && codeText code == Text.toUpper raw) parsed)

        it "names its question alone, or with every other one that shares it" . hedgehog $ do
            drawn <- forAll (Gen.list (Range.constant 1 7) genQuestion)
            (letter, picked) <- forAll (Gen.element drawn)
            let asAskable open = Askable open.root open.question
                sharing =
                    [ open
                    | (other, open) <- drawn
                    , (other, numberOf open) == (letter, numberOf picked)
                    ]
            cover 10 "shared" (length sharing > 1)
            cover 10 "alone" (length sharing == 1)
            named (codeOf picked) (map (asAskable . snd) drawn) === map asAskable sharing

    describe "openQuestions" $ do
        it "names the root run, its session and transcript, and when it was asked" $
            openQuestions (rootOf (led "r1" inRepo (forTheUser 2 "Which?")))
                `shouldBe` [ OpenQuestion
                                { root = Root (runId "r1") EngineerFlow (Just repo)
                                , lead = Just leader
                                , question = questionOf (QId run 2) "Which?"
                                , due = DueNow
                                , line = 3
                                , askedAt = at 2
                                }
                           ]

        it "marks a parked one as due later" $
            map
                (.due)
                ( openQuestions
                    ( rootOf
                        ( led
                            "r1"
                            start
                            (forTheUser 2 "Which?" <> [QuestionParked (QId run 2) (oneLine "later")])
                        )
                    )
                )
                `shouldBe` [DueLater]

        it "shows a child's forwarded question under the root's run" $
            [ (open.root.run, open.question.qid)
            | open <-
                openQuestions
                    ( rootOf
                        ( led
                            "r1"
                            start
                            [ Asked
                                ( Asking
                                    (questionOf (QId (runId "c1") 9) "Which?")
                                    (StateName "context")
                                    (ChildRun (runId "c1"))
                                )
                                mempty
                            , Forwarded (QId (runId "c1") 9) TheUser
                            ]
                        )
                    )
            ]
                `shouldBe` [(runId "r1", QId (runId "c1") 9)]

        it "lists a question voided and asked again under its id once, as asked last" $
            [ (open.question.text, open.askedAt)
            | open <-
                openQuestions
                    ( rootOf
                        ( led
                            "r1"
                            start
                            ([asks 2 "Where?", Voided 2 "a typo"] <> forTheUser 2 "Which?")
                        )
                    )
            ]
                `shouldBe` [(oneLine "Which?", at 4)]

        it "lists none of a run over, none to triage and none of a caller's run" $
            map
                (openQuestions . rootOf)
                [ led "r1" start (forTheUser 2 "Which?" <> [stopped])
                , led "r1" start (forTheUser 2 "Which?" <> finished)
                , led "r1" start [asks 2 "Which?"]
                , led "r1" byCaller (forwardedTo TheCaller 2 "Which?")
                ]
                `shouldBe` [[], [], [], []]

        it "never lists a child run's own question" . hedgehog $ do
            own <- forAll (Gen.int (Range.linear 0 3))
            childAsks <- forAll (Gen.int (Range.linear 0 3))
            let asking above from count =
                    concat
                        [ forwardedTo above (from + fromIntegral n) "Which?"
                        | n <- [1 .. count]
                        ]
                child =
                    engineerFrom
                        childLead
                        "c1"
                        (asking (ParentRun (runId "p1")) 10 childAsks)
            cover 30 "a child that asks" (childAsks > 0)
            [ open.question.qid
              | root <-
                    usersRoots [holding [child] (led "r1" start (asking TheUser 0 own)), child]
              , open <- openQuestions root
              ]
                === [QId run (fromIntegral n) | n <- [1 .. own]]

    describe "overRuns" $ do
        it "lists a run over whose session is open, and how it ended" $
            map
                (overRuns . pure . led "r1" start)
                [finished, [stopped], [], finished <> [sessionEnd]]
                `shouldBe` [ [OverRun r1 (Just leader.session) EndFinished]
                           , [OverRun r1 (Just leader.session) EndStopped]
                           , []
                           , []
                           ]

        it "lists one that no session leads" $
            overRuns [onRound "r2" one [stopped]]
                `shouldBe` [OverRun (Root (runId "r2") EngineerFlow Nothing) Nothing EndStopped]

        it "lists none whose session leads a run that goes on" $
            overRuns [led "r1" start [stopped], led "r2" start []] `shouldBe` []

        it "still lists one that left a child run of the same session unfinished" $
            overRuns [holding [led "c1" childLead []] (led "r1" start [stopped])]
                `shouldBe` [OverRun r1 (Just leader.session) EndStopped]

        it "lists none whose session leads a child that a run of another session left" $
            map
                (.root.run)
                ( overRuns
                    [ led "r1" start [stopped]
                    , holding
                        [led "c1" childLead []]
                        (inSessionOf (SessionId "b") (led "r2" start [stopped]))
                    ]
                )
                `shouldBe` [runId "r2"]

        it "lists none whose session ended in another run, unless it was resumed since" $
            [ [ over.root.run
              | over <- overRuns [led "r1" start first, led "r2" start (stopped : next)]
              ]
            | (first, next) <-
                [ ([stopped], [sessionEnd])
                , ([stopped, sessionEnd], [note, note])
                ]
            ]
                `shouldBe` [[], [runId "r1", runId "r2"]]

        it "still lists one once chief closed another run of its session" $
            map
                (.root.run)
                (overRuns [closedByChief (led "r1" start [stopped]), led "r2" start [stopped]])
                `shouldBe` [runId "r2"]

    describe "readyPrs" $ do
        it "lists a PR handed over, also once its run is over and its session ended" $
            map
                (readyIn . pure . led "r1" start)
                [ ready one
                , ready one <> finished
                , ready one <> finished <> [sessionEnd]
                , [stopped]
                ]
                `shouldBe` [ [(runId "r1", one)]
                           , [(runId "r1", one)]
                           , [(runId "r1", one)]
                           , []
                           ]

        it "lists a PR several roots hold once, for the one that moved last" $
            readyIn [engineer "r1" (ready one), later 1 (onRound "r2" one (ready one))]
                `shouldBe` [(runId "r2", one)]

        it "lists a PR handed over that a round stopped later left" $
            readyIn [engineer "r1" (ready one), later 10 (onRound "r2" one [stopped])]
                `shouldBe` [(runId "r2", one)]

        it "lists no PR another root logged merged, nor one a live round works on" $
            map
                readyIn
                [
                    [ tenX [TaskMoved (refTo "t1") (Event.Merged one)] []
                    , onRound "r2" one (ready one)
                    ]
                , [engineer "r1" (ready one), later 10 (onRound "r2" one [])]
                , [later 10 (engineer "r1" (ready one)), onRound "r2" one []]
                ]
                `shouldBe` [[], [], []]

    describe "repoOf" $ do
        it "takes the repo the children agree on when the root has none" $
            [ repoOf (rootOf (holding children (led "r1" start [])))
            | children <-
                [ [childIn repo, childIn (Repo "Acme" "Kategory"), engineer "c3" []]
                , [childIn repo, childIn (Repo "acme" "ivy")]
                ]
            ]
                `shouldBe` [Just repo, Nothing]

        it "takes the repo a run is in, not the one of a voided move" $
            repoOf
                ( rootOf
                    ( led
                        "r1"
                        inRepo
                        [ WorktreeMoved (absolutePath "/w") (Just (Repo "acme" "ivy"))
                        , Voided 2 "the wrong worktree"
                        ]
                    )
                )
                `shouldBe` Just repo

    it "unreadRuns names each run it cannot read, a root and any below one" $
        unreadRuns
            [ Unread (runId "r1")
            , holding
                [Unread (runId "c1"), holding [Unread (runId "c3")] (engineer "c2" [])]
                (led "r2" start [])
            ]
            `shouldBe` map runId ["r1", "c1", "c3"]

    it "tells nothing of a run its caller started" $ do
        let members =
                [holding [Unread (runId "c1")] (led "r1" byCaller (ready one <> finished))]
        overRuns members `shouldBe` []
        readyIn members `shouldBe` []
        unreadRuns members `shouldBe` []

    describe "an answer through chief" $ do
        it
            "is the root run's, a child's question too, but not one its agent took itself"
            $ map
                (unmoved . rootOf)
                [ answered (QId run 2) byUser
                , answered (QId run 2) byChief
                , answered (QId (runId "c1") 9) byUser
                , answered (QId run 2) InAgentSession
                ]
                `shouldBe` [ [relayed (QId run 2) 4]
                           , [relayed (QId run 2) 4]
                           , [relayed (QId (runId "c1") 9) 4]
                           , []
                           ]

        it "is one per question, by its newest decision" $
            unmoved
                ( rootOf
                    ( led
                        "r1"
                        inRepo
                        ( forTheUser 2 "Which?"
                            <> [ answerOf (QId run 2) byChief
                               , Voided 4 "the user answered it"
                               , answerOf (QId run 2) byUser
                               , about
                               ]
                        )
                    )
                )
                `shouldBe` [relayed (QId run 2) 7]

        it "is none of a run over, nor of a caller's" $
            map
                (unmoved . rootOf)
                [ led "r1" start (forTheUser 2 "Which?" <> [answerOf (QId run 2) byUser, stopped])
                , led
                    "r1"
                    byCaller
                    ( forwardedTo TheCaller 2 "Which?"
                        <> [Answered (QId run 2) (Chose "A") TheCaller byUser]
                    )
                ]
                `shouldBe` [[], []]

        it
            "comes back as a question alone once its answer is voided, words of the user's or not"
            $ [ ( map (.question.qid) (openQuestions root)
                , unmoved root
                , map (.question.qid) (askable root)
                )
              | words' <- [[], [about]]
              , let root =
                        rootOf
                            ( led
                                "r1"
                                start
                                ( forTheUser 2 "Which?"
                                    <> [answerOf (QId run 2) byChief, Voided 4 "undone"]
                                    <> words'
                                )
                            )
              ]
                `shouldBe` replicate 2 ([QId run 2], [], [QId run 2])

        it "stays on a line that does not show its agent at work" $
            [ (name, stillThere (line' (answered (QId run 2) byUser)))
            | (name, line') <- idle
            ]
                `shouldBe` [(name, True) | (name, _) <- idle]

        it "goes once its agent works, a voided act too, but its question stays askable" $
            [ (name, stillThere root, map (.question.qid) (askable (rootOf root)))
            | (name, line') <- working
            , let root = line' (answered (QId run 2) byUser)
            ]
                `shouldBe` [(name, False, [QId run 2]) | (name, _) <- working]

    describe "splitAnswers" $ do
        it "gives each question its own answer, by a code or a full id" $
            map
                (fmap (map answerText . toList) . splitAnswers)
                ["K52 A, N7 3", "k52  use A, not B,r1:7 no", "K52 A and N7 3", "K52 1,5 MB"]
                `shouldBe` [ Right [("K52", "A"), ("N7", "3")]
                           , Right [("K52", "use A, not B"), ("r1:7", "no")]
                           , Right [("K52", "A and N7 3")]
                           , Right [("K52", "1,5 MB")]
                           ]

        it "refuses a text that names no question first, and a question with no answer" $
            map
                (either faultText (const "split") . splitAnswers)
                ["", "use A, N7 3", "K52", "K52 A, N7", "K52, N7 3"]
                `shouldBe` [ "no question: "
                           , "no question: use"
                           , "no answer: K52"
                           , "no answer: N7 after K52"
                           , "no answer: K52"
                           ]

        it "splits what it joins, and loses no word" . hedgehog $ do
            typed <-
                forAll (Gen.nonEmpty (Range.linear 1 5) ((,) <$> genTyped <*> genWords))
            cover 20 "a comma in an answer" (any (Text.elem ',' . snd) typed)
            cover 20 "several answers" (length typed > 1)
            fmap
                (map answerText . toList)
                ( splitAnswers
                    (Text.intercalate ", " [to <> " " <> said | (to, said) <- toList typed])
                )
                === Right (toList typed)
  where
    readyIn members = [(root.state.run, pr.url) | (root, pr) <- readyPrs members]
    r1 = Root (runId "r1") EngineerFlow Nothing
    inRepo = start {Event.repo = Just repo}
    byCaller = start {Event.principal = ByCaller OwnPr}
    childIn place = engineerFrom childLead {Event.repo = Just place} "c1" []
    answered qid decider =
        led
            "r1"
            inRepo
            [ Asked (Asking (questionOf qid "Which?") (StateName "context") Itself) mempty
            , Forwarded qid TheUser
            , answerOf qid decider
            ]
    relayed qid n =
        Relayed
            (Root (runId "r1") EngineerFlow (Just repo))
            (Just leader)
            (questionOf qid "Which?")
            n
            (at n)
            n
    about = Instructed (ruleAbout (QId run 2) (Chose "B") "K2 B") Nothing
    stillThere root = QId run 2 `elem` map (.question.qid) (unmoved (rootOf root))
    hook = Hook (Digest "d")
    outcome = stepTook GapsDone
    span' = leadSpawn (AgentRole "fixer")
    inboxItems = Chief.ItemKey (Digest "0123456789abcdef") :| []
    idle :: [(Text, Member -> Member)]
    idle =
        [ ("a harness start", by' Cli (LineageGen.sessionBy (ByHarness Resumed)))
        , ("a resume", by' Cli (LineageGen.sessionBy (ByInit Nothing)))
        , ("a restart", by' Cli Restarted)
        , ("a move", by' Cli (WorktreeMoved (absolutePath "/w") Nothing))
        , ("chief's revive", by' Cli (SelfResumed Revived))
        ,
            ( "a print of chief's watch"
            , by'
                Cli
                ( Chief
                    (Chief.ItemsShown ((\key -> Chief.Shown key [] Nothing Nothing) <$> inboxItems))
                )
            )
        ,
            ( "chief's act on another agent"
            , by' Cli (Chief (Chief.Acted Chief.Told inboxItems))
            )
        , ("a reopen", by' Cli (Reopened "go on"))
        ,
            ( "chief's close, then a reopen"
            , LineageGen.logging leadSession (Reopened "chief revived it") . closedByChief
            )
        , ("a void", by' Cli (Voided 1 "a typo"))
        , ("a wake", by' Cli (Observed (WakeArmed (Quiet 1800))))
        , ("a refusal", by' Cli (Refused (Note (RefusalCode "barred") "no" "do")))
        ,
            ( "an instruction"
            , by'
                Cli
                (Instructed (Instruction RuleInstruction (verbatim "x") Nothing) Nothing)
            )
        , ("another relayed answer", by' Cli (answerOf (QId run 3) byChief))
        , ("another run's gap sweep", by' Cli (GapSourced 1 minBound))
        , ("a need closed", by' Cli (UserNeededDone 1 Nothing))
        , ("a worker's hand-back by the hook", by' hook (saidReady one))
        , ("an outcome by the hook", by' hook outcome)
        ]
    working :: [(Text, Member -> Member)]
    working =
        [ ("an outcome", by' Cli outcome)
        , ("a note", by' Cli note)
        , ("a hand-back recorded", by' Cli (saidReady one))
        , ("an answer in its session", by' Cli (answerOf (QId run 3) InAgentSession))
        , ("a spawn, which a hook logs", by' hook span')
        , ("a note voided since", by' Cli (Voided 5 "a typo") . by' Cli note)
        ]

repo :: Repo
repo = Repo "acme" "kategory"

-- | The session 'led' binds.
leader :: Lead
leader = Lead leadSession (Just leadTranscript)

-- | 'LineageGen.led', every line by the session that leads the run.
led :: Text -> Start -> [Event] -> Member
led name from = LineageGen.led (runId name) from . map (leader.session,)

questionOf :: QId -> Text -> Question
questionOf qid = Question qid Pick . oneLine

asks :: Natural -> Text -> Event
asks n text =
    Asked (Asking (questionOf (QId run n) text) (StateName "context") Itself) mempty

forwardedTo :: Above -> Natural -> Text -> [Event]
forwardedTo above n text = [asks n text, Forwarded (QId run n) above]

forTheUser :: Natural -> Text -> [Event]
forTheUser = forwardedTo TheUser

byUser, byChief :: Decider
byUser = UserSaid (verbatim "K2 A")
byChief = provenBy "A" (InstructedLine 3)

answerOf :: QId -> Decider -> Event
answerOf qid = Answered qid (Chose "A") TheUser

{- | The run with one more line of its lead's session, by this writer. It only
joins the log: most events need a state of their own to fold.
-}
by' :: Source -> Event -> Member -> Member
by' source event root = Read lineage {logged = lineage.logged <> pure added}
  where
    lineage = rootOf root
    line' = lineOf run (fromIntegral (length lineage.logged)) event
    added = (inSession leadSession line') {source = source}

answerText :: TypedAnswer -> (Text, Text)
answerText answer = (typedText answer.to, verbatimText answer.words)

faultText :: SplitFault -> Text
faultText = \case
    NoQuestion word -> "no question: " <> word
    NoAnswer before to ->
        "no answer: " <> typedText to <> foldMap ((" after " <>) . typedText) before

genTyped :: Gen Text
genTyped = Gen.element ["K52", "N7", "X1", "r1:7", "c1:12"]

-- | An answer's words, with codes and commas, but no code right after a comma.
genWords :: Gen Text
genWords =
    Text.unwords
        <$> Gen.list
            (Range.linear 1 5)
            (Gen.element ["A", "use", "3", "yes, but", "not N7 or"])

codeOf :: OpenQuestion -> Code
codeOf open = questionCode open.root open.question.qid

numberOf :: OpenQuestion -> Natural
numberOf open = case open.question.qid of QId _ n -> n

-- | An open question and its code's letter, from few enough repos and numbers to share codes.
genQuestion :: Gen (Char, OpenQuestion)
genQuestion = do
    (letter, place) <-
        Gen.element
            [ ('K', Just repo)
            , ('K', Just (Repo "acme" "Kit"))
            , ('I', Just (Repo "acme" "10-ivy"))
            , ('X', Nothing)
            ]
    asker <- runId <$> Gen.element ["r1", "r2", "r3"]
    number <- Gen.integral (Range.constant 1 3)
    pure (letter, openQuestion (QId asker number) place)

-- | A code, near one or junk.
genCodeLike :: Gen Text
genCodeLike =
    Gen.choice
        [ Text.cons
            <$> Gen.element ['k', 'K', 'ß']
            <*> Gen.text (Range.linear 0 3) (Gen.element ['0', '1', '2', '3', '٣', ' '])
        , Text.cons <$> Gen.alpha <*> (tshow <$> Gen.int (Range.linear 1 999))
        , Gen.text (Range.linear 0 6) Gen.unicode
        ]
