-- | What a user's root runs wait on or claim, and the codes that name their questions.
module State.Protocol.WaitingSpec (spec) where

import Data.Char (isAscii)
import Data.Foldable (toList)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, nominalDay)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Protocol.Lineage (Lineage (..), Member (..))
import State.Protocol.LineageGen (
    engineer,
    engineerFrom,
    finished,
    later,
    leadSession,
    leadTranscript,
    note,
    onRound,
    one,
    ready,
    rootOf,
    saidReady,
    sessionEnd,
    spawned,
    stopped,
    tenX,
 )
import State.Protocol.LineageGen qualified as LineageGen
import State.Protocol.Waiting
import State.Review.Verification (Quote (..))
import State.Run.Ask (Above (..), Kind (Pick), QId (..), Question (..), qidText)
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
    run,
    runId,
    start,
    titled,
    verbatim,
 )
import State.Run.Observation (Observation (WakeArmed), Quiet (..))
import State.Run.RunGen (childLead, leadSpawn, refTo)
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
                (codeText . codeOf . asked (QId run 52))
                [ Just (Repo "acme" "kategory")
                , Just (Repo "acme" "10-ivy")
                , Just (Repo "acme" "42")
                , Nothing
                ]
                `shouldBe` ["K52", "I52", "X52", "X52"]

        it "parses back from its text, in any case" . hedgehog $ do
            code <- codeOf . snd <$> forAll genQuestion
            map (parseCode . ($ codeText code)) [id, Text.toLower]
                === [Just code, Just code]

        it "parses no text but its own spelling, in any case" . hedgehog $ do
            raw <- forAll genCodeLike
            let parsed = parseCode raw
            cover 5 "a code" (isJust parsed)
            cover 20 "no code" (isNothing parsed)
            assert
                (all (\code -> Text.all isAscii raw && codeText code == Text.toUpper raw) parsed)

        it "names its question alone, or with every other one that shares it" . hedgehog $ do
            drawn <- forAll (Gen.list (Range.constant 1 7) genQuestion)
            (letter, picked) <- forAll (Gen.element drawn)
            let sharing =
                    [ open
                    | (other, open) <- drawn
                    , (other, numberOf open) == (letter, numberOf picked)
                    ]
            cover 10 "shared" (length sharing > 1)
            cover 10 "alone" (length sharing == 1)
            named (codeOf picked) (map snd drawn) === sharing

    describe "openQuestions" $ do
        it "names the root run, its session and transcript, and when it was asked" $
            openQuestions (rootOf (led "r1" inRepo (forTheUser 2 "Which?")))
                `shouldBe` [ OpenQuestion
                                { root = Root (runId "r1") EngineerFlow (Just repo)
                                , lead = Just leader
                                , question = questionOf (QId run 2) "Which?"
                                , due = DueNow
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

    describe "report" $ do
        it "lists the questions of every root, oldest first" $
            [ open.question.qid
            | QuestionRow open <-
                ( reported
                    [ led "r1" start (note : forTheUser 5 "Later?")
                    , led "r2" start (forTheUser 4 "First?")
                    ]
                ).rows
            ]
                `shouldBe` [QId run 4, QId run 5]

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
              | QuestionRow open <-
                    (reported [holding [child] (led "r1" start (asking TheUser 0 own)), child]).rows
              ]
                === [QId run (fromIntegral n) | n <- [1 .. own]]

        it "lists a PR handed over, and a run over whose session is open" $
            map
                (rowsOf . pure)
                [ led "r1" start (ready one)
                , led "r1" start (ready one <> finished)
                , led "r1" start [stopped]
                ]
                `shouldBe` [ [PrRow r1 Live one]
                           ,
                               [ PrRow r1 (Over EndFinished (at 6)) one
                               , OverRow r1 (Just leader) EndFinished (at 6)
                               ]
                           , [OverRow r1 (Just leader) EndStopped (at 2)]
                           ]

        it "keeps only the PR of a finished run whose session ended" $
            rowsOf [led "r1" start (ready one <> finished <> [sessionEnd])]
                `shouldBe` [PrRow r1 (Over EndFinished (at 6)) one]

        it "lists no run over whose session leads a run that goes on" $
            rowsOf [led "r1" start [stopped], led "r2" start []] `shouldBe` []

        it "still lists one that left a child run of the same session unfinished" $
            rowsOf [holding [led "c1" childLead []] (led "r1" start [stopped])]
                `shouldBe` [OverRow r1 (Just leader) EndStopped (at 2)]

        it
            "lists no run over whose session ended in another run, unless it was resumed since"
            $ [ [ root.run
                | OverRow root _ _ _ <-
                    rowsOf [led "r1" start first, led "r2" start (stopped : next)]
                ]
              | (first, next) <-
                    [ ([stopped], [sessionEnd])
                    , ([stopped, sessionEnd], [note, note])
                    ]
              ]
                `shouldBe` [[], [runId "r1", runId "r2"]]

        it "lists a PR several roots hold once, for the one that moved last" $
            rowsOf [engineer "r1" (ready one), later 1 (onRound "r2" one (ready one))]
                `shouldBe` [PrRow (Root (runId "r2") EngineerFlow Nothing) Live one]

        it "lists a PR handed over that a round stopped later left" $
            rowsOf [engineer "r1" (ready one), later 10 (onRound "r2" one [stopped])]
                `shouldBe` [ PrRow (Root (runId "r2") EngineerFlow Nothing) (Over EndStopped (at 11)) one
                           , OverRow (Root (runId "r2") EngineerFlow Nothing) Nothing EndStopped (at 11)
                           ]

        it "lists no PR another root logged merged, nor one a live round works on" $
            map
                rowsOf
                [
                    [ tenX [TaskMoved (refTo "t1") (Event.Merged one)] []
                    , onRound "r2" one (ready one)
                    ]
                , [engineer "r1" (ready one), later 10 (onRound "r2" one [])]
                , [later 10 (engineer "r1" (ready one)), onRound "r2" one []]
                ]
                `shouldBe` [[], [], []]

        it "takes the repo its children agree on when the root has none" $
            [ [ root.repo
              | PrRow root _ _ <- rowsOf [holding children (led "r1" start (ready one))]
              ]
            | children <-
                [ [childIn repo, childIn (Repo "Acme" "Kategory"), engineer "c3" []]
                , [childIn repo, childIn (Repo "acme" "ivy")]
                ]
            ]
                `shouldBe` [[Just repo], [Nothing]]

        it "takes the repo a run is in, not the one of a voided move" $
            [ root.repo
            | PrRow root _ _ <-
                rowsOf
                    [ led
                        "r1"
                        inRepo
                        ( [ WorktreeMoved (absolutePath "/w") (Just (Repo "acme" "ivy"))
                          , Voided 2 "the wrong worktree"
                          ]
                            <> ready one
                        )
                    ]
            ]
                `shouldBe` [Just repo]

        it "counts a root silent past 30 minutes, not at them" $
            [ (report (after 1 wait) [led "r1" start []]).silent
            | wait <- [30 * 60, 30 * 60 + 1]
            ]
                `shouldBe` [0, 1]

        it "counts no root silent whose child works, that waits on the user or is over" $
            map
                (\(last', root) -> (report (after last' (30 * 60 + 1)) [root]).silent)
                [ (1, holding [engineer "c1" [note, note]] (led "r1" start []))
                , (3, led "r1" start (forTheUser 2 "Which?"))
                , (2, led "r1" start [stopped])
                ]
                `shouldBe` [0, 0, 0]

        it
            "counts no root silent whose child still runs and cannot be read, only one handed back"
            $ [ (report (after last' (30 * 60 + 1)) [tenX events [Unread (runId "c1")]]).silent
              | (last', events) <- [(4, [spawned]), (5, [spawned, saidReady one])]
              ]
                `shouldBe` [0, 1]

        it "counts each run it cannot read, a root and a child of one" $
            ( reported
                [Unread (runId "r1"), holding [Unread (runId "c1")] (led "r2" start [])]
            ).unreadable
                `shouldBe` 2

        it "says nothing of a run its caller started" $
            reported
                [holding [Unread (runId "c1")] (led "r1" byCaller (ready one <> finished))]
                `shouldBe` Report [] 0 0 0

    describe "an answer through chief" $ do
        it "is a row of the root run, by who decided it, a child's question too" $
            map
                (rowsOf . pure)
                [ answered (QId run 2) byUser
                , answered (QId run 2) byChief
                , answered (QId (runId "c1") 9) byUser
                , answered (QId run 2) InAgentSession
                ]
                `shouldBe` [ [UnmovedRow (relayed (QId run 2) ByTheUser 4)]
                           , [UnmovedRow (relayed (QId run 2) ByChief 4)]
                           , [UnmovedRow (relayed (QId (runId "c1") 9) ByTheUser 4)]
                           , []
                           ]

        it "is one row per question, by its newest decision" $
            rowsOf
                [ led
                    "r1"
                    inRepo
                    ( forTheUser 2 "Which?"
                        <> [ answerOf (QId run 2) byChief
                           , Voided 4 "the user answered it"
                           , answerOf (QId run 2) byUser
                           , Instructed
                                ( Instruction
                                    RuleInstruction
                                    (verbatim "K2 B")
                                    (Just (About (QId run 2) (Chose "B")))
                                )
                                Nothing
                           ]
                    )
                ]
                `shouldBe` [UnmovedRow (relayed (QId run 2) ByTheUser 7)]

        it "is no row of a run over, nor of a caller's" $
            map
                (\root -> [row | row@(UnmovedRow _) <- rowsOf [root]])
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
            $ [ ( length [() | QuestionRow _ <- shown]
                , length shown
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
              , let shown = rowsOf [Read root]
              ]
                `shouldBe` replicate 2 (1, 1, [QId run 2])

        it "keeps its row on a line that does not show its agent at work" $
            [ (name, stillThere (line' (answered (QId run 2) byUser)))
            | (name, line') <- idle
            ]
                `shouldBe` [(name, True) | (name, _) <- idle]

        it "loses its row once its agent works, a voided act too, but stays askable" $
            [ (name, stillThere root, map (.question.qid) (askable (rootOf root)))
            | (name, line') <- working
            , let root = line' (answered (QId run 2) byUser)
            ]
                `shouldBe` [(name, False, [QId run 2]) | (name, _) <- working]

        it "keeps the same rows however late it is" . hedgehog $ do
            wait <- forAll (Gen.integral (Range.linear 0 (100 * 86400)))
            let root = answered (QId run 2) byUser
                shown =
                    recent (after 4 (fromInteger wait)) (report (after 4 (fromInteger wait)) [root])
            cover 20 "past the silent limit" (wait > 30 * 60)
            (shown.rows, shown.silent) === (rowsOf [root], 0)

        it "counts its run silent again once its agent worked and stopped logging" $
            (report (after 5 (30 * 60 + 1)) [by' Cli note (answered (QId run 2) byUser)]).silent
                `shouldBe` 1

    describe "splitAnswers" $ do
        it "gives each question its own answer, by a code or a full id" $
            map
                (fmap (map typedText . toList) . splitAnswers)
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
                           , "no answer: N7"
                           , "no answer: K52"
                           ]

        it "splits what it joins, and loses no word" . hedgehog $ do
            typed <-
                forAll (Gen.nonEmpty (Range.linear 1 5) ((,) <$> genTyped <*> genWords))
            cover 20 "a comma in an answer" (any (Text.elem ',' . snd) typed)
            cover 20 "several answers" (length typed > 1)
            fmap
                (map typedText . toList)
                ( splitAnswers
                    (Text.intercalate ", " [to <> " " <> said | (to, said) <- toList typed])
                )
                === Right (toList typed)

    describe "recent" $ do
        it
            "leaves out the rows of a run over for more than 14 days, not at them, and counts it once"
            $ [ (length shown.rows, shown.older)
              | wait <- [14 * nominalDay, 14 * nominalDay + 1]
              , let now = after 6 wait
              , let shown = recent now (report now [led "r1" start (ready one <> finished)])
              ]
                `shouldBe` [(2, 0), (0, 1)]

        it "counts the days from the stop, not from a later note" $
            let now = after 2 (14 * nominalDay + 1)
             in (recent now (report now [led "r1" start [stopped, note]])).older `shouldBe` 1

        it "keeps an old question, and an old PR of a run that goes on" $
            let now = after 0 (100 * nominalDay)
                full =
                    report now [led "r1" start (forTheUser 2 "Which?"), led "r2" start (ready one)]
             in recent now full `shouldBe` full

        it "is what leaves old rows out: the report alone keeps them" $
            length (report (after 0 (100 * nominalDay)) [led "r1" start [stopped]]).rows
                `shouldBe` 1
  where
    reported = report (at 10)
    rowsOf = (.rows) . reported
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
    relayed qid by n =
        Relayed
            (Root (runId "r1") EngineerFlow (Just repo))
            (Just leader)
            (questionOf qid "Which?")
            by
            n
            (at n)
    about =
        Instructed
            ( Instruction
                RuleInstruction
                (verbatim "K2 B")
                (Just (About (QId run 2) (Chose "B")))
            )
            Nothing
    stillThere root = QId run 2 `elem` [unread.question.qid | UnmovedRow unread <- rowsOf [root]]
    hook = Hook (Digest "d")
    outcome = stepTook GapsDone
    span' = leadSpawn (AgentRole "fixer")
    idle :: [(Text, Member -> Member)]
    idle =
        [ ("a harness start", by' Cli (LineageGen.sessionBy (ByHarness Resumed)))
        , ("a resume", by' Cli (LineageGen.sessionBy (ByInit Nothing)))
        , ("a restart", by' Cli Restarted)
        , ("a move", by' Cli (WorktreeMoved (absolutePath "/w") Nothing))
        , ("a reopen", by' Cli (Reopened "go on"))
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

holding :: [Member] -> Member -> Member
holding children = Read . (\lineage -> lineage {children}) . rootOf

-- | When the line at this seq was logged.
at :: Natural -> UTCTime
at n = (lineOf run n (Started start)).ts

after :: Natural -> NominalDiffTime -> UTCTime
after n wait = addUTCTime wait (at n)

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
byChief = ByProof (Proof (runId "f1") (InstructedLine 3) (Quote (titled "A")) 17)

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

typedText :: TypedAnswer -> (Text, Text)
typedText answer = (toText answer.to, answer.words)

toText :: Typed -> Text
toText = \case
    TypedCode code -> codeText code
    TypedQId qid -> qidText qid

faultText :: SplitFault -> Text
faultText = \case
    NoQuestion word -> "no question: " <> word
    NoAnswer to -> "no answer: " <> toText to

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
    pure (letter, asked (QId asker number) place)

-- | An open question with this id, its root run in this repo.
asked :: QId -> Maybe Repo -> OpenQuestion
asked qid@(QId asker number) place =
    OpenQuestion
        { root = Root asker EngineerFlow place
        , lead = Nothing
        , question = questionOf qid "Which?"
        , due = DueNow
        , askedAt = at number
        }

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
