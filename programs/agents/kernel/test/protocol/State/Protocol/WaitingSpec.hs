-- | What a user's root runs wait on or claim, and the codes that name their questions.
module State.Protocol.WaitingSpec (spec) where

import Data.Char (isAscii)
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
import State.Protocol.Waiting hiding (rootOf)
import State.Run.Ask (Above (..), Kind (Pick), QId (..), Question (..))
import State.Run.Event hiding (Resumed, Url)
import State.Run.Event qualified as Event (
    Start (..),
    TaskState (Merged),
 )
import State.Run.EventGen (absolutePath, lineOf, oneLine, run, runId, start)
import State.Run.RunGen (childLead, refTo)
import State.Show (tshow)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Waiting" $ do
    describe "a code" $ do
        it "takes the first letter of the repo's name, X when there is none" $
            map
                (codeText . questionCode . asked (QId run 52))
                [ Just (Repo "acme" "kategory")
                , Just (Repo "acme" "10-ivy")
                , Just (Repo "acme" "42")
                , Nothing
                ]
                `shouldBe` ["K52", "I52", "X52", "X52"]

        it "parses back from its text, in any case" . hedgehog $ do
            code <- questionCode . snd <$> forAll genQuestion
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
            named (questionCode picked) (map snd drawn) === sharing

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
