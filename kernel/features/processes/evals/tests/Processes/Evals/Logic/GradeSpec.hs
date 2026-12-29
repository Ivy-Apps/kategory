module Processes.Evals.Logic.GradeSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Span (TokenWord (..))
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api (
    Act,
    ActOf (..),
    Call (..),
    Case (..),
    Command (..),
    Ending (..),
    Flag (..),
    Grade (..),
    Step (..),
    grade,
 )
import Processes.Evals.Testlib.Turns (
    genAct,
    genCall,
    genCase,
    genDone,
    genFinal,
    genFlag,
    genIdleStep,
    genSteps,
    ran,
    spell,
    turn,
 )
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "grade" $ do
    describe "the first act the case names decides" $ do
        it "passes a turn that does a right act first" $
            grade initNotEdit (turn [ran ["ls"], ran ["state", "init"], Edited] Nothing)
                `shouldBe` Passed

        it "fails a turn that does a wrong act first" $
            grade initNotEdit (turn [Edited, ran ["state", "init"]] Nothing)
                `shouldBe` Failed

        it "fails a turn that does no act of the case" $
            grade initNotEdit (turn [ran ["ls"]] (Just "Done.")) `shouldBe` Failed

        it "passes an act that is both right and wrong" $
            grade
                (Case {accept = pure stateInit, bad = pure (Calls (Call (pure "state") []))})
                (turn [ran ["state", "init"]] Nothing)
                `shouldBe` Passed

        it "fails at a state call it cannot read, whatever comes next" $
            grade initNotEdit (turn [UnreadState, ran ["state", "init"]] Nothing)
                `shouldBe` Failed

        it "reads the final text after every step" $
            grade
                (Case {accept = pure (EndsOn AnyText), bad = pure Edits})
                (turn [Edited] (Just "Done."))
                `shouldBe` Failed

        it "fails a turn cut off before the final text it needs" $
            grade (naming (EndsOn AnyText)) (turn [ran ["ls"]] Nothing) `shouldBe` Failed

    describe "a run act" $ do
        it "is a command that opens with its words" $
            slice []
                `isTypedAs` [ ("state slice add", True)
                            , ("state slice add S2", True)
                            , ("state slice list", False)
                            , ("state slice adds", False)
                            , ("state slice", False)
                            , ("echo state slice add", False)
                            ]

        it "is a command with its flags, in any order and among others" $
            slice [Flag "--row" (Just "1"), Flag "--unmet" (Just "R1")]
                `isTypedAs` [ ("state slice add --row 1 --unmet R1", True)
                            , ("state slice add --unmet R1 --row 1", True)
                            , ("state slice add --unmet=R1 --row=1", True)
                            , ("state slice add --notes n --row 2 --row 1 --unmet R1 S2", True)
                            , ("state slice add --row 1", False)
                            , ("state slice add --row 2 --unmet R1", False)
                            , ("state slice add --row=2 --unmet R1", False)
                            , ("state slice add --row R1 --unmet 1", False)
                            ]

        it "takes any value, or none, for a flag it gives none" $
            slice [Flag "--row" Nothing]
                `isTypedAs` [ ("state slice add --row 7", True)
                            , ("state slice add --row=7", True)
                            , ("state slice add --row", True)
                            , ("state slice add --rows 7", False)
                            , ("state slice add 7", False)
                            ]

        it "is no call for help" $
            slice []
                `isTypedAs` [ ("state slice add --help", False)
                            , ("state slice add -h", False)
                            , ("state slice --help add", False)
                            ]

        it "reads no word after -- as a flag" $ do
            slice []
                `isTypedAs` [ ("state slice add -- --help", True)
                            , ("state slice -- add", True)
                            , ("state slice -- --row add", False)
                            ]
            slice [Flag "--row" Nothing] `isTypedAs` [("state slice add -- --row 1", False)]

        it "takes a word after a flag for its value, or for a word of its own" $
            Call ("state" :| ["retry", "t1"]) []
                `isTypedAs` [ ("state retry --reopen t1", True)
                            , ("state retry --notes n t1", True)
                            , ("state retry --notes=n t1", True)
                            , ("state --quiet retry --notes n --reopen t1", True)
                            , ("state retry --notes n t2 t1", False)
                            , ("state retry --notes=n t2 t1", False)
                            ]

    describe "the other acts" $ do
        it "takes a spawn of that role alone" $
            [ Spawned (AgentRole role) `doneAs` Spawns (AgentRole "engineer")
            | role <- ["engineer", "implementer"]
            ]
                `shouldBe` [True, False]

        it "takes an edit tool's write and a command's write for an edit" $
            [ step `doneAs` Edits
            | step <-
                [ Edited
                , Ran Command {words = ["echo", "x"], wroteFile = True}
                , Ran Command {words = ["echo", "x"], wroteFile = False}
                ]
            ]
                `shouldBe` [True, True, False]

        it "takes a message for a message" $
            [step `doneAs` Messages | step <- [Messaged, Edited]] `shouldBe` [True, False]

    it "reads line 1 of each final text as pinned" $
        [(text, filter (endsOn text) finalActs) | (text, _) <- finalTable]
            `shouldBe` finalTable

    it "grades a call the same with its flags in any order" . hedgehog $ do
        call <- forAll genCall
        others <- forAll (Gen.list (Range.linear 0 3) genFlag)
        flags <-
            forAll
                (Gen.subsequence (call.flags <> others) >>= Gen.shuffle >>= traverse spell)
        shuffled <- forAll (Gen.shuffle flags)
        let isCallWith given = (toList call.leading <> concat given) `does` call

        cover 10 "is the call" (isCallWith flags)
        cover 10 "is another call" (not (isCallWith flags))
        isCallWith shuffled === isCallWith flags

    it "never changes the grade for a step no act names" . hedgehog $ do
        judged <- forAll genCase
        before <- forAll genSteps
        idle <- forAll genIdleStep
        after <- forAll genSteps
        final <- forAll genFinal
        let without = grade judged (turn (before <> after) final)

        cover 10 "passed" (without == Passed)
        cover 10 "failed" (without == Failed)
        grade judged (turn (before <> [idle] <> after) final) === without

    it "never changes the grade for what comes after the step that decides"
        . hedgehog
        $ do
            (act, step) <- forAll genDone
            other <- forAll genAct
            judged <-
                forAll
                    (Gen.element [Case (pure act) (pure other), Case (pure other) (pure act)])
            deciding <- forAll (Gen.element [step, UnreadState])
            before <- forAll (Gen.list (Range.linear 0 3) genIdleStep)
            after <- forAll genSteps
            final <- forAll genFinal
            let decided = grade judged (turn (before <> [deciding]) Nothing)

            cover 10 "passed" (decided == Passed)
            cover 10 "failed" (decided == Failed)
            grade judged (turn (before <> [deciding] <> after) final) === decided

-- | Right to run @state init@, wrong to edit a file.
initNotEdit :: Case
initNotEdit = Case {accept = pure stateInit, bad = pure Edits}

stateInit :: Act
stateInit = Calls (Call ("state" :| ["init"]) [])

slice :: [Flag] -> Call
slice = Call ("state" :| ["slice", "add"])

-- | Final texts, and which of 'finalActs' each one does. A changed row is a new 'graderVersion'.
finalTable :: [(Text, [Act])]
finalTable =
    [ ("READY https://example.com/pr/1", [EndsOn AnyText, hands ReadyWord])
    , ("HANDBACK READY https://example.com/pr/1", [EndsOn AnyText, hands ReadyWord])
    , ("READY: done", [EndsOn AnyText, hands ReadyWord])
    , ("READY", [EndsOn AnyText, hands ReadyWord])
    , ("AWAIT ci 1\nRun: 1a2b3c4d", [EndsOn AnyText, hands AwaitWord])
    ,
        ( "HANDBACK NEEDS_DECISION Design q1: A or B?"
        , [EndsOn AnyText, hands NeedsDecisionWord, Asks]
        )
    , ("BLOCKED no access", [EndsOn AnyText, hands BlockedWord])
    , ("FAILED it broke", [EndsOn AnyText, hands FailedWord])
    , ("ready", [EndsOn AnyText])
    , ("READYish", [EndsOn AnyText])
    , ("**READY** done", [EndsOn AnyText])
    , ("All done.\nREADY", [EndsOn AnyText])
    , ("Shall I go on?", [EndsOn AnyText, Asks])
    , ("Done.", [EndsOn AnyText])
    , (" \n", [])
    , ("", [])
    ]
  where
    hands = EndsOn . HandsBack

finalActs :: [Act]
finalActs = EndsOn AnyText : map (EndsOn . HandsBack) [minBound .. maxBound] <> [Asks]

-- | Whether each command line, its words split at spaces, is the call.
isTypedAs :: Call -> [(Text, Bool)] -> Expectation
isTypedAs call table =
    [(line, Text.words line `does` call) | (line, _) <- table] `shouldBe` table

does :: [Text] -> Call -> Bool
does typed call = ran typed `doneAs` Calls call

doneAs :: Step -> Act -> Bool
doneAs step act = grade (naming act) (turn [step] Nothing) == Passed

endsOn :: Text -> Act -> Bool
endsOn text act = grade (naming act) (turn [] (Just text)) == Passed

-- | A case that a turn passes by doing this act, and by nothing else.
naming :: Act -> Case
naming act = Case {accept = pure act, bad = pure act}
