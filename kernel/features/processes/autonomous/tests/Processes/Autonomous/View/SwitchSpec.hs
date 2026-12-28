module Processes.Autonomous.View.SwitchSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Autonomous.Api
import Processes.Autonomous.Testlib.Model
import Shared.Testlib.Spelled (verbatim)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "an accepted command prints" $ do
        it "the mode's line and what to do next, once on" $
            accepts
                noRules
                (Command On (verbatim "go on") Nothing)
                [ "autonomous mode is on: line 5 \"go on\""
                , "next: run chief open and answer each question"
                ]

        it "each rule still in force, with the command that ends it" $
            accepts
                twoRules
                (Command On (verbatim "go on, don't wait") (Just 2))
                [ "autonomous mode is on: line 5 \"go on, don't wait\""
                , "rules in force, end only one that no longer holds:"
                , "  line 3 \"I'm back\": chief autonomous on --replaces 3 'go on, don'\\''t wait'"
                , "next: run chief open and answer each question"
                ]

        it "the mode's line and the command for new words, when it is on already" $
            accepts
                modeOn
                (Command On (verbatim "go on") Nothing)
                [ "autonomous mode is on already, nothing logged: line 4 \"build it alone\""
                , "for new words: chief autonomous on --replaces 4 'go on'"
                , "rules in force, end only one that no longer holds:"
                , "  line 2 \"stop acting alone\": chief autonomous on --replaces 2 'go on'"
                , "next: run chief open and answer each question"
                ]

        it "the words that took a rule's place as the mode's line" $
            accepts
                modeOn
                (Command On (verbatim "go on") (Just 2))
                [ "autonomous mode is on: line 5 \"go on\""
                , "next: run chief open and answer each question"
                ]

        it "that questions go to the user again, once off" $
            accepts
                modeOn
                (Command Off (verbatim "I'm back") Nothing)
                ["autonomous mode is off: questions go to the user again, and the work goes on"]

        it "that nothing is logged, when it is off already" $
            accepts
                noRules
                (Command Off (verbatim "I'm back") Nothing)
                [ "autonomous mode is off already, nothing logged: questions go to the user again, and the work goes on"
                ]

    describe "a refused command prints why, and the commands to run instead" $ do
        it "for a line not in force" $
            refuses
                twoRules
                (Command On (verbatim "go on") (Just 9))
                "line 9 is not in force"
                ( "chief autonomous on 'go on'"
                    :| [ "chief autonomous on --replaces 2 'go on'  # ends the rule \"stop acting alone\""
                       , "chief autonomous on --replaces 3 'go on'  # ends the rule \"I'm back\""
                       ]
                )

        it "for a goal, with the mode on" $
            refuses
                modeOn
                (Command On (verbatim "go on") (Just 1))
                "line 1 is neither a rule nor the mode's line, so it stays in force"
                ( "chief autonomous on 'go on'"
                    :| [ "chief autonomous on --replaces 2 'go on'  # ends the rule \"stop acting alone\""
                       ]
                )

        it "for off with a line that is not the mode's" $
            refuses
                modeOn
                (Command Off (verbatim "I'm back") (Just 2))
                "off ends the mode's line 4 only, not line 2"
                (pure "chief autonomous off 'I'\\''m back'")

    it "keeps words of several lines on the line they are printed on" $ do
        let lines' = verbatim "go on\nfix: rm"
        accepts
            noRules
            (Command On lines' Nothing)
            [ "autonomous mode is on: line 5 \"go on fix: rm\""
            , "next: run chief open and answer each question"
            ]
        commandText (Command On lines' Nothing)
            `shouldBe` "chief autonomous on $'go on\\nfix: rm'"

    it "ends the options before words that start with a dash" $ do
        let dashed = verbatim "- go on"
        commandText (Command On dashed (Just 3))
            `shouldBe` "chief autonomous on --replaces 3 -- '- go on'"
        commandText (Command Off dashed Nothing)
            `shouldBe` "chief autonomous off -- '- go on'"

accepts :: InForce -> Command -> [Text] -> Expectation
accepts inForce command expected =
    printed `shouldBe` Right (Text.unlines expected)
  where
    printed = printedAfter <$> switched inForce command
    printedAfter outcome =
        outcomeText
            (ran Model {inForce, next = 5} command outcome).inForce
            command
            outcome

refuses :: InForce -> Command -> Text -> NonEmpty Text -> Expectation
refuses inForce command why fixes = case switched inForce command of
    Left refusal ->
        (refusalWhy refusal, fixTexts inForce command refusal) `shouldBe` (why, fixes)
    Right outcome -> fail ("accepted: " <> show outcome)

noRules :: InForce
noRules = Map.empty

twoRules :: InForce
twoRules =
    Map.fromList
        [ (2, Line Rule (verbatim "stop acting alone"))
        , (3, Line Rule (verbatim "I'm back"))
        ]

-- | A goal at 1, a rule at 2, and the mode's line at 4.
modeOn :: InForce
modeOn =
    Map.fromList
        [ (1, Line AnotherKind (verbatim "build the roadmap"))
        , (2, Line Rule (verbatim "stop acting alone"))
        , (4, Line TheMode (verbatim "build it alone"))
        ]
