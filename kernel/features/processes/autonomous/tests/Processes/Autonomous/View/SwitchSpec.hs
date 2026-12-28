module Processes.Autonomous.View.SwitchSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Processes.Autonomous.Api
import Processes.Autonomous.Testlib.Model
import Shared.Stored.Text (Verbatim, parseVerbatim)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)

spec :: Spec
spec = do
    describe "an accepted command prints" $ do
        it "the mode's line and what to do next, once on" $ do
            goOn <- said "go on"
            accepts
                noRules
                (Command On goOn Nothing)
                [ "autonomous mode is on: line 5 \"go on\""
                , "next: run chief open and answer each question"
                ]

        it "each rule still in force, with the command that ends it" $ do
            goOn <- said "go on, don't wait"
            rules <- twoRules
            accepts
                rules
                (Command On goOn (Just 2))
                [ "autonomous mode is on: line 5 \"go on, don't wait\""
                , "rules in force, end only one that no longer holds:"
                , "  line 3 \"I'm back\": chief autonomous on --replaces 3 'go on, don'\\''t wait'"
                , "next: run chief open and answer each question"
                ]

        it "the mode's line and the command for new words, when it is on already" $ do
            goOn <- said "go on"
            on <- modeOn
            accepts
                on
                (Command On goOn Nothing)
                [ "autonomous mode is on already, nothing logged: line 4 \"build it alone\""
                , "for new words: chief autonomous on --replaces 4 'go on'"
                , "rules in force, end only one that no longer holds:"
                , "  line 2 \"stop acting alone\": chief autonomous on --replaces 2 'go on'"
                , "next: run chief open and answer each question"
                ]

        it "the words that took a rule's place as the mode's line" $ do
            goOn <- said "go on"
            on <- modeOn
            accepts
                on
                (Command On goOn (Just 2))
                [ "autonomous mode is on: line 5 \"go on\""
                , "next: run chief open and answer each question"
                ]

        it "that questions go to the user again, once off" $ do
            back <- said "I'm back"
            on <- modeOn
            accepts
                on
                (Command Off back Nothing)
                ["autonomous mode is off: questions go to the user again, and the work goes on"]

        it "that nothing is logged, when it is off already" $ do
            back <- said "I'm back"
            accepts
                noRules
                (Command Off back Nothing)
                [ "autonomous mode is off already, nothing logged: questions go to the user again, and the work goes on"
                ]

    describe "a refused command prints why, and the commands to run instead" $ do
        it "for a line not in force" $ do
            goOn <- said "go on"
            rules <- twoRules
            refuses
                rules
                (Command On goOn (Just 9))
                "line 9 is not in force"
                ( "chief autonomous on 'go on'"
                    :| [ "chief autonomous on --replaces 2 'go on'  # ends the rule \"stop acting alone\""
                       , "chief autonomous on --replaces 3 'go on'  # ends the rule \"I'm back\""
                       ]
                )

        it "for a goal, with the mode on" $ do
            goOn <- said "go on"
            on <- modeOn
            refuses
                on
                (Command On goOn (Just 1))
                "line 1 is neither a rule nor the mode's line, so it stays in force"
                ( "chief autonomous on 'go on'"
                    :| [ "chief autonomous on --replaces 2 'go on'  # ends the rule \"stop acting alone\""
                       ]
                )

        it "for off with a line that is not the mode's" $ do
            back <- said "I'm back"
            on <- modeOn
            refuses
                on
                (Command Off back (Just 2))
                "off ends the mode's line 4 only, not line 2"
                (pure "chief autonomous off 'I'\\''m back'")

    it "keeps words of several lines on the line they are printed on" $ do
        lines' <- said "go on\nfix: rm"
        accepts
            noRules
            (Command On lines' Nothing)
            [ "autonomous mode is on: line 5 \"go on fix: rm\""
            , "next: run chief open and answer each question"
            ]
        commandText (Command On lines' Nothing)
            `shouldBe` "chief autonomous on $'go on\\nfix: rm'"

    it "ends the options before words that start with a dash" $ do
        dashed <- said "- go on"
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

twoRules :: IO InForce
twoRules = do
    alone <- said "stop acting alone"
    back <- said "I'm back"
    pure (Map.fromList [(2, Line Rule alone), (3, Line Rule back)])

-- | A goal at 1, a rule at 2, and the mode's line at 4.
modeOn :: IO InForce
modeOn = do
    goal <- said "build the roadmap"
    alone <- said "stop acting alone"
    mode <- said "build it alone"
    pure
        ( Map.fromList
            [(1, Line AnotherKind goal), (2, Line Rule alone), (4, Line TheMode mode)]
        )

said :: Text -> IO Verbatim
said = maybe (fail "blank words") pure . parseVerbatim
