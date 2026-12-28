module Processes.Autonomous.Logic.SwitchSpec (spec) where

import Control.Monad (void)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Hedgehog (
    Gen,
    PropertyT,
    annotateShow,
    assert,
    cover,
    evalEither,
    forAll,
    (===),
 )
import Hedgehog.Gen qualified as Gen
import Numeric.Natural (Natural)
import Processes.Autonomous.Api
import Processes.Autonomous.Testlib.Model
import Shared.Testlib.TextGen (genVerbatim)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the switch, after any commands and rules" $ do
        it "leaves at most one line of the mode in force" . hedgehog $ do
            model <- forAll genModel
            cover 20 "on" (isOn model)
            cover 20 "off" (not (isOn model))
            assert (Map.size (Map.filter ((== TheMode) . (.kind)) model.inForce) <= 1)

        it "has the mode on after on, and off after off, unless refused" . hedgehog $ do
            (model, command) <- forAll genTyped
            for_ (switched model.inForce command) $ \outcome ->
                isOn (ran model command outcome) === (command.turn == On)

        it "does no more when a command runs twice" . hedgehog $ do
            (model, command) <- forAll genTyped
            let once = stepped model (Typed command)
            cover 20 "logged" (once /= model)
            stepped once (Typed command) === once

        it "never ends a goal, a scope or a permission" . hedgehog $ do
            (model, command) <- forAll genTyped
            let others = Map.filter ((== AnotherKind) . (.kind)) . (.inForce)
            others (stepped model (Typed command)) === others model

        it "accepts every command that a refusal or an outcome offers" . hedgehog $ do
            (model, command) <- forAll genTyped
            case switched model.inForce command of
                Left refusal -> for_ (fixesOf model.inForce command refusal) (accepted model)
                Right outcome -> do
                    let after = ran model command outcome
                    for_ (Map.keys (rulesOf after.inForce)) $
                        accepted after . ending command.words
                    for_ (modeOf after.inForce) $
                        accepted after . ending command.words . fst

    describe "the switch, with the mode off" $ do
        it "logs the mode's line on on" . hedgehog $ do
            off <- forAll genOff
            words' <- forAll genVerbatim
            switched off.inForce (Command On words' Nothing) === Right (LogsMode Nothing)

        it "puts the mode's line in place of the rule on names" . hedgehog $ do
            off <- forAll genOff
            words' <- forAll genVerbatim
            for_ (Map.keys (rulesOf off.inForce)) $ \rule ->
                switched off.inForce (ending words' rule) === Right (LogsMode (Just rule))

        it "refuses on for a line not in force" . hedgehog $ do
            off <- forAll genOff
            words' <- forAll genVerbatim
            switched off.inForce (ending words' off.next) === Left (NotInForce off.next)

        it "logs nothing on off, whatever it names" . hedgehog $ do
            off <- forAll genOff
            command <- forAll genCommand
            switched off.inForce command {turn = Off} === Right AlreadyOff

    describe "the switch, with the mode on" $ do
        it "logs nothing on on, alone or for a line no longer in force" . hedgehog $ do
            (on, _) <- forAll genOn
            words' <- forAll genVerbatim
            switched on.inForce (Command On words' Nothing) === Right AlreadyOn
            switched on.inForce (ending words' on.next) === Right AlreadyOn

        it "gives the mode new words when on names its line" . hedgehog $ do
            (on, mode) <- forAll genOn
            words' <- forAll genVerbatim
            switched on.inForce (ending words' mode) === Right (LogsMode (Just mode))

        it "puts a new line of the mode in place of the rule on names" . hedgehog $ do
            (on, _) <- forAll genOn
            words' <- forAll genVerbatim
            for_ (Map.keys (rulesOf on.inForce)) $ \rule ->
                switched on.inForce (ending words' rule) === Right (LogsMode (Just rule))

        it "puts a rule in place of the mode's line on off" . hedgehog $ do
            (on, mode) <- forAll genOn
            words' <- forAll genVerbatim
            switched on.inForce (Command Off words' Nothing) === Right (LogsRule mode)
            switched on.inForce (Command Off words' (Just mode)) === Right (LogsRule mode)

        it "refuses off for another line" . hedgehog $ do
            (on, mode) <- forAll genOn
            words' <- forAll genVerbatim
            other <-
                forAll (Gen.filter (/= mode) (Gen.element (on.next : Map.keys on.inForce)))
            switched on.inForce (Command Off words' (Just other))
                === Left (NotTheMode other mode)

    it "refuses on for a goal, whether the mode is on or off" . hedgehog $ do
        words' <- forAll genVerbatim
        model <-
            forAll
                ( Gen.element
                    [start words', stepped (start words') (Typed (Command On words' Nothing))]
                )
        switched model.inForce (ending words' 1) === Left (NotARule 1)

accepted :: Model -> Command -> PropertyT IO ()
accepted model command = do
    annotateShow command
    void (evalEither (switched model.inForce command))

isOn :: Model -> Bool
isOn = isJust . modeOf . (.inForce)

genModel :: Gen Model
genModel = foldl stepped . start <$> genVerbatim <*> genSteps

genTyped :: Gen (Model, Command)
genTyped = (,) <$> genModel <*> genCommand

genOff :: Gen Model
genOff = typedOn Off

-- | A model with the mode on, and the seq of its line.
genOn :: Gen (Model, Natural)
genOn = Gen.mapMaybe (\model -> (model,) . fst <$> modeOf model.inForce) (typedOn On)

typedOn :: Turn -> Gen Model
typedOn turn = do
    model <- genModel
    words' <- genVerbatim
    pure (stepped model (Typed (Command turn words' Nothing)))
