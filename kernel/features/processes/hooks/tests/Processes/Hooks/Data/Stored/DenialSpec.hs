module Processes.Hooks.Data.Stored.DenialSpec (spec) where

import Data.Text qualified as Text
import Hedgehog (assert, forAll, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Processes.Hooks.Data.Stored.Denial (
    Denial (..),
    DeniedCall (..),
    Denier (..),
    GuardName (..),
    RuleName (..),
    ToolCallId (..),
    Verdict (..),
    denierText,
 )
import Processes.Hooks.Data.Stored.Observation (
    Observation (CallDenied),
    observationLine,
 )
import Run.Testlib.ObservationGen (genDenial)
import Shared.Stored.Id (AgentId (..), Key (..))
import Shared.Testlib.TextGen (breaksOrControls, genText, genWildText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "denierText" $ do
        it "names the hook, or the reviewer with its verdict and its rule" $
            map
                denierText
                [ Guard (GuardName "wait-guard")
                , Reviewer (Denied (Just (RuleName "Push To Main")))
                , Reviewer (Denied Nothing)
                , Reviewer NoVerdict
                , Reviewer Unavailable
                ]
                `shouldBe` [ "hook wait-guard"
                           , "reviewer, denied by rule Push To Main"
                           , "reviewer, denied"
                           , "reviewer, no verdict"
                           , "reviewer, unavailable"
                           ]

    describe "a denial's line" $ do
        it "names whose call it was and its blocker, not the command or the reason" $
            lineOf
                Denial
                    { caller = AgentKey (AgentId "a1b2")
                    , toolCall = Just (ToolCallId "toolu_1")
                    , denied = ShellCall "curl -H 'Authorization: hunter2'"
                    , denier = Guard (GuardName "wait-guard")
                    , reason = "never send hunter2"
                    }
                `shouldBe` "call denied (subagent a1b2) by hook wait-guard"

        it "is one line with no control character, whatever the names" . hedgehog $ do
            denial <- forAll genDenial
            assert (not (Text.any breaksOrControls (lineOf denial)))

        it "tells two blockers apart" . hedgehog $ do
            denial <- forAll genDenial
            one <- forAll genPlainDenier
            other <- forAll (Gen.filter (/= one) genPlainDenier)
            lineOf denial {denier = one} /== lineOf denial {denier = other}

        it "stays the same when only the command changes" . hedgehog $ do
            denial <- forAll genDenial
            command <- forAll genWildText
            lineOf denial {denied = ShellCall command} === lineOf denial

        it "stays the same when only the reason changes" . hedgehog $ do
            denial <- forAll genDenial
            text <- forAll genWildText
            lineOf denial {reason = text} === lineOf denial
  where
    lineOf = observationLine . CallDenied

    -- Names that flattening leaves alone, some of them the reviewer's own words.
    genPlainDenier =
        Gen.choice
            [ Guard . GuardName <$> genName
            , Reviewer . Denied <$> Gen.maybe (RuleName <$> genName)
            , Gen.element [Reviewer NoVerdict, Reviewer Unavailable]
            ]
    genName =
        Gen.choice
            [ Gen.element ["", "denied", "no verdict", "reviewer, denied"]
            , Text.filter (not . breaksOrControls) <$> genText
            ]
