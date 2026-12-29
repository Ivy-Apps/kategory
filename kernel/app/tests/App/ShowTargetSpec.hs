-- | What @state show <run>@ takes: a run, its parts and its lines, and the pages of both.
module App.ShowTargetSpec (spec) where

import App.RunPart (Part (..))
import App.ShowTarget
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Api (Cursor (..), LogPoint (..), PageNo (..))
import Shared.Console (Exit (BadInput), Failure (..))
import Shared.Stored.Id (EventRef (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "showTarget" $ do
    it "reads back every command that prints a target" . hedgehog $ do
        target <- forAll genTarget
        typed (drop 2 (Text.words (targetCommand target))) === Right target

    it "takes a part's name in any case" $
        typed ["r1", "Notes"] `shouldBe` Right (PartOf (runId "r1") Notes Nothing)

    it "refuses what names no run, part, line or page, with a show that runs" $
        map
            (either refusal (const Nothing) . typed)
            [ ["h"]
            , ["r1", "note"]
            , ["r1", "--page", "2@9"]
            , ["r1", "notes", "--page", "2"]
            , ["r1:4", "notes"]
            , ["r1:4", "--page", "0@9"]
            , ["r1:4", "--page", "1@3"]
            ]
            `shouldBe` [ Just (BadInput, "no run id h", pure "state help")
                       , Just (BadInput, "no part note", pure "state show r1")
                       , Just (BadInput, "--page 2@9 without a part", pure "state show r1")
                       , Just (BadInput, "--page 2", pure "state show r1 notes")
                       , Just (BadInput, "r1:4 with notes", pure "state show r1:4")
                       , Just (BadInput, "--page 0@9", pure "state show r1:4")
                       , Just (BadInput, "--page 1@3", pure "state show r1:4")
                       ]
  where
    typed argv =
        let (names, page) = break (== "--page") argv
         in showTarget
                (Text.concat (take 1 names))
                (listToMaybe (drop 1 names))
                (listToMaybe (drop 1 page))
    refusal :: Failure -> Maybe (Exit, Text, NonEmpty Text)
    refusal failure = Just (failure.exit, failure.what, failure.fixes)

genTarget :: Gen ShowTarget
genTarget =
    Gen.choice
        [ pure (SummaryOf run)
        , PartOf run <$> Gen.enumBounded <*> Gen.maybe (cursorFrom 1)
        , do
            n <- Gen.integral (Range.linear 1 5000)
            LineOf (EventRef run n) <$> Gen.maybe (cursorFrom n)
        ]
  where
    run = runId "r1"
    -- A line's pages are cut where the log holds the line.
    cursorFrom n =
        Cursor . PageNo
            <$> Gen.integral (Range.linear 1 5000)
            <*> (LogPoint . (n +) <$> Gen.integral (Range.linear 0 5000))
