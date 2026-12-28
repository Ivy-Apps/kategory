module Processes.Evals.View.RunFolderSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Engine.Run.Stored.Span (ModelId (..))
import Processes.Evals.Api
import Shared.Stored.Artifact (absPathText)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
    describe "readIds" $ do
        it "reads the turn's directory and each id, the directory being none" $ do
            let ids = readIds "{\"cwd\":\"/w/repo\",\"run\":\"1a2b3c4d\"}"
            (absPathText . (.cwd) <$> ids) `shouldBe` Right "/w/repo"
            ((.values) <$> ids)
                `shouldBe` Right (Map.fromList [(Placeholder "run", "1a2b3c4d")])

        it "refuses ids with no directory, or one that is not absolute" $ do
            readIds "{\"run\":\"1a2b3c4d\"}" `shouldSatisfy` refusedFor "cwd"
            readIds "{\"cwd\":\"repo\"}"
                `shouldSatisfy` refusedFor "cwd is no absolute path"

    describe "readMeta" $
        it "refuses a note without a full commit" $
            readMeta "{\"mainCommit\":\"1a2b3c4\",\"casesTree\":\"\"}"
                `shouldSatisfy` refusedFor "mainCommit is not a full commit sha"

    describe "uncountedText" $
        it "says what is wrong with the trials" $
            map
                uncountedText
                [ Untried (CaseId "spawn")
                , AllBroke 3
                , NoSession
                , TwoSessions (on "claude-haiku-5-5") (on "claude-opus-5-6")
                ]
                `shouldBe` [ "case \"spawn\" has no trial"
                           , "3 of 3 trials of this run ended in an error, more than 1 in 10"
                           , "no turn names its model and client"
                           , "its turns ran on both claude-haiku-5-5, client 2.1.357 and claude-opus-5-6, client 2.1.357"
                           ]
  where
    refusedFor why = either (why `Text.isInfixOf`) (const False)
    on model = Session (ModelId model) (ClientVersion "2.1.357")
