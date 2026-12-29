module Processes.RoadmapCommands.View.CommandSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Hedgehog (evalEither, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.RoadmapCommands.View.Command
import Shared.ShellCommand (Segment (..), segments)
import Shared.Stored.Id (SessionId (..))
import Shared.Stored.StepArtifact (prUrl)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "a printed command of the roadmap" $ do
    for_
        [ (ShowRoadmap, "state roadmap")
        ,
            ( AddItem
                (Known lower)
                [BriefIs (Known (at 7)), RoleIs TenXEngineer, IssueIs (prUrl onePr)]
            , "state roadmap add lower --brief '20261228-000000-aaaa:7' --role 10x-engineer --issue 'https://github.com/acme/widgets/pull/1'"
            )
        ,
            ( AddItem Blank [BriefIs Blank, UntilIs UntilMerged]
            , "state roadmap add \"<id>\" --brief \"<run>:<seq>\" --until merged"
            )
        ,
            ( ChangeItem
                upper
                (TookOut lower :| [AfterAll (Known (Set.fromList [other, fourth]))])
            , "state roadmap change upper --took-out lower \"<why>\" --after 'fourth,other'"
            )
        ,
            ( ChangeItem upper (pure (AfterAll (Known Set.empty)))
            , "state roadmap change upper --after none"
            )
        ,
            ( ChangeItem upper (AfterAll Blank :| [PrIs])
            , "state roadmap change upper --after \"<id>\" --pr \"<pr-url>\""
            )
        , (DropItem lower, "state roadmap drop lower")
        , (TakeItems, "state roadmap take \"<run>\"")
        ,
            ( RetryAsUserDid lower
            , "state chief roadmap retry lower --user-did \"<answer>\""
            )
        , (RetryAsChanged lower, "state chief roadmap retry lower --changed \"<why>\"")
        , (ParkForUser lower, "state chief roadmap park lower --needs-user \"<text>\"")
        , (RequestDeploy lower, "state chief roadmap deploy lower requested")
        , (DeployIsLive lower, "state chief roadmap deploy lower live")
        , (ParkAsFailed lower, "state chief roadmap park lower --failed \"<why>\"")
        , (OpenDraft lower, "state chief roadmap draft lower --repo \"<owner>/<repo>\"")
        , (ResumeRun (runId "one"), "state init --resume one")
        ]
        $ \(command, line) ->
            it ("reads " <> show line) $ commandText command `shouldBe` line

    for_
        [ (OnRoadmap (RequestDeploy lower), "chief roadmap deploy lower requested")
        , (OnRoadmap (DropItem lower), "state roadmap drop lower")
        , (StartItem lower, "chief start item lower --repo \"<dir>\" --fuel \"<fuel>\"")
        , (MergePr onePr, "chief merge 'https://github.com/acme/widgets/pull/1'")
        , (AskAlive (SessionId "one"), "chief sessions alive one")
        ]
        $ \(command, line) ->
            it ("reads for chief " <> show line) $ chiefText command `shouldBe` line

    it "stops at the first refused one of several" $
        inOneLine (DropItem upper :| [DropItem lower])
            `shouldBe` "state roadmap drop upper && state roadmap drop lower"

    it "gives the shell the item's id as one word, whatever is in it" $
        hedgehog $ do
            raw <-
                forAll
                    (Gen.text (Range.linear 1 8) (Gen.element ("aZ9-_.'\"$`\\&;<>#*" :: String)))
            item <- evalEither (newItemId raw)

            fmap (map (.tokens)) (segments (commandText (DropItem item)))
                === Just [["state", "roadmap", "drop", raw]]
