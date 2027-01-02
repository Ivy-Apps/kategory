module Processes.Chief.View.RenderActsSpec (spec) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (AgentLaunch (..))
import Engine.Store.Tsv (terminalLines)
import Facts.Roadmap.Testlib.Fixtures (itemId)
import Processes.Chief.Data.Stored.Event
import Processes.Chief.Testlib.HelpColumns (linesUnlikeHelp)
import Processes.Chief.Testlib.LineageGen (at)
import Processes.Chief.View.Acts (Row (..))
import Processes.Chief.View.RenderActs
import Run.Testlib.EventGen (actOn)
import Run.Testlib.SessionGen (launchIn)
import Shared.Artifact (sha256Of)
import Shared.Stored.Id (Digest (..), EventRef (..), SessionId (..))
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.QId (QId (..))
import Shared.Stored.Reply (Reply (..))
import Shared.Stored.StepArtifact (Sha (..), Url (..), branchText, nonBlankText)
import Shared.Testlib.Spelled (absolutePath, oneLine, runId, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "Processes.Chief.View.RenderActs" $ do
    it "prints one line per act, the act first" $
        [Text.splitOn "\t" line | line <- Text.lines printed]
            `shouldBe` [ ["answered", time, "z9:3", "Which?", "A", "the user's words"]
                       , ["answered", time, "z9:4", "Tabs?", "no, spaces", "chief's proof"]
                       , ["plan_approved", time, "z9:5", "approve", "/w/plan.md"]
                       , ["told", time, "z9", "go on"]
                       , ["told", time, "uds:/s7", "one\\ntwo"]
                       , ["merged", time, mergedPr, head', "lower", "the user"]
                       , ["merged", time, mergedPr, head', "lower", "autonomous mode"]
                       , ["merged", time, mergedPr, head', "\\N", "the user"]
                       , ["merged", time, mergedPr, head', "\\N", "\\N"]
                       , ["archived", time, "z9"]
                       , ["revived", time, "z9"]
                       , ["issue_closed", time, "https://github.com/o/r/issues/7"]
                       , ["launched", time, nonBlankText launch.title, branchText launch.branch]
                       , ["more", "12"]
                       ]

    it "names in its help the act and a column for each cell of a line" $
        linesUnlikeHelp help printed `shouldBe` []

    it "says in its help that a told message may not have arrived" $
        [said | said <- help, "told: " `Text.isPrefixOf` said]
            `shouldBe` [ "told: time, run or receiver, text. The message was printed or sent. That does not say it arrived."
                       ]

    it "says in its help what an absent item and decider of a merge mean" $
        [said | said <- help, "merged: " `Text.isPrefixOf` said]
            `shouldBe` [ "merged: time, PR url, head, item, decided by. Decided by the user or autonomous mode. An item alone \\N: the PR is outside the roadmap. Both \\N: an old merge, logged without them."
                       ]
  where
    time = "2025-11-21T00:00:00.000Z"
    head' = "0123456789abcdef0123456789abcdef01234567"
    mergedPr = "https://github.com/o/r/pull/1"
    launch = launchIn (SessionId "s2")

    printed :: Text
    printed =
        terminalLines
            . map actRow
            $ [ sample AnsweredCase
              , deedRow (answer 4 "Tabs?" (Other "no, spaces") ChiefsProof)
              , deedRow (answer 5 "Plan?" (Chose "approve") (PlanPermission plan))
              , sample ToldCase
              , deedRow (Told (SentTo (Recipient "uds:/s7")) (verbatim "one\ntwo"))
              ]
                <> map
                    (deedRow . merged)
                    [ Recorded
                        (MergeRecord (ApprovedAt approvedHead) (AsItem (itemId "lower")) WithUser)
                    , Recorded
                        (MergeRecord (ApprovedAt approvedHead) (AsItem (itemId "lower")) (Autonomous 7))
                    , Recorded (MergeRecord (ApprovedAt approvedHead) OutsideRoadmap WithUser)
                    , NotRecorded
                    ]
                <> map sample [ArchivedCase, RevivedCase, IssueClosedCase]
                <> [LaunchRow (at 0) launch, MoreRow 12]
    deedRow = DeedRow (at 0)
    merged = Merged (Url mergedPr) (Sha head')
    approvedHead = Sha "89abcdef0123456789abcdef0123456789abcdef"
    answer line question reply by =
        Answered
            ( AnswerGiven
                (QId (runId "z9") line)
                (oneLine question)
                reply
                (EventRef (runId "z9") 6)
                by
            )
    plan = PlanFile (absolutePath "/w/plan.md") (sha256Of "the plan")
    sample act = case actOn (ItemKey (Digest "ab00000000000000") :| []) act of
        Did deed _ -> deedRow deed
        Marked _ _ -> error "a mark is no row"
