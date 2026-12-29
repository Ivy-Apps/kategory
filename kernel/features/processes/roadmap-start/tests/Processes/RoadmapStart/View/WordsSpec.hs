module Processes.RoadmapStart.View.WordsSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Facts.Roadmap.Api (
    ClosedBase (..),
    HeldWhy (..),
    Hold (..),
    Obstacle (..),
 )
import Facts.Roadmap.Testlib.Fixtures
import Hedgehog (Gen, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.RoadmapStart.Api
import Shared.Github.Answer (Hint (..), NoWord (..), NotDone (..))
import Shared.Github.Rest (RestResponse (..), headers)
import Shared.Show (onOneLine)
import Shared.Stored.StepArtifact (
    Branch (..),
    EpicName,
    Sha,
    parseEpicName,
    shaText,
 )
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Spelled (httpStatus)
import System.Environment (getEnv)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the lines of a start's prompt" $ do
        it "tell an engineer's first start to pull, chief's rules, and where to stop" $ do
            rules <- skillRules
            startLines firstStart
                `shouldBe` [ "Commit what is here, then git pull --no-rebase origin roadmap-log. Never reset, rebase or force push."
                           ]
                    <> rules
                    <> [stopsThere]

        it "begin with a conflict, and name every commit left in order" $
            startLines firstStart {conflicts = [sha, otherSha]}
                `shouldBe` ( "GitHub could not merge "
                                <> shaText sha
                                <> " into your branch: it conflicts. After the pull below, merge these in yourself, in this order: "
                                <> shaText sha
                                <> ", "
                                <> shaText otherSha
                                <> ". For each: git fetch origin <sha>, then git merge <sha>."
                           )
                    : startLines firstStart

        it "quote a branch that a shell would read otherwise" $
            take 1 (startLines firstStart {branch = Branch "log&rm"})
                `shouldBe` [ "Commit what is here, then git pull --no-rebase origin 'log&rm'. Never reset, rebase or force push."
                           ]

        it "tell a 10x its epic, the branch and the pull request" $
            startLines (firstStart {branch = Branch "epic-log", lead = LeadsEpic logEpic})
                `shouldSatisfy` elem
                    "This work is the epic log. It has its branch, epic-log, and its draft PR, https://github.com/acme/widgets/pull/1: keep both and make no others."

        for_ reasons $ \(cause, reason) ->
            it ("tell a restart why: " <> show cause) $
                take 1 (drop 1 (startLines (made ([], cause, LeadsPr))))
                    `shouldBe` [reason]

        it "hold each line whole, and never make the start a round" $ hedgehog $ do
            brief <- forAll genBrief
            let said = startLines (made brief)
                (shas, _, _) = brief
            annotateShow said

            cover 20 "a conflict" (not (null shas))
            assert (not (any (Text.isInfixOf "Round on PR:") said))
            assert (not (any (Text.any (== '\n')) said))
            take 1 (reverse said) === [stopsThere]
            length (filter (Text.isInfixOf "it conflicts") (take 1 said))
                === (if null shas then 0 else 1)

    describe "a write GitHub did not do" $ do
        it "waits a minute where a rate limit names no wait" $
            notDoneText now (RateLimited NoHint)
                `shouldBe` "GitHub limits how fast we write. Wait at least 1 min, then run the same command again."

        it "waits until the reset, rounded up to a minute" $
            notDoneText now (RateLimited (ResetAt (addUTCTime 600 now)))
                `shouldBe` "GitHub limits how fast we write. Wait at least 11 min, then run the same command again."

        it "never says to wait no time at all" $
            notDoneText now (RateLimited (RetryIn 0))
                `shouldBe` "GitHub limits how fast we write. Wait at least 1 min, then run the same command again."

        it "runs again after a timeout" $
            notDoneText now (Unknown TimedOut)
                `shouldBe` "GitHub did not say whether the write is done. Run the same command again. Why: no reply in time"

        it "says gh's own error, on one line" $
            notDoneText
                now
                (Unknown (GhFailed "gh api x: error connecting\ncheck your connection\n"))
                `shouldBe` "GitHub did not say whether the write is done. Run the same command again. Why: gh api x: error connecting check your connection"

        it "waits as long as a server error asks, and names its status and its words" $
            notDoneText now (Unknown (serverError [("retry-after", "120")] "Bad Gateway"))
                `shouldBe` "GitHub did not say whether the write is done. Wait at least 2 min, then run the same command again. Why: HTTP 502: Bad Gateway"

        it "names the status alone where a server error says nothing" $
            notDoneText now (Unknown (serverError [] ""))
                `shouldBe` "GitHub did not say whether the write is done. Run the same command again. Why: HTTP 502"

        it "names GitHub's status and its words, on one line" $
            notDoneText
                now
                ( Failed
                    (RestResponse (httpStatus 404) (headers []) "{\n  \"message\": \"Not Found\"\n}")
                )
                `shouldBe` "GitHub refused the write: HTTP 404: { \"message\": \"Not Found\" }"
  where
    now = UTCTime (fromGregorian 2026 12 28) 0
    serverError fields = ServerFailed . RestResponse (httpStatus 502) (headers fields)
    reasons =
        [
            ( EndedEarly
            , "You take over: an earlier agent ended before the PR was finished. Go on from what the branch holds."
            )
        ,
            ( HeldBack (BaseClosed (pure (DirectBase lower) <> pure (InheritedBase other)))
            , again
                "your branch holds the code of items that were closed or dropped: lower, other. Take that code out."
            )
        ,
            ( HeldBack (MergeHeld (NeedsNotMerged (pure lower)))
            , again
                "the PR waits for these items to merge: lower. See on the PR what is left to do."
            )
        ,
            ( HeldBack (MergeHeld (LacksHeads (pure lower)))
            , again
                "the branch lacked the last commits of these merged items: lower. Check that your work still fits them."
            )
        , (KeptOpen flakyCheck, again "chief left the finished PR open: a flaky check")
        , (Obstructed ChangesRequested, again "a review asks for changes on the PR.")
        , (Obstructed Conflicting, again "the PR conflicted with main.")
        ]
    again = ("This item was started before. Why again: " <>)

-- | An engineer's first start, on a branch that takes every commit.
firstStart :: StartBrief
firstStart =
    StartBrief
        { conflicts = []
        , pr = onePr
        , branch = Branch "roadmap-log"
        , cause = FirstStart
        , lead = LeadsPr
        }

-- | The commits that conflict, the cause and the lead.
genBrief :: Gen ([Sha], Cause, Lead)
genBrief =
    (,,)
        <$> Gen.list (Range.linear 0 3) genSha
        <*> Gen.choice
            [ Gen.element [FirstStart, EndedEarly, KeptOpen flakyCheck]
            , Gen.element
                [ HeldBack (BaseClosed (pure (DirectBase lower)))
                , HeldBack (MergeHeld (NeedsNotMerged (pure lower)))
                , HeldBack (MergeHeld (LacksHeads (pure lower)))
                ]
            , Obstructed <$> Gen.enumBounded
            ]
        <*> Gen.element [LeadsPr, LeadsEpic logEpic]

made :: ([Sha], Cause, Lead) -> StartBrief
made (conflicts, cause, lead) =
    firstStart {conflicts = conflicts, cause = cause, lead = lead}

logEpic :: EpicName
logEpic = fromMaybe (error "log names an epic") (parseEpicName "log")

{- | The rules chief's skill gives an engineer's brief: the Rules of its
launch.md, with the swap made and the Both sides line of its SKILL.md put in.
-}
skillRules :: IO [Text]
skillRules = do
    skill <- getEnv "CHIEF_SKILL"
    launch <- Text.readFile (skill <> "/references/launch.md")
    guide <- Text.readFile (skill <> "/SKILL.md")
    let swapped = between "```text\n" "\n```" (after "\nOne swap" launch)
        bothSides = between "\"" "\"" (after "**Both sides**" guide)
    pure
        . Text.lines
        . Text.replace "<the Both sides line of SKILL.md>" (onOneLine bothSides)
        . Text.replace "Only an answer marked as the user's confirms a plan." swapped
        . between "\n## Rules\n" "\n```"
        $ launch

between :: Text -> Text -> Text -> Text
between open close = fst . Text.breakOn close . after open

-- | What follows the first such words, nothing where there are none.
after :: Text -> Text -> Text
after words' text = Text.drop (Text.length words') . snd $ Text.breakOn words' text

stopsThere :: Text
stopsThere = "Once the work is done, mark the PR ready and stop there, chief merges it."
