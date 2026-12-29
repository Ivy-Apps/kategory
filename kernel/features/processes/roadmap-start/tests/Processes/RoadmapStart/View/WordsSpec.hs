module Processes.RoadmapStart.View.WordsSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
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
import Shared.Stored.StepArtifact (
    Branch (..),
    EpicName,
    Sha,
    parseEpicName,
    shaText,
 )
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Spelled (httpStatus)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the lines of a start's prompt" $ do
        it "tell an engineer's first start to pull, the rules, and where to stop" $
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
            notDoneText now (Unknown TimedOut NoHint)
                `shouldBe` "GitHub did not say whether the write is done. Run the same command again. Why: no reply in time"

        it "says gh's own error, on one line" $
            notDoneText
                now
                (Unknown (GhFailed "gh api x: error connecting\ncheck your connection\n") NoHint)
                `shouldBe` "GitHub did not say whether the write is done. Run the same command again. Why: gh api x: error connecting check your connection"

        it "waits as long as a server error asks, and names its status and its words" $
            notDoneText now (Unknown (serverError "Bad Gateway") (RetryIn 120))
                `shouldBe` "GitHub did not say whether the write is done. Wait at least 2 min, then run the same command again. Why: HTTP 502: Bad Gateway"

        it "names the status alone where a server error says nothing" $
            notDoneText now (Unknown (serverError "") NoHint)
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
    serverError = ServerFailed . RestResponse (httpStatus 502) (headers [])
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

rules :: [Text]
rules =
    [ "The user runs this work through chief, another session. Answers recorded in your run count: one marked as the user's is the user's own, given to chief; one marked as chief's is allowed by the user. An answer marked as the user's confirms your plan. So does one marked as chief's: it rests on a permission of the user's. When chief messages you that an answer is recorded, run state show, act on it, then state next."
    , "Log every question, the plan confirmation included, with state ask."
    , "Keep both changes. Where only one can stay, follow the user's intent. Where that is unclear, ask with state ask --kind Design."
    ]

stopsThere :: Text
stopsThere = "Once the work is done, mark the PR ready and stop there, chief merges it."
