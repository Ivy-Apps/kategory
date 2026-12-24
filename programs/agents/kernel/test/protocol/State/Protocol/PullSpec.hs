-- | Where a PR stands: one state per row of the table, and nothing unknown is approved.
module State.Protocol.PullSpec (spec) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Hedgehog (annotate, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Protocol.Pull
import State.Protocol.PullGen
import State.Step.Artifact (Branch (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Protocol.Pull" $ do
    describe "the state" $ do
        it "is merged, with when" $
            stateOf (pull (MergedAt (at 9))) `shouldBe` Merged (at 9)
        it "is closed when closed unmerged" $
            stateOf (pull ClosedUnmerged) `shouldBe` Closed
        it "is another base's when it does not go to the default branch" $
            stateOf (pull (BasedOn (Branch "epic/x"))) `shouldBe` OtherBase
        it "is a draft" $
            stateOf (pull InDraft) `shouldBe` Draft
        it "is conflicting before anything else of an open PR" $
            open approvable {mergeability = Conflicted, checks = [check "ci-ok" Failed]}
                `shouldBe` Conflicting
        it "is approved, with the approved commit" $
            open approvable `shouldBe` Approved (Approval approvedSha (at 100)) []
        it "is held, and says why, while its owner may be at work" $
            [ownedBy (OnHold hold) (pull (UpForMerge approvable)) | hold <- [minBound ..]]
                `shouldBe` map Held [SomeoneAtWork, RunUnreadable, SessionUnreadable]

    describe "checks" $ do
        it "are red when a required one failed or was cancelled" $ do
            open approvable {checks = [check "ci-ok" Failed]} `shouldBe` Red ("ci-ok" :| [])
            open approvable {checks = [check "ci-ok" Cancelled]}
                `shouldBe` Red ("ci-ok" :| [])
        it "are not red for a failed one nobody requires" $
            isApproved
                (open approvable {checks = [check "ci-ok" Passed, check "lint" Failed]})
                `shouldBe` True
        it "all count when none is required" $ do
            let bare facts =
                    settled
                        NobodyAtWork
                        (Approver approver)
                        repo {required = []}
                        (pull (UpForMerge facts))
            bare approvable {checks = [check "lint" Failed, check "docs" Cancelled]}
                `shouldBe` Red ("docs" :| ["lint"])
            bare approvable {checks = [check "lint" Unfinished]} `shouldBe` ChecksRunning
            bare approvable {checks = []} `shouldBe` NoRequiredCheck
        it "run while a required one is unfinished, or is missing beside one that runs" $ do
            open approvable {checks = [check "ci-ok" Unfinished]} `shouldBe` ChecksRunning
            open approvable {checks = [check "lint" Unfinished]} `shouldBe` ChecksRunning
        it "miss a required one when nothing runs" $
            open approvable {checks = [check "lint" Passed]}
                `shouldBe` CheckMissing ("ci-ok" :| [])
        it "take a required one from its app alone, when it names one" $ do
            let status = Reported "ci-ok" CommitStatus (Just (at 60)) Passed
                stranger = Reported "ci-ok" (CheckRun (Just 1) Nothing Nothing) (Just (at 60)) Passed
            open approvable {checks = [status, stranger]}
                `shouldBe` CheckMissing ("ci-ok" :| [])
            gating [Required "ci-ok" Nothing] [status, stranger]
                `shouldBe` [("ci-ok", Outcome Passed)]
        it "need every match of a required name to pass" $
            gating
                [Required "ci-ok" Nothing]
                [check "ci-ok" Passed, Reported "ci-ok" CommitStatus (Just (at 1)) Failed]
                `shouldBe` [("ci-ok", Outcome Failed)]
        it
            "count the newest start of a check run again, but none while one is unfinished"
            $ do
                let run seconds outcome = (check "ci-ok" outcome) {started = at <$> seconds}
                    now = gating [ciOk]
                now [run (Just 2) Passed, run (Just 1) Failed]
                    `shouldBe` [("ci-ok", Outcome Passed)]
                now [run (Just 1) Passed, run (Just 2) Failed]
                    `shouldBe` [("ci-ok", Outcome Failed)]
                now [run (Just 2) Passed, run Nothing Unfinished]
                    `shouldBe` [("ci-ok", Outcome Unfinished)]
        it "count apart, of one name, for another workflow, event or app" $ do
            let passed = check "ci-ok" Passed
                failedBefore source = passed {source, started = Just (at 1), outcome = Failed}
            [ gating
                [Required "ci-ok" Nothing]
                [passed, failedBefore (CheckRun (Just app) (Just workflow) (Just event))]
              | (app, workflow, event) <-
                    [ (15368, "Check", "pull_request")
                    , (15368, "Release", "pull_request")
                    , (15368, "Check", "push")
                    , (9, "Check", "pull_request")
                    ]
              ]
                `shouldBe` map
                    (\outcome -> [("ci-ok", Outcome outcome)])
                    [Passed, Failed, Failed, Failed]
        it
            "of the default branch hold back an approved PR once failed, not while pending or cancelled"
            $ do
                let onMain outcome =
                        settled
                            NobodyAtWork
                            (Approver approver)
                            repo {mainChecks = [check "ci-ok" outcome]}
                            (pull (UpForMerge approvable))
                onMain Failed `shouldBe` MainRed
                map (isApproved . onMain) [Unfinished, Cancelled] `shouldBe` [True, True]

    describe "an approval" $ do
        it "is missing until the approver gives one that names a commit" $ do
            open approvable {opinions = []} `shouldBe` Ready
            open approvable {opinions = [Opinion (Just approver) Approves (at 100) Nothing]}
                `shouldBe` Ready
        it "counts from the approver alone, whatever the case of the login" $ do
            let from login =
                    open
                        approvable {opinions = [Opinion login Approves (at 100) (Just approvedSha)]}
            map from [Just someone, Nothing] `shouldBe` [Ready, Ready]
            isApproved (from (Just (Login "ANA"))) `shouldBe` True
        it "is void once the base changed at that time or later" $
            [ isApproved (open approvable {baseChanged = Just (at time)})
            | time <- [99, 100, 101]
            ]
                `shouldBe` [True, False, False]
        it "never counts with no approver, or when the approver is the agents' account" $ do
            let named who =
                    settled NobodyAtWork who repo {viewer = approver} (pull (UpForMerge approvable))
            map named [NoApprover NotNamed, Approver (Login "Ana")]
                `shouldBe` [Ready, Ready]
            independentOf agent (Approver (Login "ACME-agent"))
                `shouldBe` NoApprover IsTheAgent

    describe "the approver file" $ do
        it "names one login, whatever white space is around it" $
            map
                (parseApprover . Just)
                ["ana", " ana\n", "ana\r\n", "Ana-1_corp\n"]
                `shouldBe` map (Approver . Login) ["ana", "ana", "ana", "Ana-1_corp"]
        it "names nobody when it is missing or blank" $
            map parseApprover [Nothing, Just "", Just " \n\t"]
                `shouldBe` replicate 3 (NoApprover NotNamed)
        it "names nobody when it holds anything but one login" $
            map
                (parseApprover . Just)
                ["ana\nbob\n", "ana bob", "@ana", "acme/ana", "# ana", "ána"]
                `shouldBe` replicate 6 (NoApprover NotOneLogin)

    describe "the approver's words" $ do
        let wanting = approvable {opinions = [approval {verdict = WantsChanges}]}
        it
            "want changes until a later push or reply of the agents, then wait for a new look"
            $ do
                open wanting `shouldBe` ChangesRequested (at 100)
                open wanting {pushes = [(agent, at 101)]} `shouldBe` Ready
                open wanting {said = [says agent 101]} `shouldBe` Ready
        it "stay unanswered by someone else, by an edit, or by a push of unknown time" $ do
            open wanting {pushes = [(someone, at 101)]} `shouldBe` ChangesRequested (at 100)
            open wanting {said = [(says agent 50) {edited = Just (at 101)}]}
                `shouldBe` ChangesRequested (at 100)
            open wanting {pushes = []} `shouldBe` ChangesRequested (at 100)
        it "take the head as pushed when a suite first saw it" $
            open wanting {pushes = [(agent, at 50), (agent, at 101)]}
                `shouldBe` ChangesRequested (at 100)
        it "are a comment to answer, with or without an approval" $ do
            open approvable {said = [says approver 100]} `shouldBe` Commented (at 100)
            open approvable {opinions = [], said = [says approver 70]}
                `shouldBe` Commented (at 70)
        it "count from their last edit" $
            open approvable {said = [(says approver 10) {edited = Just (at 101)}]}
                `shouldBe` Commented (at 101)
        it "are another state with each word more, in a request for changes too" $ do
            let words' = [says approver 200, says approver 300]
            open approvable {said = words'} `shouldBe` Commented (at 300)
            open wanting {said = words'} `shouldBe` ChangesRequested (at 300)
        it "are settled by a later approval" $
            isApproved (open approvable {said = [says approver 99]}) `shouldBe` True
        it "go with the approved state once answered" $
            open approvable {said = [says approver 99, says approver 100, says agent 101]}
                `shouldBe` Approved (Approval approvedSha (at 100)) [says approver 100]
        it "are a comment to answer when GitHub left out some since the approval" $
            [open approvable {saidSince = Just (at time)} | time <- [99, 100]]
                `shouldBe` [open approvable, Commented (at 100)]
        it "are a comment as of the last known one when a review of theirs was cut" $ do
            let cut said = open approvable {said, cutReviews = [Just approver]}
            cut [] `shouldBe` Commented (at 100)
            cut [says approver 200, says agent 201] `shouldBe` Commented (at 200)

    describe "approved" $ do
        it "needs every gate: weaken any one and it is gone" . hedgehog $ do
            (facts, green) <- forAll genApprovable
            cover
                20
                "with words since the approval"
                (any (\s -> s.author == Just approver && s.at >= at 100) green.said)
            assert
                ( isApproved
                    (settled NobodyAtWork (Approver approver) facts (pull (UpForMerge green)))
                )
            for_ weakened $ \(gate, weaken) -> do
                annotate gate
                let (owner, who, facts', stage) = weaken facts green
                assert (not (isApproved (settled owner who facts' (pull stage))))

        it "never survives later words of the approver without a later answer"
            . hedgehog
            $ do
                (facts, green) <- forAll genApprovable
                later <- forAll (Gen.integral (Range.linear 301 900))
                let with more =
                        settled
                            NobodyAtWork
                            (Approver approver)
                            facts
                            (pull (UpForMerge green {said = more <> green.said}))
                with [says approver later] === Commented (at later)
                assert (isApproved (with [says approver later, says agent (later + 1)]))

type World = (OwnerAtWork, Approver, RepoFacts, Stage)

-- | Each breaks one gate of a PR that passes them all.
weakened :: [(String, RepoFacts -> OpenFacts -> World)]
weakened =
    [
        ( "someone at work"
        , \facts green -> (OnHold SomeoneAtWork, Approver approver, facts, UpForMerge green)
        )
    ,
        ( "no approver"
        , \facts green -> (NobodyAtWork, NoApprover NotOneLogin, facts, UpForMerge green)
        )
    ,
        ( "another approver"
        , \facts green -> (NobodyAtWork, Approver (Login "eve"), facts, UpForMerge green)
        )
    ,
        ( "the approver asks"
        , \facts green ->
            (NobodyAtWork, Approver approver, facts {viewer = approver}, UpForMerge green)
        )
    , ("no required check", inRepo (\facts -> facts {required = []}))
    ,
        ( "one more required check"
        , inRepo (\facts -> facts {required = Required "e2e" Nothing : facts.required})
        )
    , ("main red", inRepo (\facts -> facts {mainChecks = [check "ci-ok" Failed]}))
    ,
        ( "merged"
        , \facts _ -> (NobodyAtWork, Approver approver, facts, MergedAt (at 0))
        )
    , ("closed", \facts _ -> (NobodyAtWork, Approver approver, facts, ClosedUnmerged))
    ,
        ( "other base"
        , \facts _ -> (NobodyAtWork, Approver approver, facts, BasedOn (Branch "epic/x"))
        )
    , ("draft", \facts _ -> (NobodyAtWork, Approver approver, facts, InDraft))
    , ("conflict", onPull (\green -> green {mergeability = Conflicted}))
    , ("no check", onPull (\green -> green {checks = []}))
    ,
        ( "check failed again"
        , onPull
            ( \green ->
                green {checks = (check "ci-ok" Failed) {started = Just (at 61)} : green.checks}
            )
        )
    ,
        ( "check runs again"
        , onPull
            ( \green ->
                green {checks = (check "ci-ok" Unfinished) {started = Nothing} : green.checks}
            )
        )
    , ("no opinion", onPull (\green -> green {opinions = []}))
    ,
        ( "changes wanted"
        , onPull
            (\green -> green {opinions = [approval {verdict = WantsChanges, at = at 900}]})
        )
    ,
        ( "no commit"
        , onPull
            (\green -> green {opinions = [Opinion (Just approver) Approves (at 100) Nothing]})
        )
    , ("base changed", onPull (\green -> green {baseChanged = Just (at 100)}))
    , ("words left out", onPull (\green -> green {saidSince = Just (at 100)}))
    ,
        ( "a review of the approver left out"
        , onPull (\green -> green {cutReviews = Just (Login "Ana") : green.cutReviews})
        )
    ,
        ( "a review of nobody knows whom left out"
        , onPull (\green -> green {cutReviews = Nothing : green.cutReviews})
        )
    ]
  where
    inRepo change facts green = (NobodyAtWork, Approver approver, change facts, UpForMerge green)
    onPull change facts green = (NobodyAtWork, Approver approver, facts, UpForMerge (change green))

open :: OpenFacts -> PullState
open = stateOf . pull . UpForMerge

stateOf :: PullFacts -> PullState
stateOf = ownedBy NobodyAtWork

ownedBy :: OwnerAtWork -> PullFacts -> PullState
ownedBy owner = settled owner (Approver approver) repo

settled :: OwnerAtWork -> Approver -> RepoFacts -> PullFacts -> PullState
settled owner who facts pr = case gates who facts pr of
    Settled state -> state
    NeedsOwner green -> settle green owner

isApproved :: PullState -> Bool
isApproved = \case
    Approved {} -> True
    _ -> False
