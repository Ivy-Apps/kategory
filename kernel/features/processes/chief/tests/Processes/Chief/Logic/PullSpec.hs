-- | Where a PR stands: one state per row of the table, and nothing unknown is approved.
module Processes.Chief.Logic.PullSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Facts.Roadmap.Api qualified as Roadmap
import Hedgehog (Gen, annotate, annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Logic.Pull
import Processes.Chief.Testlib.PullGen
import Shared.Stored.Login (Login (..))
import Shared.Stored.StepArtifact (Branch (..))
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Chief.Logic.Pull" $ do
    describe "the state" $ do
        it "is merged, with when" $
            stateOf (pull (MergedAt (at 9))) `shouldBe` Merged (at 9)
        it "is closed when closed unmerged" $
            stateOf (pull ClosedUnmerged) `shouldBe` Closed
        it "is another base's when it does not go to the default branch" $
            [stateOf (pull (BasedOn (Branch "epic/x") there)) | there <- [minBound ..]]
                `shouldBe` map OtherBase [OpenThere, DraftThere, OverThere]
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
        it "is approved while a check runs or failed that nobody requires" $
            [ isApproved
                (settledBy repo {required = []} approvable {checks = [check "check" outcome]})
            | outcome <- [Unfinished, Cancelled, Failed]
            ]
                `shouldBe` [True, True, True]

    describe "checks" $ do
        it "are red when a required one failed or was cancelled" $
            [ open (blocked [check "ci-ok" outcome, check "lint" Failed] approvable)
            | outcome <- [Failed, Cancelled]
            ]
                `shouldBe` replicate 2 (Red ("ci-ok" :| []))
        it "all count when none is required, until the approval" $ do
            let bare = settledBy repo {required = []}
                failed = blocked [check "lint" Failed, check "docs" Cancelled] approvable
            bare failed {opinions = []} `shouldBe` Red ("docs" :| ["lint"])
            bare approvable {opinions = [], checks = [check "lint" Unfinished]}
                `shouldBe` ChecksRunning
            bare failed `shouldBe` Blocked ByRule
        it "run while a required one is unfinished, or is missing beside one that runs" $ do
            open (blocked [check "ci-ok" Unfinished] approvable) `shouldBe` ChecksRunning
            open (blocked [check "lint" Unfinished] approvable) `shouldBe` ChecksRunning
        it "miss a required one when nothing runs" $
            open (blocked [check "lint" Passed] approvable)
                `shouldBe` CheckMissing ("ci-ok" :| [])
        it "take a required one from its app alone, when it names one" $ do
            let status = Reported "ci-ok" CommitStatus (Just (at 60)) Passed
                stranger = Reported "ci-ok" (CheckRun (Just 1) Nothing Nothing) (Just (at 60)) Passed
            open (blocked [status, stranger] approvable)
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
        it "make the default branch red once failed, not while pending or cancelled" $
            [ mainRed repo {required, mainChecks = [check "ci-ok" outcome]}
            | required <- [[ciOk], []]
            , outcome <- [Failed, Unfinished, Cancelled]
            ]
                `shouldBe` [True, False, False, True, False, False]
        it "are awaited since the required one ran again, whatever else ran or runs"
            . hedgehog
            $ do
                again <- forAll (Gen.integral (Range.linear 50 9000))
                before <-
                    forAll (Gen.list (Range.linear 0 2) (genRun "ci-ok" [Cancelled, Failed]))
                others <- forAll (Gen.list (Range.linear 0 3) (genRun "lint" [minBound ..]))
                checks <-
                    forAll (Gen.shuffle (runAt "ci-ok" (Just again) Unfinished : before <> others))
                awaitedSince [ciOk] approvable {checks} === Just (at again)
        it
            "are awaited since the push at 50, or the start of the oldest that holds the PR up"
            $ do
                let since required checks = awaitedSince required approvable {checks}
                    ci started = runAt "ci-ok" started Unfinished
                    lint started = runAt "lint" started Unfinished
                [ since [ciOk] [ci Nothing]
                    , since [ciOk] []
                    , since [ciOk] [runAt "lint" (Just 90) Passed]
                    , since [ciOk] [lint (Just 90)]
                    , since [] [ci (Just 80), lint (Just 90)]
                    ]
                    `shouldBe` map (Just . at) [50, 50, 50, 90, 80]

    describe "a merge GitHub refuses" $ do
        it "is blocked, and says why, when no required check explains it" $
            [open approvable {mergeability = Barred block} | block <- [minBound ..]]
                `shouldBe` map Blocked [BehindMain, ByRule]
        it "is no news before the approval" $
            open approvable {mergeability = Barred ByRule, opinions = []} `shouldBe` Ready

    describe "an approval" $ do
        it "is missing until the approver gives one that names a commit" $ do
            open approvable {opinions = []} `shouldBe` Ready
            open approvable {opinions = [ofNoCommit]}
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
        it "never counts where GitHub decides, whoever's account the agents use" $
            [ settled NobodyAtWork GitHubDecides repo {viewer} (pull (UpForMerge approvable))
            | viewer <- [agent, approver]
            ]
                `shouldBe` [Ready, Ready]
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
        it "leaves the merge to GitHub only when it is missing" $
            parseApprover Nothing `shouldBe` GitHubDecides
        it "names nobody when it is blank" $
            map (parseApprover . Just) ["", " \n\t"]
                `shouldBe` replicate 2 (NoApprover NotNamed)
        it "names nobody when it holds anything but one login" $
            map
                (parseApprover . Just)
                ["ana\nbob\n", "ana bob", "@ana", "acme/ana", "# ana", "ána"]
                `shouldBe` replicate 6 (NoApprover NotOneLogin)

    describe "the approver's words" $ do
        let wanting = approvable {opinions = [wantsChanges]}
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
        it "are a comment to answer, after an approval or without one" $ do
            open approvable {said = [says approver 101]} `shouldBe` Commented (at 101)
            open (blocked [check "ci-ok" Failed] approvable) {said = [says approver 101]}
                `shouldBe` Commented (at 101)
            open approvable {opinions = [], said = [says approver 70]}
                `shouldBe` Commented (at 70)
        it "go with the approved state when written in the approval itself" $
            open approvable {said = [says approver 100]}
                `shouldBe` Approved (Approval approvedSha (at 100)) [says approver 100]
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
            open approvable {said = [says approver 99, says approver 101, says agent 102]}
                `shouldBe` Approved (Approval approvedSha (at 100)) [says approver 101]
        it "are a comment to answer when GitHub left out some since the approval" $
            [open approvable {saidSince = Just (at time)} | time <- [100, 101]]
                `shouldBe` [open approvable, Commented (at 101)]

    describe "a PR with its conflict taken off" $
        it "is where it would stand without the conflict" . hedgehog $ do
            (facts, green) <- forAll genApprovable
            opinions <- forAll (Gen.element [green.opinions, [wantsChanges], []])
            late <- forAll (Gen.subsequence [says approver 400])
            ci <- forAll (Gen.maybe Gen.enumBounded)
            let others = filter ((/= "ci-ok") . (.name)) green.checks
                -- GitHub refuses a merge while a required check has not passed.
                barred = not (null facts.required) && ci /= Just Passed
                free =
                    green
                        { opinions
                        , said = late <> green.said
                        , checks = map (check "ci-ok") (toList ci) <> others
                        , mergeability = if barred then Barred ByRule else Mergeable
                        }
                judged gate = gate (Approver approver) facts . pull . UpForMerge
                kind = kindOf (settledBy facts free)
            cover 5 "changes" (kind == "changes")
            cover 5 "words" (kind == "words")
            cover 5 "red" (kind == "red")
            cover 5 "neither" (kind == "neither")
            judged gatesBehindConflict free {mergeability = Conflicted}
                === judged gates free

    describe "the sighting of the roadmap" $ do
        for_ sightings $ \(state, seen) ->
            it ("of " <> show state) $
                seenAs state `shouldBe` seen

    describe "approved" $ do
        it "needs every gate: weaken any one and it is gone" . hedgehog $ do
            (facts, green) <- forAll genApprovable
            cover
                20
                "with words since the approval"
                (any (\s -> s.author == Just approver && s.at >= at 100) green.said)
            assert (isApproved (settledBy facts green))
            for_ weakened $ \(gate, weaken) -> do
                annotate gate
                let (owner, who, facts', stage) = weaken facts green
                assert (not (isApproved (settled owner who facts' (pull stage))))

        it "is every PR approved that GitHub merges, and no other" . hedgehog $ do
            (facts, green) <- forAll genApprovable
            mergeability <- forAll genMergeability
            checks <- forAll genChecks
            let state = settledBy facts green {mergeability, checks}
            cover 20 "merged by GitHub" (mergeability == Mergeable)
            isApproved state === (mergeability == Mergeable)

        it "does not turn on a check nobody requires" . hedgehog $ do
            (facts, green) <- forAll genApprovable
            mergeability <- forAll genMergeability
            ci <- forAll Gen.enumBounded
            let withOthers = do
                    others <- filter ((/= "ci-ok") . (.name)) <$> forAll genChecks
                    pure . settledBy facts {required = [ciOk]} $
                        green {mergeability, checks = check "ci-ok" ci : others}
            one <- withOthers
            other <- withOthers
            one === other

        it "is never reached, nor held, without an approval that counts" . hedgehog $ do
            (facts, green) <- forAll genApprovable
            mergeability <- forAll genMergeability
            checks <- forAll genChecks
            opinions <-
                forAll . Gen.element $
                    [ []
                    , [wantsChanges]
                    , [Opinion (Just someone) Approves (at 100) (Just approvedSha)]
                    , [ofNoCommit]
                    ]
            owner <-
                forAll (Gen.element (NobodyAtWork : map OnHold [minBound ..]))
            let state =
                    settled owner (Approver approver) facts . pull . UpForMerge $
                        green {mergeability, checks, opinions}
            annotateShow state
            assert (not (isApproved state) && state `notElem` map Held [minBound ..])

        it "never survives later words of the approver without a later answer"
            . hedgehog
            $ do
                (facts, green) <- forAll genApprovable
                later <- forAll (Gen.integral (Range.linear 301 900))
                let with more = settledBy facts green {said = more <> green.said}
                with [says approver later] === Commented (at later)
                assert (isApproved (with [says approver later, says agent (later + 1)]))

-- | What such a state asks of an agent, if anything.
kindOf :: PullState -> String
kindOf = \case
    ChangesRequested _ -> "changes"
    Commented _ -> "words"
    Red _ -> "red"
    Merged _ -> "neither"
    Closed -> "neither"
    OtherBase _ -> "neither"
    Draft -> "neither"
    Conflicting -> "neither"
    ChecksRunning -> "neither"
    CheckMissing _ -> "neither"
    Ready -> "neither"
    Blocked _ -> "neither"
    Held _ -> "neither"
    Approved _ _ -> "neither"

-- | Where a PR up for merge stands in this repository, with nobody at work on it.
settledBy :: RepoFacts -> OpenFacts -> PullState
settledBy facts = settled NobodyAtWork (Approver approver) facts . pull . UpForMerge

-- | Each state, and how the roadmap keeps it.
sightings :: [(PullState, Roadmap.Seen)]
sightings =
    [ (Merged (at 9), Roadmap.Merged)
    , (Closed, Roadmap.SeenUnmerged Roadmap.Closed)
    , (OtherBase OverThere, Roadmap.SeenUnmerged Roadmap.Closed)
    , (OtherBase DraftThere, unfinished Roadmap.NeedsWork)
    , (OtherBase OpenThere, obstacle Roadmap.OtherBase)
    , (Draft, unfinished Roadmap.NeedsWork)
    , (Red ("ci-ok" :| []), unfinished Roadmap.NeedsWork)
    , (ChecksRunning, unfinished Roadmap.ChecksRunning)
    , (CheckMissing ("ci-ok" :| []), unfinished Roadmap.ChecksRunning)
    , (Conflicting, obstacle Roadmap.Conflicting)
    , (ChangesRequested (at 9), obstacle Roadmap.ChangesRequested)
    , (Commented (at 9), obstacle Roadmap.Commented)
    , (Ready, obstacle Roadmap.NotApproved)
    ,
        ( Approved (Approval approvedSha (at 9)) []
        , Roadmap.SeenUnmerged Roadmap.CanMerge
        )
    ]
        <> [(Blocked block, obstacle Roadmap.Blocked) | block <- [minBound ..]]
        <> [(Held hold, obstacle Roadmap.AgentAtWork) | hold <- [minBound ..]]
  where
    unfinished = Roadmap.SeenUnmerged . Roadmap.Unfinished
    obstacle = Roadmap.SeenUnmerged . Roadmap.Cannot . Roadmap.HasObstacle

genMergeability :: Gen Mergeability
genMergeability =
    Gen.choice [pure Mergeable, pure Conflicted, Barred <$> Gen.enumBounded]

runAt :: Text -> Maybe Integer -> Outcome -> Reported
runAt name started outcome = (check name outcome) {started = at <$> started}

genRun :: Text -> [Outcome] -> Gen Reported
genRun name outcomes =
    runAt name
        <$> Gen.maybe (Gen.integral (Range.linear 0 9000))
        <*> Gen.element outcomes

genChecks :: Gen [Reported]
genChecks =
    Gen.list
        (Range.linear 0 4)
        (check <$> Gen.element ["ci-ok", "lint", "docs"] <*> Gen.enumBounded)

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
    , ("merged", atStage (MergedAt (at 0)))
    , ("closed", atStage ClosedUnmerged)
    , ("other base", atStage (BasedOn (Branch "epic/x") OpenThere))
    , ("draft", atStage InDraft)
    , ("behind main", onPull (\green -> green {mergeability = Barred BehindMain}))
    , ("a rule", onPull (\green -> green {mergeability = Barred ByRule}))
    , ("conflict", onPull (\green -> green {mergeability = Conflicted}))
    , ("no opinion", onPull (\green -> green {opinions = []}))
    ,
        ( "changes wanted"
        , onPull
            (\green -> green {opinions = [approval {verdict = WantsChanges, at = at 900}]})
        )
    ,
        ( "no commit"
        , onPull
            (\green -> green {opinions = [ofNoCommit]})
        )
    , ("base changed", onPull (\green -> green {baseChanged = Just (at 100)}))
    , ("words left out", onPull (\green -> green {saidSince = Just (at 101)}))
    ]
  where
    onPull change facts green = atStage (UpForMerge (change green)) facts green
    atStage stage facts _ = (NobodyAtWork, Approver approver, facts, stage)

-- | An approval that names no commit, so it counts for none.
ofNoCommit :: Opinion
ofNoCommit = Opinion (Just approver) Approves (at 100) Nothing

open :: OpenFacts -> PullState
open = settledBy repo

stateOf :: PullFacts -> PullState
stateOf = ownedBy NobodyAtWork

ownedBy :: OwnerAtWork -> PullFacts -> PullState
ownedBy owner = settled owner (Approver approver) repo

isApproved :: PullState -> Bool
isApproved = \case
    Approved _ _ -> True
    Merged _ -> False
    Closed -> False
    OtherBase _ -> False
    Draft -> False
    Conflicting -> False
    Red _ -> False
    ChangesRequested _ -> False
    Commented _ -> False
    ChecksRunning -> False
    CheckMissing _ -> False
    Ready -> False
    Blocked _ -> False
    Held _ -> False
