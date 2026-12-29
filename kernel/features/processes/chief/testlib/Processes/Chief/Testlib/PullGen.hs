-- | A PR the approver approved with every gate green, and generators of more.
module Processes.Chief.Testlib.PullGen (
    approver,
    agent,
    someone,
    at,
    headSha,
    approvedSha,
    mainSha,
    ciOk,
    repo,
    api,
    web,
    pull,
    approvable,
    blocked,
    approval,
    wantsChanges,
    says,
    check,
    genApprovable,
    settled,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Chief.Logic.Pull
import Shared.Stored.Login (Login (..))
import Shared.Stored.StepArtifact (Branch (..), Repo (..), Sha (..))

approver, agent, someone :: Login
approver = Login "ana"
agent = Login "acme-agent"
someone = Login "bob"

-- | This many seconds into the day.
at :: Integer -> UTCTime
at seconds = addUTCTime (fromInteger seconds) (UTCTime (fromGregorian 2026 1 2) 0)

headSha, approvedSha, mainSha :: Sha
headSha = Sha (Text.replicate 40 "a")
approvedSha = Sha (Text.replicate 40 "b")
mainSha = Sha (Text.replicate 40 "c")

-- | GitHub Actions' check @ci-ok@, required from that app.
ciOk :: Required
ciOk = Required "ci-ok" (Just 15368)

-- | Two repositories of one owner.
api, web :: Repo
api = Repo "acme" "api"
web = Repo "acme" "web"

repo :: RepoFacts
repo =
    RepoFacts
        { viewer = agent
        , defaultBranch = Branch "main"
        , required = [ciOk]
        , mainHead = mainSha
        , mainChecks = [check "ci-ok" Passed]
        }

pull :: Stage -> PullFacts
pull = PullFacts headSha

-- | Pushed at 50 by the agent, approved at 100.
approvable :: OpenFacts
approvable =
    OpenFacts
        { branch = Branch "fix/a"
        , mergeability = Mergeable
        , checks = [check "ci-ok" Passed]
        , opinions = [approval]
        , said = []
        , saidSince = Nothing
        , pushes = [(agent, at 50)]
        , baseChanged = Nothing
        , otherSuites = []
        , committed = Nothing
        }

-- | GitHub refuses the merge by a rule, as while a required one of these has not passed.
blocked :: [Reported] -> OpenFacts -> OpenFacts
blocked checks facts = facts {mergeability = Barred ByRule, checks}

approval :: Opinion
approval = Opinion (Just approver) Approves (at 100) (Just approvedSha)

wantsChanges :: Opinion
wantsChanges = approval {verdict = WantsChanges}

says :: Login -> Integer -> Said
says login seconds = Said (Just login) (at seconds) Nothing ["Why this way?"]

check :: Text -> Outcome -> Reported
check name =
    Reported
        name
        (CheckRun (Just 15368) (Just "Check") (Just "pull_request"))
        (Just (at 60))

-- | Where the PR stands, whoever is at work on it told.
settled :: OwnerAtWork -> Approver -> RepoFacts -> PullFacts -> PullState
settled owner who facts pr = case gates who facts pr of
    Settled state -> state
    NeedsOwner green -> settle green owner

{- | Facts under which every gate but the owner's holds, with what must not
matter around them: other people's words and opinions, checks nobody requires,
the default branch's checks, and the approver's words, settled, in the approval
itself or answered.
-}
genApprovable :: Gen (RepoFacts, OpenFacts)
genApprovable = do
    otherChecks <-
        Gen.list
            (Range.linear 0 3)
            (check <$> Gen.element ["lint", "docs"] <*> Gen.enumBounded)
    required <- Gen.element [[ciOk], []]
    ci <- if null required then Gen.enumBounded else pure Passed
    onMain <- Gen.enumBounded
    inApproval <- Gen.subsequence [says approver 100]
    settledWords <- Gen.list (Range.linear 0 3) (saysWithin approver 0 99)
    others <- Gen.list (Range.linear 0 3) (saysWithin someone 0 900)
    answered <- Gen.list (Range.linear 0 2) (saysWithin approver 101 200)
    reply <- saysWithin agent 201 300
    changed <- Gen.maybe (Gen.integral (Range.linear 0 99))
    since <- Gen.maybe (Gen.integral (Range.linear 0 100))
    outsider <- Gen.element [Approves, WantsChanges]
    opinions <-
        Gen.shuffle [approval, Opinion (Just someone) outsider (at 150) (Just headSha)]
    said <-
        Gen.shuffle
            ( settledWords
                <> inApproval
                <> others
                <> answered
                <> [reply | not (null answered)]
            )
    pure
        ( repo {required, mainChecks = [check "ci-ok" onMain]}
        , approvable
            { checks = check "ci-ok" ci : otherChecks
            , opinions
            , said
            , saidSince = at <$> since
            , baseChanged = at <$> changed
            }
        )
  where
    -- Words said from one of these seconds to the other.
    saysWithin login from to = says login <$> Gen.integral (Range.linear from to)
