module Processes.RoadmapStart.Logic.DraftSpec (spec) where

import Data.Functor.Identity (Identity (..))
import Data.Maybe (isNothing)
import Effectful (runPureEff)
import Effectful.State.Static.Local (runState)
import Facts.Roadmap.Api (Role (..))
import Facts.Roadmap.Testlib.Fixtures (itemId, itemOf, lower)
import Hedgehog (Gen, annotateShow, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.RoadmapStart.Api
import Processes.RoadmapStart.Testlib.DraftReads (acme, replyFrom, repository)
import Shared.Effects.Github (restPost)
import Shared.Github.Answer (classify)
import Shared.Github.PrView (PrView (..))
import Shared.Github.PullRequest (PrState (..))
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.MergedTree (TreeId (..))
import Shared.Stored.StepArtifact (
    Branch (..),
    PrAddress (..),
    Sha (..),
 )
import Shared.Testlib.Doubles.Github (
    Fault (..),
    Tracker (..),
    runGhScripted,
 )
import Shared.Testlib.Doubles.Github qualified as Double
import Shared.Testlib.Spelled (fromRight', httpStatus)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "the branch of an item's draft" $ do
        it "is the roadmap's for an engineer" $
            branchFor Engineer lower `shouldBe` Right (Branch "roadmap-lower")

        it "is an epic's for a 10x" $
            branchFor TenXEngineer lower `shouldBe` Right (Branch "epic-lower")

        it "is refused for a name git does not take" $
            draftBranch (const (Identity Nothing)) Engineer (itemId "a..b")
                `shouldBe` Identity (Left (NoBranchName "roadmap-a..b"))

        it "is refused for a 10x when the name makes no epic" $
            branchFor TenXEngineer (itemId "a/b") `shouldBe` Left (NoBranchName "epic-a/b")

        it "may hold a slash for an engineer" $
            branchFor Engineer (itemId "a/b") `shouldBe` Right (Branch "roadmap-a/b")

    describe "the first step of a draft" $ do
        it "is the commit when the branch does not exist" $
            first' nothingYet `shouldBe` Right (Send MakeCommit)

        it "is the commit again when the branch of a closed pull request is deleted" $
            first' nothingYet {pulls = [pull {state = ClosedPr}]}
                `shouldBe` Right (Send MakeCommit)

        it "is the pull request when the branch is at the item's empty commit" $
            first' (at emptyCommit) `shouldBe` Right (Send OpenPull)

        it "is to log the open pull request, whatever the branch holds by now" $
            first' (at work) {pulls = [pull]} `shouldBe` Right (LogPull (PrAddress acme 7))

        it "takes no pull request from a fork" $
            first' nothingYet {pulls = [pull {fromFork = True}]}
                `shouldBe` Right (Send MakeCommit)

        it "takes no pull request to another branch than the default one" $
            first' (at work) {pulls = [pullTo (Branch "dev")]}
                `shouldBe` Left (BranchTaken branch Nothing)

        it "is refused on other work, and names the pull request to reopen" $
            first'
                (at work)
                    { pulls = [pull {state = ClosedPr}, pull {number = 5, state = ClosedPr}]
                    }
                `shouldBe` Left (BranchTaken branch (Just (PrAddress acme 7)))

        it "names no merged pull request to reopen" $
            first' (at work) {pulls = [pull {state = MergedPr}]}
                `shouldBe` Left (BranchTaken branch Nothing)

        it "is refused on the empty commit of another item" $
            first' (at emptyCommit {message = "Roadmap item\n\nRoadmap-Item: lower-2"})
                `shouldBe` Left (BranchTaken branch Nothing)

        it "is refused on a commit that names the item and changes files" $
            first' (at emptyCommit {parents = [Parent (TreeId "changed")]})
                `shouldBe` Left (BranchTaken branch Nothing)

        it "is refused on a merge that names the item" $
            first' (at emptyCommit {parents = [Parent sameTree, Parent sameTree]})
                `shouldBe` Left (BranchTaken branch Nothing)

    describe "a draft run again until it is through" $
        it "makes one branch and one draft, and does nothing more after" $
            hedgehog $ do
                faults <- forAll genFaults
                let (reached, begun) = drafted repository {faults}
                    -- Each run that does not get through meets a fault, so one more than those does.
                    (done, after) =
                        iterate (drafted . snd) (Nothing, repository {faults})
                            !! (length faults + 1)
                annotateShow after

                -- Measured over 20000 runs: 9%, 22%, 25% and 13%.
                cover 2 "stopped with no commit" (length begun.commits == 1)
                cover
                    10
                    "stopped at the commit"
                    (length begun.commits == 2 && length begun.refs == 1)
                cover 10 "stopped at the branch" (length begun.refs == 2 && null begun.entries)
                cover
                    4
                    "its pull request landed unheard"
                    (not (null begun.entries) && isNothing reached)
                done === Just (PrAddress acme 1)
                map fst after.refs === [branch, Branch "main"]
                [(n, p.draft, p.base) | (n, p) <- Double.pullsOf branch after]
                    === [(1, True, Branch "main")]
                drafted after {faults = []} === (done, after {faults = []})
  where
    branchFor role = runIdentity . draftBranch (Identity . Just . Branch) role
    first' = firstStep lower branch
    at tip = nothingYet {tip = Just tip}
    pull = pullTo (Branch "main")
    pullTo base =
        BranchPull
            { number = 7
            , state = OpenPr
            , base
            , fromFork = False
            }
    work =
        BranchTip
            { message = "Build it"
            , tree = TreeId "new"
            , parents = [Parent sameTree]
            }
    emptyCommit =
        BranchTip
            { message = "Roadmap item lower\n\nRoadmap-Item: lower\n"
            , tree = sameTree
            , parents = [Parent sameTree]
            }
    sameTree = TreeId "same"

-- | The repository has moved on from the tree the item's commit was made on.
nothingYet :: Shown
nothingYet =
    Shown
        { repo = acme
        , main =
            DefaultBranch {name = Branch "main", sha = Sha "tip", tree = TreeId "moved on"}
        , tip = Nothing
        , pulls = []
        }

{- | One run of the draft against the repository: it stops at the first POST that
GitHub does not take. Its pull request, if it got through, and the repository after.
-}
drafted :: Tracker -> (Maybe PrAddress, Tracker)
drafted tracker = go tracker (fromRight' (firstStep lower branch shown))
  where
    shown = fromRight' (parseShown (replyFrom branch tracker))
    go now = \case
        LogPull pr -> (Just pr, now)
        Send post -> case sent post now of
            (result, after) ->
                either
                    (const (Nothing, after))
                    (go after . fromRight' . stepAfter shown.repo post)
                    (classify result)
    sent post now =
        runPureEff
            . runState now
            . runGhScripted Nothing (PrViewFailed "") (\_ _ -> Nothing)
            . uncurry restPost
            $ postOf (itemOf lower) branch shown post

{- | What meets each POST in turn. The first ones go through, up to two, so that
each of a run's three POSTs is the first to fail about as often.
-}
genFaults :: Gen [Maybe Fault]
genFaults =
    (<>)
        <$> Gen.list (Range.constant 0 2) (pure Nothing)
        <*> Gen.list (Range.constant 0 6) genFault

-- | None, else the POST lands and its response is lost, or nothing lands.
genFault :: Gen (Maybe Fault)
genFault =
    Gen.frequency
        [ (2, pure Nothing)
        , (2, pure (Just LandsUnheard))
        , (1, pure (Just (AnswersWith RestTimeout)))
        , (1, pure (Just (AnswersWith throttled)))
        ]
  where
    throttled = Responded (RestResponse (httpStatus 429) (headers []) "")

branch :: Branch
branch = Branch "roadmap-lower"
