module Facts.Roadmap.Workflows.MergeGuardSpec (spec) where

import Control.Monad (when)
import Data.Foldable (for_, toList)
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, runPureEff)
import Effectful.State.Static.Local (State, evalState)
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Facts.Roadmap.Testlib.RoadmapGen (Accepted (..), genAcceptedAfter)
import Facts.Roadmap.Workflows.MergeGuard
import Hedgehog (annotateShow, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Shared.Effects.Git (Git)
import Shared.Stored.StepArtifact (Branch (..), Sha (..), shaText)
import Shared.Testlib.Doubles.FileSystem (Disk (..))
import Shared.Testlib.Doubles.Git (
    Checkouts,
    Fetched (..),
    OtherTops (..),
    Worktree (..),
    noCheckouts,
    noTrees,
    runGitFetching,
 )
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the merge guard" $ do
    describe "of an item" $ do
        it "refuses an order not met with no read" $
            guarded unreadable stacked
                `shouldBe` Right (Right (Just (NeedsNotMerged (pure lower))))

        it "lets one started from main after its need merged through with no read" $
            guarded
                unreadable
                [added, prSet, seenMerged, addedUpper, building "one" upper []]
                `shouldBe` Right (Right Nothing)

        it "refuses a branch that lacks the final head, though the order is met" $
            guarded (Identity (Right Lacks)) (stacked <> [seenMerged])
                `shouldBe` Right (Right (Just (LacksHeads (pure lower))))

        it "ends as an error where the final head cannot be read" $
            guarded unreadable (stacked <> [seenMerged]) `shouldBe` Right (Left noNetwork)

        it
            "lets through only what has each need merged and each final head in its branch"
            . hedgehog
            $ do
                accepted <- forAll (genAcceptedAfter 12 (stacked <> [seenMerged]))
                let roadmap = accepted.roadmap
                item <- forAll (Gen.element (items roadmap))
                let heads = toList (finalHeads roadmap item.id)
                inBranch <- forAll (Gen.choice [pure heads, Gen.subsequence heads])
                let answer =
                        inRepo (allOnOrigin heads inBranch) $
                            mergeGuard (branchHolds tip) roadmap item.id
                    through = answer == Right Nothing
                annotateShow answer
                cover 10 "let through with a final head" (through && not (null heads))
                cover 5 "refused" (not through)
                when through $ do
                    let needed = Set.toList (item.after <> basesOf roadmap item.id)
                    filter (not . hasMerged roadmap) needed === []
                    for_ (basesOf roadmap item.id) $ \base ->
                        case progressOf roadmap base of
                            Landed landing -> assert (landing.head `elem` inBranch)
                            Unmerged _ -> assert False

    describe "whether a branch holds a commit" $ do
        it "holds one it was built on or merged in" $
            inRepo (allOnOrigin [sha] [sha]) (branchHolds tip sha) `shouldBe` Right Holds

        it "lacks one it only shares older history with" $
            inRepo (allOnOrigin [sha] []) (branchHolds tip sha) `shouldBe` Right Lacks

        it "fetches the two in one fetch where neither is here" $
            fetchesOf (allOnOrigin [sha] [sha]) (branchHolds tip sha)
                `shouldBe` Fetched [[tip, sha]]

        it "fetches only the one that is not here" $
            fetchesOf (allOnOrigin [sha] [sha]) {history = [tip]} (branchHolds tip sha)
                `shouldBe` Fetched [[sha]]

        it "fetches nothing where both are here" $
            fetchesOf (allOnOrigin [sha] [sha]) {history = [tip, sha]} (branchHolds tip sha)
                `shouldBe` Fetched []

        it "is an error where either commit cannot be fetched" $ do
            let without gone = (allOnOrigin [sha] [sha]) {onOrigin = filter (/= gone) [tip, sha]}
            inRepo (without tip) (branchHolds tip sha) `shouldBe` Left (notServed tip)
            inRepo (without sha) (branchHolds tip sha) `shouldBe` Left (notServed sha)

        it "is an error where the two share no history" $
            inRepo ((allOnOrigin [sha] [sha]) {mergeBases = []}) (branchHolds tip sha)
                `shouldBe` Left (shaText tip <> " and " <> shaText sha <> " share no history here")
  where
    guarded answer events =
        (\roadmap -> runIdentity (mergeGuard (const answer) roadmap upper))
            <$> decided events
    unreadable = Identity (Left noNetwork)
    noNetwork = "no network" :: Text
    notServed gone =
        "git fetch --quiet --no-write-fetch-head origin "
            <> Text.unwords (map shaText [tip, sha])
            <> ": fatal: remote error: upload-pack: not our ref "
            <> shaText gone

-- | The head of the pull request to merge, and where main was before all of them.
tip, root :: Sha
tip = otherSha
root = Sha "00000000000000000000000000000000000000aa"

{- | A repo that has none of the commits yet. Origin serves them all: the lower
heads, of which the branch at 'tip' holds the second list, and 'tip' itself.
-}
allOnOrigin :: [Sha] -> [Sha] -> Worktree
allOnOrigin lowers inBranch =
    Worktree
        { gitDir = Right "/work/.git"
        , head = Nothing
        , branch = Nothing
        , numstats = []
        , origin = Just "https://github.com/acme/widgets"
        , history = []
        , onOrigin = tip : lowers
        , pullHeads = []
        , committed = []
        , mergeBases =
            [ ((tip, Branch (shaText low)), if low `elem` inBranch then low else root)
            | low <- lowers
            ]
        , trees = noTrees
        , originBranches = []
        , originTips = []
        , reaches = Map.empty
        }

inRepo :: Worktree -> Eff OnGit a -> a
inRepo worktree = fst . withFetches worktree

fetchesOf :: Worktree -> Eff OnGit a -> Fetched
fetchesOf worktree = snd . withFetches worktree

type OnGit = '[Git, State OtherTops, State Checkouts, State Disk]

withFetches :: Worktree -> Eff OnGit a -> (a, Fetched)
withFetches worktree =
    runPureEff
        . evalState (Disk Map.empty Set.empty "/work")
        . evalState noCheckouts
        . evalState (OtherTops [])
        . runGitFetching worktree
