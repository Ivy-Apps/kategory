-- | @state chief roadmap draft@ over the doubles: what it makes on GitHub, and what it logs.
module App.Shell.RoadmapDraftSpec (spec) where

import App.Testlib.ItemDrafts
import App.Testlib.World
import Data.IORef (IORef)
import Data.Text qualified as Text
import Shared.Github.Rest (RestResponse (..), RestResult (..), headers)
import Shared.Stored.StepArtifact (
    Branch (..),
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact (prUrl)
import Shared.Testlib.Doubles.Github (
    Fault (..),
    Pull (..),
    Tracker (..),
    pullsOf,
 )
import Shared.Testlib.Spelled (httpStatus)
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
 )

spec :: Spec
spec = describe "state chief roadmap draft over the doubles" $ before draftWorld $ do
    it "opens the item's draft on a branch of its own, and sets it on the item" $ \world -> do
        chiefsItem world "lower" "engineer"
        before' <- loggedEvents world

        printed <- called world (drafting "lower")

        printed `shouldContain` ["its pull request: " <> itsUrl]
        loggedEvents world `gainedSince` before' `shouldReturn` ["roadmap_item_pr_set"]
        draftsNow world `shouldReturn` oneDraft

    it "makes only what is missing after a lost answer" $ \world -> do
        chiefsItem world "lower" "engineer"
        -- The branch is cut, and nobody hears of it.
        failing world [Nothing, Just LandsUnheard]
        lost <- loggingNothing world (state world (drafting "lower"))

        printed <- called world (drafting "lower")

        lost.code `shouldBe` 1
        printed `shouldContain` ["its pull request: " <> itsUrl]
        draftsNow world `shouldReturn` oneDraft

    it "does nothing for an item that has a pull request" $ \world -> do
        chiefsItem world "lower" "engineer"
        succeeds world ["roadmap", "change", "lower", "--pr", itsUrl]

        printed <- unchanged world (called world (drafting "lower"))

        printed `shouldContain` ["its pull request: " <> itsUrl]

    it "refuses a branch that holds other work" $ \world -> do
        chiefsItem world "lower" "engineer"
        tracking world $ \t -> t {refs = [(itsBranch, root) | (_, root) <- t.refs] <> t.refs}

        (said, _) <- unchanged world (refusal world "" (drafting "lower"))

        said `shouldSay` "it holds other work than the item's empty commit"

    it "refuses a 10x item whose name makes no epic, before any POST" $ \world -> do
        chiefsItem world "a/b" "10x-engineer"

        (said, _) <- unchanged world (refusal world "" (drafting "a/b"))

        said `shouldSay` "branch epic-a/b"

    it "says how long to wait when GitHub limits the writes" $ \world -> do
        chiefsItem world "lower" "engineer"
        failing world [Just (AnswersWith (throttledFor "120"))]

        ran <- loggingNothing world (state world (drafting "lower"))

        ran.code `shouldBe` 1
        ran `complainsOf` "Wait at least 2 min,"
        draftsNow world `shouldReturn` ([Branch "main"], [])
  where
    itsUrl = urlText (Artifact.prUrl firstPull)
    said `shouldSay` part = (part `Text.isInfixOf` said, said) `shouldBe` (True, said)
    oneDraft = ([itsBranch, Branch "main"], [(1, True)])
    throttledFor seconds =
        Responded
            (RestResponse (httpStatus 429) (headers [("retry-after", seconds)]) "")

-- | What this gives, the run's log and GitHub the same after it as before.
unchanged :: IORef World -> IO a -> IO a
unchanged world act = do
    tracker <- trackerNow world
    done <- loggingNothing world act
    trackerNow world `shouldReturn` tracker
    pure done

-- | GitHub's branches, and the number of each pull request from the item's, with whether it is a draft.
draftsNow :: IORef World -> IO ([Branch], [(Int, Bool)])
draftsNow world = shape <$> trackerNow world
  where
    shape t =
        ( map fst t.refs
        , [(fromIntegral number, pull.draft) | (number, pull) <- pullsOf itsBranch t]
        )

itsBranch :: Branch
itsBranch = Branch "roadmap-lower"
