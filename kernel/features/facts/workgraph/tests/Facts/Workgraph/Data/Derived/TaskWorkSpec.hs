module Facts.Workgraph.Data.Derived.TaskWorkSpec (spec) where

import Data.Map.Strict qualified as Map
import Facts.Workgraph.Data.Derived.TaskWork (Notes (..), PlanDraft (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.StepArtifact (TaskId (..), Url (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.Merge (leftWins)
import Shared.Testlib.TextGen (genText)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Workgraph.Data.Derived.TaskWork"
    $ it
        "a task fan-out's notes: a side's wakes append, its heads and an open draft win, and the empty notes change nothing"
        . hedgehog
    $ do
        one <- forAll genTaskNotes
        other <- forAll genTaskNotes
        third <- forAll genTaskNotes
        let both = one <> other
            none = mempty
            shared = Map.intersectionWith (,) one.heads other.heads
        cover 10 "a task seen at two commits" (any (uncurry (/=)) shared)
        cover 10 "one draft open" (one.draft /= other.draft)
        both.held === one.held <> other.held
        leftWins one.heads other.heads both.heads
        (both.draft == Drafting)
            === (Drafting `elem` [one.draft, other.draft])
        both <> third === one <> (other <> third)
        (none <> one, one <> none) === (one, one)

-- | Notes over a few ids, so two of them often share a task.
genTaskNotes :: Gen Notes
genTaskNotes =
    Notes
        <$> Gen.list (Range.linear 0 3) ((,) <$> genTask <*> (Url <$> genText))
        <*> Gen.map (Range.linear 0 4) ((,) <$> genTask <*> genSha)
        <*> Gen.element [Drafting, Closed]
  where
    genTask = TaskId . tshow <$> Gen.element [1 .. 6 :: Int]
