-- | Generators of slices and of a task's state.
module Facts.Workgraph.Testlib.SliceGen (
    genSlice,
    genFixProblem,
    genSliceMove,
    sliceOf,
    genDepsEdit,
    genTaskState,
) where

import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Workgraph.Data.Stored.Slice (
    Slice (..),
    SliceJob (..),
    SliceMove (..),
 )
import Facts.Workgraph.Data.Stored.TaskState (DepsEdit (..), TaskState (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.Problem (Problem (..))
import Shared.Stored.StepArtifact (Label (..), Url (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.IdGen (genSliceId, genTaskId, genVerdictKey)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.PathGen (genAbsPath, genLineCounts)
import Shared.Testlib.Spelled (sliceId, titled)
import Shared.Testlib.TextGen (genNonBlank, genText)

-- | Any slice move, of every case.
genSliceMove :: Gen SliceMove
genSliceMove =
    Gen.choice
        [ WorkerSent <$> genIJsonNatural
        , pure WorkerStopped
        , WorkerEnded
            <$> genIJsonNatural
            <*> Gen.enumBounded
            <*> Gen.set (Range.linear 0 3) Gen.enumBounded
        , SliceMerged <$> genSha <*> Gen.maybe genLineCounts
        , WorktreeCut <$> genAbsPath
        ]

genTaskState :: Gen TaskState
genTaskState =
    Gen.choice
        [ InCi . Url <$> genText
        , InReview . Url <$> genText
        , Merged . Url <$> genText
        , Kept . Url <$> genText
        , Round . Url <$> genText
        , Parked <$> genText <*> Gen.maybe (Url <$> genText)
        , Delivered . Url <$> genText
        ]

-- | A slice waiting on none to a few others, its brief one line, building or fixing.
genSlice :: Gen Slice
genSlice =
    Slice
        <$> genSliceId
        <*> Gen.list (Range.linear 0 3) genSliceId
        <*> genNonBlank
        <*> Gen.choice
            [pure Builds, Fixes <$> Gen.nonEmpty (Range.linear 1 3) genFixProblem]

-- | A problem a fix slice fixes: a review row or an unmet requirement, never a failing check.
genFixProblem :: Gen Problem
genFixProblem =
    Gen.choice
        [Row . Label <$> Gen.element ["A", "B", "C"], Unmet <$> genVerdictKey]

-- | The slice of this id waiting on these, briefed to build it.
sliceOf :: Text -> [Text] -> Slice
sliceOf slice deps = Slice (sliceId slice) (map sliceId deps) (titled ("build " <> slice)) Builds

-- | A base change's dependencies: kept, or set to none to a few, any task of ids t1 to t5.
genDepsEdit :: Gen DepsEdit
genDepsEdit =
    Gen.choice
        [ pure DepsKept
        , DepsSet . Set.fromList <$> Gen.list (Range.linear 0 3) genTaskId
        ]
