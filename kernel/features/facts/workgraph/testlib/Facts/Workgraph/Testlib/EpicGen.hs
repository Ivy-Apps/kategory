-- | Generators of an epic's moves.
module Facts.Workgraph.Testlib.EpicGen (
    genEpicMove,
) where

import Facts.Workgraph.Data.Stored.EpicMove (EpicMove (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Shared.Stored.StepArtifact (Branch (..), Url (..))
import Shared.Testlib.TaskGen (genRepo)
import Shared.Testlib.TextGen (genText)

-- | Any epic move: an open on a repo and branch, a ready with its PR, a merge.
genEpicMove :: Gen EpicMove
genEpicMove =
    Gen.choice
        [ Opens <$> genRepo <*> (Branch <$> genText)
        , Readies . Url <$> genText
        , pure Merges
        ]
