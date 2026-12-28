-- | A part of the diff the lead gives its own reviewers.
module Facts.Review.Data.Stored.Shard (
    Shard (..),
    ShardScope (..),
) where

import Data.List.NonEmpty (NonEmpty (..))
import Shared.Stored.FilePath (Path)
import Shared.Stored.Id (ShardId)
import Shared.Stored.StepArtifact (NonBlank)

{- | A part of the diff the lead gives its own reviewers: the files they
review and the files they read for context.
-}
data Shard = Shard
    { id :: ShardId
    , title :: NonBlank
    , why :: NonBlank
    , assigned :: NonEmpty Path
    , context :: [Path]
    , ports :: [Path]
    -- ^ The files or directories whose code the shard's moves or rewrites: the bug lanes check it keeps their inputs.
    , scope :: ShardScope
    }
    deriving stock (Eq, Show)

{- | What of a shard's code its reviewers judge: all of it, or only its
tests, which the single lanes skip ("Facts.Review.Logic.Evolve.plants"), as
tests hold none of their bugs. The lead judges a shard tests-only: one
holding goldens, schemas, fixtures that encode behaviour, seed data or
credential-like files is not, as the blockers lane's sweep would skip them.
-}
data ShardScope = Whole | TestsOnly
    deriving stock (Eq, Show, Enum, Bounded)
