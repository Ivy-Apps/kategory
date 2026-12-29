-- | Generators of what a review reads: its sources and the diff's files.
module Facts.Review.Testlib.SourceGen (
    genSource,
    genSourceOf,
    genDiffFile,
    genFiltered,
    genAnyLine,
    hunkLines,
) where

import Facts.Review.Data.Stored.BodyKind qualified as Log (BodyKind (..))
import Facts.Review.Data.Stored.Source (Hunk (..))
import Facts.Review.Data.Stored.Source qualified as Log (
    Change (..),
    Diff (..),
    DiffFile (..),
    Filter,
    Source (..),
    SourceKind (..),
 )
import Facts.Review.Testlib.ConversationGen (
    genAssociation,
    genAuthor,
    genConversation,
 )
import Facts.Review.Testlib.FindingGen qualified as Review
import Facts.Review.Testlib.Fixtures (line)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Line)
import Shared.Stored.StepArtifact (Branch (..))
import Shared.Testlib.ArtifactGen (genSha)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.PathGen (genLines)
import Shared.Testlib.TextGen (genText)

-- | The diff's index of a few files, or a text of any kind, empty too.
genSource :: Gen Log.Source
genSource = Gen.enumBounded >>= genSourceOf

{- | A source of the kind: the diff's index of a few files, or a text, empty
too. Earlier threads are a text, as an older kernel logged them, or the
conversation; the PR body a text so, or the description with its author.
-}
genSourceOf :: Log.SourceKind -> Gen Log.Source
genSourceOf = \case
    Log.DiffIndexKind ->
        Log.DiffIndex
            <$> ( Log.Diff
                    <$> Gen.maybe (Branch <$> genText)
                    <*> Gen.maybe genSha
                    <*> Gen.maybe Review.genRound
                    <*> Gen.list (Range.linear 0 3) genDiffFile
                    <*> Gen.maybe genLines
                )
    Log.BodyOf Log.EarlierThreads ->
        Gen.choice
            [ Log.Body Log.EarlierThreads <$> genText
            , Log.Conversation <$> genConversation genText
            ]
    Log.BodyOf Log.PrBody ->
        Gen.choice
            [ Log.Body Log.PrBody <$> genText
            , Log.Description <$> genAuthor <*> genAssociation <*> genText
            ]
    Log.BodyOf kind -> Log.Body kind <$> genText

genDiffFile :: Gen Log.DiffFile
genDiffFile =
    Log.DiffFile
        <$> Review.genPath
        <*> Gen.choice
            [ pure Log.Added
            , pure Log.Modified
            , pure Log.Deleted
            , Log.Renamed <$> Review.genPath
            , Log.Copied <$> Review.genPath
            , pure Log.TypeChanged
            ]
        <*> Gen.maybe Gen.enumBounded
        <*> Review.genTestMarks
        <*> Gen.list (Range.linear 0 3) (Hunk <$> genIJsonNatural <*> genIJsonNatural)

-- | A file's filter: none as often as one, as a reviewer reads half the diff.
genFiltered :: Gen (Maybe Log.Filter)
genFiltered = Gen.choice [pure Nothing, Just <$> Gen.enumBounded]

-- | A line near the few lines a small generated diff holds, from 1.
genAnyLine :: Gen Line
genAnyLine = line <$> Gen.integral (Range.linear 1 40)

-- | Every line the hunks hold, from 1: a hunk of count 0 holds none.
hunkLines :: [Hunk] -> [Natural]
hunkLines fileHunks =
    [n | h <- fileHunks, n <- takeWhile (< h.start + h.count) [max 1 h.start ..]]
