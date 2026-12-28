-- | What a review reads, as gather logs it: the diff, and the texts beside it.
module Facts.Review.Data.Stored.Source (
    Source (..),
    SourceOrigin (..),
    sourceOriginText,
    SourceKind (..),
    sourceKind,
    sourceKindText,
    Diff (..),
    DiffFile (..),
    Change (..),
    ChangeCase (..),
    changeCase,
    changeCaseText,
    Filter (..),
    filterName,
    TestMarks (..),
    AttrState (..),
    Hunk (..),
) where

import Data.Text (Text)
import Facts.Review.Data.Stored.BodyKind (BodyKind (..), bodyKindText)
import Facts.Review.Data.Stored.Conversation (Association, Author, Conversation)
import Facts.Review.Data.Stored.Finding (Round)
import Facts.Review.Data.Stored.Finding qualified as Finding (Lines)
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Path)
import Shared.Stored.LineCounts (Lines)
import Shared.Stored.StepArtifact (Branch, Sha)

-- | Gathered by this run, or inherited from its parent engineer run.
data SourceOrigin = Gathered | Inherited
    deriving stock (Eq, Show, Enum, Bounded)

sourceOriginText :: SourceOrigin -> Text
sourceOriginText = \case
    Gathered -> "gathered"
    Inherited -> "inherited"

{- | What the reviewers read besides the code: the diff's index, a text of
one kind, the PR's conversation as data, which stands for the
'EarlierThreads' kind, or the PR's description with its author and their
tie to the repository, which stands for the 'PrBody' kind. A log an older
kernel wrote holds either kind as a text. A gather logs each required kind
once and an optional one only when found
('Facts.Review.Logic.Log.gatherComplete').
-}
data Source
    = DiffIndex Diff
    | Body BodyKind Text
    | Conversation Conversation
    | Description Author Association Text
    deriving stock (Eq, Show)

{- | The diff under review as gather read it: the ref it was read from,
the commit it ends at, the latest round that posted on its PR, and its
files.
-}
data Diff = Diff
    { base :: Maybe Branch
    -- ^ As @ctx diff@ took it. None in a log an older kernel wrote, which did not log it.
    , headSha :: Maybe Sha
    -- ^ None in a log an older kernel wrote, which did not log it.
    , lastPosted :: Maybe Round
    -- ^ None before any round posted, and on a diff with no PR.
    , files :: [DiffFile]
    , lines :: Maybe Lines
    {- ^ From the base to the head, as @git diff --numstat@ counts them. None
    when git could not count them, and in a log an older kernel wrote.
    -}
    }
    deriving stock (Eq, Show)

-- | A 'Source''s kind alone, without its files or text.
data SourceKind = DiffIndexKind | BodyOf BodyKind
    deriving stock (Eq, Ord, Show)

{- | 'DiffIndexKind', then each 'BodyKind' in order, so 'parseByName' reads
every kind. The same order as 'Ord''s.
-}
instance Bounded SourceKind where
    minBound = DiffIndexKind
    maxBound = BodyOf maxBound

instance Enum SourceKind where
    fromEnum = \case
        DiffIndexKind -> 0
        BodyOf kind -> 1 + fromEnum kind
    toEnum = \case
        0 -> DiffIndexKind
        n -> BodyOf (toEnum (n - 1))

    -- The default runs past 'maxBound': it counts up 'Int's.
    enumFrom from = enumFromTo from maxBound

sourceKind :: Source -> SourceKind
sourceKind = \case
    DiffIndex _ -> DiffIndexKind
    Body kind _ -> BodyOf kind
    Conversation _ -> BodyOf EarlierThreads
    Description {} -> BodyOf PrBody

-- | As the log's @source@ key spells it.
sourceKindText :: SourceKind -> Text
sourceKindText = \case
    DiffIndexKind -> "diff_index"
    BodyOf kind -> bodyKindText kind

{- | A file of the diff: how it changed, the filter that marked it, if one
did, what marks its test code, and its hunks.
-}
data DiffFile = DiffFile
    { path :: Path
    , change :: Change
    , filtered :: Maybe Filter
    , marks :: TestMarks
    , hunks :: [Hunk]
    }
    deriving stock (Eq, Show)

-- | A file's change as @git diff --name-status@ tells it: a rename or copy from its source path.
data Change = Added | Modified | Deleted | Renamed Path | Copied Path | TypeChanged
    deriving stock (Eq, Show)

-- | A 'Change''s case alone, without its source path.
data ChangeCase
    = AddedCase
    | ModifiedCase
    | DeletedCase
    | RenamedCase
    | CopiedCase
    | TypeChangedCase
    deriving stock (Eq, Show, Enum, Bounded)

changeCase :: Change -> ChangeCase
changeCase = \case
    Added -> AddedCase
    Modified -> ModifiedCase
    Deleted -> DeletedCase
    Renamed _ -> RenamedCase
    Copied _ -> CopiedCase
    TypeChanged -> TypeChangedCase

-- | As the log's @status@ key spells it.
changeCaseText :: ChangeCase -> Text
changeCaseText = \case
    AddedCase -> "added"
    ModifiedCase -> "modified"
    DeletedCase -> "deleted"
    RenamedCase -> "renamed"
    CopiedCase -> "copied"
    TypeChangedCase -> "type_changed"

{- | The kind of file no reviewer reads, as 'Facts.Review.Logic.Noise.classify'
marks it from the base tree's attributes and its defaults. A file of two kinds
is of the first, in this order.
-}
data Filter
    = -- | A tool wrote it: a lockfile, a source map (@linguist-generated@).
      Generated
    | -- | Code from elsewhere: @vendor/@, a minified file (@linguist-vendored@).
      Vendored
    | -- | A path the repo names as noise to its reviews (@review-noise@).
      Noise
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | As the log and the packet spell it.
filterName :: Filter -> Text
filterName = \case
    Generated -> "generated"
    Vendored -> "vendored"
    Noise -> "noise"

{- | What gather read of one diff file that marks test code: its @review-test@
attribute, and the new-side lines its hunks show as Rust test modules.
-}
data TestMarks = TestMarks {testAttr :: AttrState, testSpans :: [Finding.Lines]}
    deriving stock (Eq, Show)

-- | An attribute's state for a path, as gitattributes(5) names them.
data AttrState = Set | Unset | Unspecified
    deriving stock (Eq, Show, Enum, Bounded)

{- | One hunk's new (right) side, from its @\@\@ -a,b +start,count \@\@@
header in the GNU diffutils unified format: lines @start@ to
@start + count - 1@. A count of 0, a deletion alone, holds no line.
-}
data Hunk = Hunk {start :: Natural, count :: Natural}
    deriving stock (Eq, Show)
