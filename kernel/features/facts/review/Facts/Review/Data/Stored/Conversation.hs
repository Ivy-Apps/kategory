-- | A PR's conversation as gather logs it, and whose text it trusts.
module Facts.Review.Data.Stored.Conversation (
    Comment (..),
    Author (..),
    Association (..),
    associationOf,
    associationText,
    Visibility (..),
    Reason (..),
    Trusted,
    trusted,
    trustedBy,
    trustedValue,
    withBody,
    Conversation (..),
    BotComment (..),
    Entry (..),
    EntryKind (..),
    ReviewThread (..),
    ThreadFile (..),
    Anchor (..),
    Owner (..),
    Readback (..),
) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Facts.Review.Data.Stored.Finding (FindingId, Location, Round)
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Path)

{- | A comment on a PR or an issue, a review's body or a comment of a
thread. An issue's own text is one too, never hidden.
-}
data Comment = Comment
    { author :: Author
    , association :: Association
    , createdAt :: UTCTime
    , body :: Text
    , visibility :: Visibility
    }
    deriving stock (Eq, Show)

-- | The account the query ran as, or another by login.
data Author = Viewer | Login Text
    deriving stock (Eq, Show)

{- | The author's tie to the repository, GitHub's @CommentAuthorAssociation@.
A value GitHub adds later is 'UnknownAssociation': untrusted until read.
-}
data Association
    = Owner
    | Member
    | Collaborator
    | Contributor
    | FirstTimeContributor
    | FirstTimer
    | Mannequin
    | NoAssociation
    | UnknownAssociation Text
    deriving stock (Eq, Show)

-- | As GitHub spells it.
associationOf :: Text -> Association
associationOf = \case
    "OWNER" -> Owner
    "MEMBER" -> Member
    "COLLABORATOR" -> Collaborator
    "CONTRIBUTOR" -> Contributor
    "FIRST_TIME_CONTRIBUTOR" -> FirstTimeContributor
    "FIRST_TIMER" -> FirstTimer
    "MANNEQUIN" -> Mannequin
    "NONE" -> NoAssociation
    other -> UnknownAssociation other

-- | 'associationOf''s inverse.
associationText :: Association -> Text
associationText = \case
    Owner -> "OWNER"
    Member -> "MEMBER"
    Collaborator -> "COLLABORATOR"
    Contributor -> "CONTRIBUTOR"
    FirstTimeContributor -> "FIRST_TIME_CONTRIBUTOR"
    FirstTimer -> "FIRST_TIMER"
    Mannequin -> "MANNEQUIN"
    NoAssociation -> "NONE"
    UnknownAssociation other -> other

{- | Whether GitHub shows the comment or hides it behind a click, GitHub's
@isMinimized@. A hidden comment is still context: its reason says why it
was hidden, when GitHub names one (@minimizedReason@ is nullable).
-}
data Visibility = Shown | Hidden (Maybe Reason)
    deriving stock (Eq, Show)

-- | Why a comment is hidden, as GitHub writes it, such as @outdated@.
newtype Reason = Reason Text
    deriving stock (Eq, Show)

{- | A comment or issue whose text may reach a source: ours, or by the
repository's owner, a member of its organization or a collaborator. Anyone
else may open an issue or a PR or comment on one, so their text never
reaches a model. Only 'trusted' and 'trustedBy' decide who is: the log's
decoder runs 'trusted' again on each comment it reads back.
-}
newtype Trusted a = Trusted a
    deriving stock (Eq, Show)

-- | The value given, trusted when its opening comment's author is.
trusted :: (a -> Comment) -> a -> Maybe (Trusted a)
trusted opening a = trustedBy c.author c.association a
  where
    c = opening a

{- | The value given, trusted when this author, tied to the repository so,
is: the one rule for every text, a PR's description included.
-}
trustedBy :: Author -> Association -> a -> Maybe (Trusted a)
trustedBy author association a = case author of
    Viewer -> Just (Trusted a)
    Login _ -> case association of
        Owner -> Just (Trusted a)
        Member -> Just (Trusted a)
        Collaborator -> Just (Trusted a)
        Contributor -> Nothing
        FirstTimeContributor -> Nothing
        FirstTimer -> Nothing
        Mannequin -> Nothing
        NoAssociation -> Nothing
        UnknownAssociation _ -> Nothing

trustedValue :: Trusted a -> a
trustedValue (Trusted a) = a

-- | The comment with another body: the same author, so still trusted.
withBody :: Text -> Trusted Comment -> Trusted Comment
withBody body (Trusted c) = Trusted (Comment c.author c.association c.createdAt body c.visibility)

{- | The PR's trusted conversation: its comments and non-blank review
bodies, oldest first, its review threads in GitHub's order, our summary
bullets that did not read back as findings, and counts of what it left out.
-}
data Conversation = ReadConversation
    { entries :: [Entry]
    , threads :: [ReviewThread]
    , bots :: [BotComment]
    {- ^ The app bots' comments, review bodies and thread comments, oldest
    first: only a verifier reads them, labelled automated claims.
    -}
    , bulletsNotRead :: [Text]
    -- ^ Our summary bullets no finding read back from, as posted.
    , commentsNotRead :: Natural
    -- ^ The PR's comments past the page the query read.
    , reviewsNotRead :: Natural
    , threadsNotRead :: Natural
    , untrusted :: Natural
    {- ^ The PR's comments and review bodies 'trusted' left out, the app
    bots' among them: they were before bots were told apart, so a reader
    that never sees bots reads the same text. A thread's counts its own.
    -}
    }
    deriving stock (Eq, Show)

{- | A comment by a GitHub App's bot (GitHub's author @__typename@ @Bot@) the
query's account did not write: ours is ours first, since under the workflow
token our own comments are a bot's too. No association: a bot's is never
read, the bot is not trusted. No file either: a bot's inline comment reaches
a verifier without its path (a known gap).
-}
data BotComment = BotComment
    { login :: Text
    , createdAt :: UTCTime
    , body :: Text
    , visibility :: Visibility
    }
    deriving stock (Eq, Show)

-- | A comment on the PR itself or a review's body.
data Entry = Entry {kind :: EntryKind, comment :: Trusted Comment}
    deriving stock (Eq, Show)

data EntryKind = PrComment | ReviewBody
    deriving stock (Eq, Show, Enum, Bounded)

{- | A review thread: its file and place, GitHub's marks, who opened it, its
trusted comments in order and counts of the rest.
-}
data ReviewThread = ReviewThread
    { file :: ThreadFile
    , anchor :: Anchor
    , resolved :: Bool
    , outdated :: Bool
    , owner :: Owner
    , comments :: [Trusted Comment]
    , notRead :: Natural
    -- ^ The thread's comments past the page the query read.
    , untrusted :: Natural
    }
    deriving stock (Eq, Show)

{- | A thread's file: a path a finding can name, or one it cannot (with a
space or a colon, say), kept as GitHub wrote it so its comments still reach
a reader. No reader picks the second by path.
-}
data ThreadFile = AtPath Path | AtOddPath Text
    deriving stock (Eq, Show)

{- | Where a thread sits: a line of the diff's new (right) side, or else the
file. A comment on a whole file, on the old side, or on a line the diff no
longer shows (@line@ null) sits on the file.
-}
data Anchor = OnLine Natural | OnFile
    deriving stock (Eq, Show)

{- | Our thread, opened by a finding of ours (its id, the latest round its
marker names, and whether its text reads back), or another author's.
-}
data Owner = Ours FindingId Round Readback | Others
    deriving stock (Eq, Show)

{- | Our first comment read back as a finding at its own location, which an
outdated thread's line loses, or not.
-}
data Readback = ReadAs Location | NotAFinding
    deriving stock (Eq, Show)
