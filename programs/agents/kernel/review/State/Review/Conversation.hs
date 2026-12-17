{- | A PR's conversation as the gather keeps it: the comments 'trusted' lets
through, the review threads with their files, and counts of what it left
out. The log stores it as data, so a reader picks threads by file and tells
our comments from others' without parsing text back: a trusted body may hold
any text. 'render' is its one text.
-}
module State.Review.Conversation (
    -- * Comments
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

    -- * The conversation
    Conversation (..),
    Entry (..),
    EntryKind (..),
    ReviewThread (..),
    ThreadFile (..),
    Anchor (..),
    Owner (..),
    Readback (..),
    render,
    VerifierView (..),
    forVerifier,
    renderView,

    -- * Text
    stampedText,
    capped,
    notReadLine,
    leftOutLine,
    untrustedLine,
    notTrusted,
    paragraphs,
) where

import Data.List (partition)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Numeric.Natural (Natural)
import State.Review.BodyKind (bodyCap)
import State.Review.Finding (
    FindingId,
    Location,
    Path,
    Round,
    findingIdText,
    locationText,
    pathText,
    roundText,
 )
import State.Show (tshow)

-- * Comments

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
reaches a model. Only 'trusted' makes one: the log's decoder runs it again
on each comment it reads back.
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

-- * The conversation

{- | The PR's trusted conversation: its comments and non-blank review
bodies, oldest first, its review threads in GitHub's order, our summary
bullets that did not read back as findings, and counts of what it left out.
-}
data Conversation = Conversation
    { entries :: [Entry]
    , threads :: [ReviewThread]
    , bulletsNotRead :: [Text]
    -- ^ Our summary bullets no finding read back from, as posted.
    , commentsNotRead :: Natural
    -- ^ The PR's comments past the page the query read.
    , reviewsNotRead :: Natural
    , threadsNotRead :: Natural
    , untrusted :: Natural
    -- ^ The PR's comments and review bodies 'trusted' left out.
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

{- | The conversation as one text: the PR's comments and review bodies as a
timeline, then each thread under its own heading with every reply and its
marks, then our summary bullets that did not read back, and a line for
each thing left out. A body is data: whatever it holds, the text stays
whole and the fence around it is the reader's.
-}
render :: Conversation -> Text
render = renderLed []

{- | A verifier's view as one text: its threads on the group's files first,
so a cut to its share keeps them, then the rest as 'render' lays it out.
-}
renderView :: VerifierView -> Text
renderView v = renderLed v.ownThreads v.rest

-- | The conversation as one text, these threads before its timeline.
renderLed :: [ReviewThread] -> Conversation -> Text
renderLed leading c =
    paragraphs
        ( concatMap threadPart leading
            <> timelinePart
            <> concatMap threadPart c.threads
            <> [ "## Summary bullets not read as findings\n\n" <> paragraphs c.bulletsNotRead
               | not (null c.bulletsNotRead)
               ]
            <> notReadLine c.threadsNotRead "review thread" "review threads"
        )
  where
    timelinePart = case timeline of
        [] -> []
        lines' -> "## Conversation, oldest first" : lines'
    timeline =
        map (\e -> stampedText [entryLabel e.kind] e.comment) c.entries
            <> notReadLine c.commentsNotRead "comment" "comments"
            <> notReadLine c.reviewsNotRead "review" "reviews"
            <> untrustedLine c.untrusted
    threadPart t =
        threadHeading t
            : map (stampedText []) t.comments
                <> notReadLine t.notRead "comment" "comments"
                <> untrustedLine t.untrusted

{- | What a verifier of findings on some files reads: the threads on those
files, each part in its order, held apart from the rest of the conversation.
-}
data VerifierView = VerifierView
    { ownThreads :: [ReviewThread]
    , rest :: Conversation
    }
    deriving stock (Eq, Show)

{- | The conversation a verifier of findings on these files reads: no text
of ours, so a finding's own words never confirm it, and the threads on
these files apart from the rest. Our thread keeps its heading, which names
its finding, and the humans' replies. Any workflow on the repository's
token comments as us: its text goes too.
-}
forVerifier :: Set Path -> Conversation -> VerifierView
forVerifier own c =
    VerifierView
        { ownThreads
        , rest =
            c
                { entries = filter (byOthers . (.comment)) c.entries
                , threads = otherThreads
                , bulletsNotRead = []
                }
        }
  where
    (ownThreads, otherThreads) =
        partition
            (onOwn . (.file))
            (map (\t -> t {comments = filter byOthers t.comments}) c.threads)
    byOthers comment = case (trustedValue comment).author of
        Viewer -> False
        Login _ -> True
    onOwn = \case
        AtPath path -> Set.member path own
        AtOddPath _ -> False

entryLabel :: EntryKind -> Text
entryLabel = \case
    PrComment -> "comment"
    ReviewBody -> "review"

-- | Ours by its finding, where its text reads back, else by its place.
threadHeading :: ReviewThread -> Text
threadHeading t = case t.owner of
    Ours fid posted readback ->
        "## "
            <> findingIdText fid
            <> " on `"
            <> readbackPlace readback
            <> "`, posted in round "
            <> roundText posted
            <> marks
            <> case readback of
                ReadAs _ -> ""
                NotAFinding -> ", not read as a finding"
    Others -> "## Thread on `" <> place <> "`" <> marks
  where
    readbackPlace = \case
        ReadAs location -> locationText location
        NotAFinding -> place
    place = fileText t.file <> anchorText t.anchor
    marks =
        Text.concat [", resolved" | t.resolved]
            <> Text.concat [", outdated" | t.outdated]

fileText :: ThreadFile -> Text
fileText = \case
    AtPath path -> pathText path
    AtOddPath raw -> raw

anchorText :: Anchor -> Text
anchorText = \case
    OnLine n -> ":" <> tshow n
    OnFile -> ""

-- * Text

{- | A comment by its author, stamped in ISO 8601 and followed by the labels
given, and a hidden one's mark.
-}
stampedText :: [Text] -> Trusted Comment -> Text
stampedText labels (Trusted c) =
    "**"
        <> authorText
        <> "** ("
        <> Text.intercalate
            ", "
            (Text.pack (iso8601Show c.createdAt) : labels <> hiddenMark)
        <> "): "
        <> capped c.body
  where
    authorText = case c.author of
        Viewer -> "us"
        Login login -> "@" <> login
    hiddenMark = case c.visibility of
        Shown -> []
        Hidden Nothing -> ["hidden"]
        Hidden (Just (Reason reason)) -> ["hidden: " <> reason]

-- | A body cut to 'bodyCap', marked when cut.
capped :: Text -> Text
capped body
    | Text.length body <= bodyCap = body
    | otherwise = Text.take (bodyCap - Text.length mark) body <> mark
  where
    mark = "\n\n[truncated]"

-- | A line naming how many more a page left out, if any.
notReadLine :: Natural -> Text -> Text -> [Text]
notReadLine left one many = case left of
    0 -> []
    1 -> ["1 more " <> one <> " not read."]
    _ -> [tshow left <> " more " <> many <> " not read."]

-- | A line naming how many the gather left out, if any.
leftOutLine :: Natural -> Text -> Text -> [Text]
leftOutLine left one many = case left of
    0 -> []
    1 -> ["1 " <> one <> " left out."]
    _ -> [tshow left <> " " <> many <> " left out."]

-- | A line naming how many comments 'trusted' left out, if any.
untrustedLine :: Natural -> [Text]
untrustedLine left = leftOutLine left ("comment " <> notTrusted) ("comments " <> notTrusted)

-- | Why the gather left a text out: 'trusted' did not let its author through.
notTrusted :: Text
notTrusted = "not by us or an owner, member or collaborator"

paragraphs :: [Text] -> Text
paragraphs = Text.intercalate "\n\n"
