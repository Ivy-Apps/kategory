{- | A PR's conversation as the gather keeps it: the comments 'trusted' lets
through, the review threads with their files, the app bots' comments apart,
and counts of what it left out. The log stores it as data, so a reader picks
threads by file and tells our comments from others' without parsing text
back: a trusted body may hold any text. 'render' is the text reviewers and
the plan lead read, with no bot in it. 'renderView' is a verifier's: ours
and the bots' labelled unverified automated claims, quoted, and 'fitView'
fits it to its share.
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
    BotComment (..),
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
    fitView,
    renderView,

    -- * Text
    stampedText,
    descriptionText,
    lfBreaks,
    capped,
    cappedAt,
    notReadLine,
    leftOutLine,
    untrustedLine,
    notTrusted,
    paragraphs,
) where

import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.List (find, inits, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Numeric.Natural (Natural)
import State.Review.BodyKind (bodyCap, claimCap)
import State.Review.Fence (escapeClosing)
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

{- | The conversation as one text: the PR's comments and review bodies as a
timeline, then each thread under its own heading with every reply and its
marks, then our summary bullets that did not read back, and a line for
each thing left out. A body is data: whatever it holds, the text stays
whole and the fence around it is the reader's.
-}
render :: Conversation -> Text
render = renderLed stampedText []

{- | A verifier's view as one text: its threads on the group's files first,
then the rest as 'render' lays it out, each comment by its voice
('voicedText'), then the app bots' comments last.
-}
renderView :: VerifierView -> Text
renderView v =
    paragraphs
        ( filter (not . Text.null) [renderLed voicedText v.ownThreads v.rest]
            <> case v.rest.bots of
                [] -> []
                bots ->
                    "## App bots' comments, oldest first, among those counted above as left out"
                        : map botText bots
        )

{- | The conversation as one text, each comment by the text given, these
threads before its timeline. A conversation's bots are not in it.
-}
renderLed ::
    ([Text] -> Trusted Comment -> Text) -> [ReviewThread] -> Conversation -> Text
renderLed commentText leading c =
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
        map (\e -> commentText [entryLabel e.kind] e.comment) c.entries
            <> notReadLine c.commentsNotRead "comment" "comments"
            <> notReadLine c.reviewsNotRead "review" "reviews"
            <> untrustedLine c.untrusted
    threadPart t =
        threadHeading t
            : map (commentText []) t.comments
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

{- | The conversation a verifier of findings on these files reads, the
threads on these files apart from the rest. Our comments and the app bots'
stay: 'renderView' labels them unverified automated claims, since any
workflow on the repository's token comments as us. Our summary bullets go:
our review body holds them.
-}
forVerifier :: Set Path -> Conversation -> VerifierView
forVerifier own c =
    VerifierView
        { ownThreads
        , rest = c {threads = otherThreads, bulletsNotRead = []}
        }
  where
    (ownThreads, otherThreads) = partition (onOwn . (.file)) c.threads
    onOwn = \case
        AtPath path -> Set.member path own
        AtOddPath _ -> False

{- | Who wrote a text, derived, never stored: an app bot, us, or a trusted
human. The order is the fit's: a bot's is cut first, a human's last.
-}
data Voice = BotVoice | OurVoice | HumanVoice
    deriving stock (Eq, Ord, Show)

voiceOf :: Author -> Voice
voiceOf = \case
    Viewer -> OurVoice
    Login _ -> HumanVoice

{- | The labels and cap of a voice: a human's text as it is, an automated
claim short, quoted and labelled, so its lines never pass for a human's.
-}
voiceLabel :: Voice -> [Text]
voiceLabel = \case
    BotVoice -> ["automated claim"]
    OurVoice -> ["earlier automated claim, unverified"]
    HumanVoice -> []

voiceCap :: Voice -> Int
voiceCap = \case
    BotVoice -> claimCap
    OurVoice -> claimCap
    HumanVoice -> bodyCap

{- | A comment as a verifier reads it: a human's as 'stampedText' gives it,
ours labelled and its body quoted line by line (OWASP LLM01:2025).
-}
voicedText :: [Text] -> Trusted Comment -> Text
voicedText labels comment@(Trusted c) = case c.author of
    Login _ -> stampedText labels comment
    Viewer ->
        claimText OurVoice (authorText c.author) labels c.createdAt c.visibility c.body

-- | An app bot's comment, by @login[bot]@, never @\@login@: no mention.
botText :: BotComment -> Text
botText b = claimText BotVoice (b.login <> "[bot]") [] b.createdAt b.visibility b.body

{- | An automated claim: stamped and labelled by its voice, its body cut to
the voice's cap and quoted, each line behind @> @ under the stamp.
-}
claimText :: Voice -> Text -> [Text] -> UTCTime -> Visibility -> Text -> Text
claimText voice by labels createdAt visibility body =
    Text.stripEnd (stamp by (labels <> voiceLabel voice) createdAt visibility "")
        <> quoted voice body

{- | A PR's description as a verifier reads it: a human's as written, ours,
which the repository's token posts, labelled and quoted as our comments are.
It carries no time: GitHub gives a description none we gather.
-}
descriptionText :: Author -> Text -> Text
descriptionText author text = case author of
    Login _ -> text
    Viewer ->
        "**"
            <> authorText Viewer
            <> "** ("
            <> Text.intercalate ", " (voiceLabel OurVoice)
            <> "):"
            <> quoted OurVoice text

-- | A body cut to the voice's cap, each line behind @> @ on a line of its own.
quoted :: Voice -> Text -> Text
quoted voice body =
    Text.concat
        [ "\n>" <> (if Text.null l then "" else " " <> l)
        | l <- Text.splitOn "\n" (cappedAt (voiceCap voice) (lfBreaks body))
        ]

{- | A text with every line break a reader may honour as LF: CRLF, and a bare
CR, VT, FF, NEL, LS and PS (Unicode TR13, 5.8), so no line of a quoted body
can start outside its @> @.
-}
lfBreaks :: Text -> Text
lfBreaks = Text.map toLf . Text.replace "\r\n" "\n"
  where
    toLf c
        | c `elem` ['\r', '\v', '\f', '\x85', '\x2028', '\x2029'] = '\n'
        | otherwise = c

{- | The view cut to this many characters as escaped, so the fence around it
cuts nothing more. Automated claims go first, by their key: an app bot's,
then ours, each off the group's files before on them, the oldest first.
Then the longest human body is cut, again and again, down to a cut mark.
Only then do humans' texts go, by the same key. A thread whose comments all
went goes too. When even an empty conversation's counts do not fit, nothing
is left.
-}
fitView :: Int -> VerifierView -> VerifierView
fitView budget view
    | fits view = view
    | otherwise = fromMaybe emptyView (find fits (map applied candidates))
  where
    fits v = overflow v <= 0
    overflow v = Text.length (escapeClosing (renderView v)) - budget
    (claims, humans) =
        partition (\p -> voiceOfKey p.key /= HumanVoice) (sortOn (.key) (pieces view))
    voiceOfKey (voice, _, _) = voice
    claimsGone = [Cut (Set.fromList gone) Map.empty | gone <- inits (map (.at) claims)]
    trimmed = trims (last claimsGone)
    candidates =
        claimsGone
            <> trimmed
            <> [ c {gone = c.gone <> Set.fromList gone}
               | let c = last trimmed
               , gone <- drop 1 (inits (map (.at) humans))
               ]
    -- The longest human body kept, cut by the overflow, until it fits or each is a cut mark.
    trims c
        | fits (applied c) = [c]
        | otherwise =
            c : case sortOn (Down . snd) [(p.at, current c p) | p <- humans] of
                (at, len) : _
                    | len > Text.length truncationMark ->
                        trims
                            c
                                { cuts =
                                    Map.insert
                                        at
                                        (max (Text.length truncationMark) (len - overflow (applied c)))
                                        c.cuts
                                }
                _ -> []
    current c p =
        maybe (Text.length p.shown) (min (Text.length p.shown)) (Map.lookup p.at c.cuts)
    applied c =
        editPieces
            ( \p ->
                if Set.member p.at c.gone
                    then Nothing
                    else Just (maybe p.shown (`cappedAt` p.shown) (Map.lookup p.at c.cuts))
            )
            view
    emptyView = VerifierView [] (Conversation [] [] [] [] 0 0 0 0)

-- | What the fit takes from a view: the pieces gone, and the length each cut piece keeps.
data Cut = Cut {gone :: Set At, cuts :: Map At Int}

-- | One text the fit may drop or cut: where it sits, its key and its body as shown.
data Piece = Piece {at :: At, key :: (Voice, Bool, UTCTime), shown :: Text}

-- | Where a piece sits: its thread and place in it, or its place in a list.
data At = InOwn Int Int | InEntries Int | InOther Int Int | InBots Int
    deriving stock (Eq, Ord, Show)

pieces :: VerifierView -> [Piece]
pieces = getConst . traversePieces (\p -> Const [p])

{- | The view with each piece's body as the function gives it, or the piece
gone. A thread that held comments and keeps none goes too.
-}
editPieces :: (Piece -> Maybe Text) -> VerifierView -> VerifierView
editPieces edit = runIdentity . traversePieces (Identity . edit)

traversePieces ::
    (Applicative f) => (Piece -> f (Maybe Text)) -> VerifierView -> f VerifierView
traversePieces f v =
    ( \own entries others bots ->
        VerifierView {ownThreads = own, rest = v.rest {entries, threads = others, bots}}
    )
        <$> threadsAt InOwn True v.ownThreads
        <*> listAt
            ( \i e ->
                fmap (\b -> e {comment = withBody b e.comment})
                    <$> f (commentPiece (InEntries i) False e.comment)
            )
            v.rest.entries
        <*> threadsAt InOther False v.rest.threads
        <*> listAt
            ( \i b ->
                fmap (\body -> BotComment b.login b.createdAt body b.visibility)
                    <$> f
                        ( Piece
                            (InBots i)
                            (BotVoice, False, b.createdAt)
                            (cappedAt (voiceCap BotVoice) b.body)
                        )
            )
            v.rest.bots
  where
    listAt g = fmap catMaybes . traverse (uncurry g) . zip [0 ..]
    threadsAt place own =
        fmap catMaybes
            . traverse
                ( \(i, t) ->
                    ( \kept ->
                        if null kept && not (null t.comments) then Nothing else Just t {comments = kept}
                    )
                        <$> listAt
                            (\j c -> fmap (`withBody` c) <$> f (commentPiece (place i j) own c))
                            t.comments
                )
            . zip [0 ..]
    commentPiece place own (Trusted c) =
        Piece
            place
            (voiceOf c.author, own, c.createdAt)
            (cappedAt (voiceCap (voiceOf c.author)) c.body)
    -- The same author, so still trusted.
    withBody body (Trusted c) = Trusted (Comment c.author c.association c.createdAt body c.visibility)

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
    stamp (authorText c.author) labels c.createdAt c.visibility (capped c.body)

authorText :: Author -> Text
authorText = \case
    Viewer -> "us"
    Login login -> "@" <> login

-- | A text by this author, stamped, labelled, marked when hidden: the one stamp.
stamp :: Text -> [Text] -> UTCTime -> Visibility -> Text -> Text
stamp by labels createdAt visibility body =
    "**"
        <> by
        <> "** ("
        <> Text.intercalate
            ", "
            (Text.pack (iso8601Show createdAt) : labels <> hiddenMark)
        <> "): "
        <> body
  where
    hiddenMark = case visibility of
        Shown -> []
        Hidden Nothing -> ["hidden"]
        Hidden (Just (Reason reason)) -> ["hidden: " <> reason]

-- | A body cut to 'bodyCap', marked when cut.
capped :: Text -> Text
capped = cappedAt bodyCap

-- | A body cut to this many characters, marked when cut, the mark included.
cappedAt :: Int -> Text -> Text
cappedAt cap body
    | Text.length body <= cap = body
    | otherwise =
        Text.take (cap - Text.length truncationMark) body <> truncationMark

truncationMark :: Text
truncationMark = "\n\n[truncated]"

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
