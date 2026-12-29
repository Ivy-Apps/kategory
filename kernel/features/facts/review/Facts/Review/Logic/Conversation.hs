{- | A PR's conversation as the gather keeps it: the comments
'Facts.Review.Data.Stored.Conversation.trusted' lets
through, the review threads with their files, the app bots' comments apart,
and counts of what it left out. The log stores it as data, so a reader picks
threads by file and tells our comments from others' without parsing text
back: a trusted body may hold any text. 'render' is the text reviewers and
the plan lead read, with no bot in it. 'renderView' is a verifier's: ours
and the bots' labelled unverified automated claims, quoted, and 'fitView'
fits it to its share.
-}
module Facts.Review.Logic.Conversation (
    -- * The conversation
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

import Control.Monad (guard)
import Data.Foldable (toList)
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.List (find, inits, partition, sortOn)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Facts.Review.Data.Stored.BodyKind (bodyCap, claimCap)
import Facts.Review.Data.Stored.Conversation (
    Anchor (..),
    Author (..),
    BotComment (..),
    Comment (..),
    Conversation (..),
    Entry (..),
    EntryKind (..),
    Owner (..),
    Readback (..),
    Reason (..),
    ReviewThread (..),
    ThreadFile (..),
    Trusted,
    Visibility (..),
    trustedValue,
    withBody,
 )
import Facts.Review.Data.Stored.Finding (findingIdText, locationText, roundText)
import Facts.Review.Logic.Fence (escapeClosing)
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Path, pathText)
import Shared.Stored.Words (breaksLine, tshow)

-- * The conversation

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
            <> headed
                "## App bots' comments, oldest first, among those counted above as left out"
                (map botText v.rest.bots)
        )

{- | The conversation as one text, each comment by the text given, these
threads before its timeline. A conversation's bots are not in it.
-}
renderLed ::
    ([Text] -> Trusted Comment -> Text) -> [ReviewThread] -> Conversation -> Text
renderLed commentText leading c =
    paragraphs
        ( foldMap threadPart leading
            <> headed "## Conversation, oldest first" timeline
            <> foldMap threadPart c.threads
            <> [ "## Summary bullets not read as findings\n\n" <> paragraphs c.bulletsNotRead
               | not (null c.bulletsNotRead)
               ]
            <> notReadLine c.threadsNotRead "review thread" "review threads"
        )
  where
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

-- | The parts under their heading, which goes when there is none.
headed :: Text -> [Text] -> [Text]
headed heading = \case
    [] -> []
    parts -> heading : parts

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
voicedText labels comment = case c.author of
    Login _ -> stampedText labels comment
    Viewer ->
        claimText OurVoice (authorText c.author) labels c.createdAt c.visibility c.body
  where
    c = trustedValue comment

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
lfBreaks =
    Text.map (\c -> if breaksLine c then '\n' else c) . Text.replace "\r\n" "\n"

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
    | otherwise =
        fromMaybe emptyView . find fits . map (`applied` view) $ candidates
  where
    fits v = overflow v <= 0
    overflow v = Text.length (escapeClosing (renderView v)) - budget
    (claims, humans) =
        partition (\p -> voiceOfKey p.key /= HumanVoice) (sortOn (.key) (pieces view))
    voiceOfKey (voice, _, _) = voice
    claimsGone = (`Cut` Map.empty) . Set.fromList <$> NonEmpty.inits (map (.at) claims)
    trimmed = NonEmpty.unfoldr (\c -> (c, trimmedOnce c)) (NonEmpty.last claimsGone)
    candidates =
        toList claimsGone
            <> toList trimmed
            <> [ c {gone = c.gone <> Set.fromList gone}
               | let c = NonEmpty.last trimmed
               , gone <- drop 1 (inits (map (.at) humans))
               ]
    -- The longest human body kept, cut by the overflow: none once it fits or each is a cut mark.
    trimmedOnce c = do
        let over = overflow (applied c view)
        guard (over > 0)
        (at, len) <-
            listToMaybe (sortOn (Down . snd) [(p.at, keptLength c p) | p <- humans])
        guard (len > markLength)
        Just c {cuts = Map.insert at (max markLength (len - over)) c.cuts}
    markLength = Text.length truncationMark
    emptyView = VerifierView [] (ReadConversation [] [] [] [] 0 0 0 0)

-- | What the fit takes from a view: the pieces gone, and the length each cut piece keeps.
data Cut = Cut {gone :: Set At, cuts :: Map At Int}

applied :: Cut -> VerifierView -> VerifierView
applied c = editPieces $ \p ->
    if Set.member p.at c.gone
        then Nothing
        else Just (maybe p.shown (`cappedAt` p.shown) (Map.lookup p.at c.cuts))

-- | How long a piece's body is once cut.
keptLength :: Cut -> Piece -> Int
keptLength c p = maybe whole (min whole) (Map.lookup p.at c.cuts)
  where
    whole = Text.length p.shown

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
    rebuilt
        <$> threadsAt InOwn True v.ownThreads
        <*> listAt entryAt v.rest.entries
        <*> threadsAt InOther False v.rest.threads
        <*> listAt botAt v.rest.bots
  where
    rebuilt ownThreads entries threads bots =
        VerifierView {ownThreads, rest = v.rest {entries, threads, bots}}
    listAt g = fmap catMaybes . traverse (uncurry g) . zip [0 ..]
    entryAt i e =
        fmap (\body -> e {comment = withBody body e.comment})
            <$> f (commentPiece (InEntries i) False e.comment)
    botAt i b =
        fmap (\body -> BotComment b.login b.createdAt body b.visibility)
            <$> f (pieceAt (InBots i) BotVoice False b.createdAt b.body)
    threadsAt place own = listAt $ \i t ->
        keeping t
            <$> listAt
                (\j c -> fmap (`withBody` c) <$> f (commentPiece (place i j) own c))
                t.comments
    keeping t kept
        | null kept && not (null t.comments) = Nothing
        | otherwise = Just t {comments = kept}
    commentPiece place own comment =
        pieceAt place (voiceOf c.author) own c.createdAt c.body
      where
        c = trustedValue comment
    pieceAt at voice own createdAt body =
        Piece
            { at
            , key = (voice, own, createdAt)
            , shown = cappedAt (voiceCap voice) body
            }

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
stampedText labels comment =
    stamp (authorText c.author) labels c.createdAt c.visibility (capped c.body)
  where
    c = trustedValue comment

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

-- | A line naming how many comments 'Facts.Review.Data.Stored.Conversation.trusted' left out, if any.
untrustedLine :: Natural -> [Text]
untrustedLine left = leftOutLine left ("comment " <> notTrusted) ("comments " <> notTrusted)

-- | Why the gather left a text out: 'Facts.Review.Data.Stored.Conversation.trusted' did not let its author through.
notTrusted :: Text
notTrusted = "not by us or an owner, member or collaborator"

paragraphs :: [Text] -> Text
paragraphs = Text.intercalate "\n\n"
