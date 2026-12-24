{- | A review's gather, its pure core: the two GitHub GraphQL queries it
sends, their replies read back, and the sources and earlier findings built
from them and from the folder @ctx diff@ writes. The shell runs the queries
and ctx; nothing here does IO.
-}
module State.Review.Gather (
    -- * Queries
    GraphQl (..),
    Variable (..),
    repoVariables,
    gatherQuery,
    similarPrsQuery,
    repoNamed,

    -- * The pull request
    GatherReply (..),
    Page (..),
    Issue (..),
    Thread (..),
    Posted (..),
    parseGather,
    Readable (..),
    ErrorType (..),
    readableBody,
    FromPr (..),
    Earlier (..),
    fromPr,
    prKinds,
    threadOwner,

    -- * Similar PRs
    SimilarCommit (..),
    parseSimilarCommits,
    SimilarPr (..),
    PrStatus (..),
    parseSimilarPrs,
    similarPrsBody,
    similarCommitsBody,

    -- * The diff index
    DiffFolder (..),
    diffIndex,
    DiffSection (..),
    diffSections,
    hunkSections,
    hunkOf,
) where

import Control.Applicative ((<|>))
import Control.Monad (join, when, zipWithM)
import Data.Aeson (Object, Value (String))
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.ByteString qualified as ByteString
import Data.Char (isOctDigit, ord)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Either (fromRight, partitionEithers)
import Data.List (isPrefixOf, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Text.Read (decimal)
import Data.Time (Day, UTCTime, utctDay)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Traversable (for)
import Numeric (readOct)
import Numeric.Natural (Natural)
import State.Review.BodyKind (BodyKind (..))
import State.Review.Conversation (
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
    associationOf,
    capped,
    leftOutLine,
    lfBreaks,
    notReadLine,
    notTrusted,
    paragraphs,
    stampedText,
    trusted,
    trustedValue,
    untrustedLine,
 )
import State.Review.Finding (
    Finding (..),
    FindingId,
    Marker (..),
    Round,
    markerRound,
    parseMarker,
    parsePath,
    roundText,
 )
import State.Review.Log (Change (..), DiffFile (..), Source (Body))
import State.Review.Log qualified as Log
import State.Review.Noise (
    Attr (TestAttr),
    Defaults (..),
    attrState,
    attrs,
    classify,
    parseAttributes,
 )
import State.Review.Render (
    Hunk (..),
    PostedBullet (..),
    parseBullets,
    parseInline,
 )
import State.Review.TestCode (HunkText (..), readMarks)
import State.Show (tshow)
import State.Step.Artifact (
    PrAddress (..),
    Repo (..),
    Sha,
    knownNonBlank,
    named,
    parseRepo,
    parseSha,
    shaText,
    shortSha,
 )

-- * Queries

-- | A GraphQL request: its document and its variables, by name.
data GraphQl = GraphQl {document :: Text, variables :: [(Text, Variable)]}
    deriving stock (Eq, Show)

{- | A variable's JSON type. @gh api graphql@ sends a string with @-f@, as
written, and an integer with @-F@, which also expands @{owner}@ and @\@file@
in a string: so @-F@ carries integers alone.
-}
data Variable = StringVariable Text | IntVariable Natural
    deriving stock (Eq, Show)

{- | The PR's title, body, comments, linked issues with theirs, both refs,
reviews and review threads, in one call of cost 1.
-}
gatherQuery :: PrAddress -> GraphQl
gatherQuery pr =
    GraphQl
        { document = gatherDocument
        , variables = repoVariables pr.repo <> [("number", IntVariable pr.number)]
        }

{- | GitHub caps a page at 100 nodes; past it the reply's @totalCount@ says
how many were left out, and the sources name them. Linked issues stop at 10.
-}
gatherDocument :: Text
gatherDocument =
    Text.unlines
        [ "query Gather($owner: String!, $name: String!, $number: Int!) {"
        , "  repository(owner: $owner, name: $name) {"
        , "    nameWithOwner"
        , "    pullRequest(number: $number) {"
        , "      title baseRefOid headRefOid " <> authorFields
        , "      " <> commentsField 100
        , "      closingIssuesReferences(first: 10) { totalCount nodes { number title url "
            <> "repository { nameWithOwner } "
            <> authorFields
            <> " "
            <> commentsField 100
            <> " } }"
        , "      reviews(first: 100) { totalCount nodes { " <> commentFields <> " } }"
        , "      reviewThreads(first: 100) { totalCount nodes { path line subjectType diffSide isResolved isOutdated "
            <> commentsField 100
            <> " } }"
        , "    }"
        , "  }"
        , "}"
        ]

-- | A PR's or an issue's first comments, this many.
commentsField :: Natural -> Text
commentsField n =
    "comments(first: "
        <> tshow n
        <> ") { totalCount nodes { "
        <> commentFields
        <> " } }"

-- | A comment's: its author's and an issue's fields, and whether GitHub hides it.
commentFields :: Text
commentFields = authorFields <> " isMinimized minimizedReason"

-- | An issue's, which GitHub never hides: no @isMinimized@.
authorFields :: Text
authorFields =
    "viewerDidAuthor author { __typename login } authorAssociation createdAt body"

{- | The PR GitHub links each commit to, one alias per commit, in one call:
only what a link line needs, never its description or discussion. An earlier
PR is context the lead opens only when a finding hinges on it. Each sha is a
variable of its own: no sha text is spliced into the document. ctx names at
most 10 commits, so at most 10 PRs.
-}
similarPrsQuery :: Repo -> NonEmpty Sha -> GraphQl
similarPrsQuery repo shas =
    GraphQl
        { document =
            Text.unlines $
                [ "query SimilarPrs($owner: String!, $name: String!, "
                    <> Text.intercalate ", " ["$" <> c <> ": GitObjectID!" | c <- aliases]
                    <> ") {"
                , "  repository(owner: $owner, name: $name) {"
                ]
                    <> [ "    "
                            <> c
                            <> ": object(oid: $"
                            <> c
                            <> ") { ... on Commit { associatedPullRequests(first: 1) { nodes { number title url state mergedAt } } } }"
                       | c <- aliases
                       ]
                    <> ["  }", "}"]
        , variables =
            repoVariables repo
                <> zip aliases (map (StringVariable . shaText) (NonEmpty.toList shas))
        }
  where
    aliases = take (length shas) commitAliases

-- | @c0@, @c1@, ...: the alias of each commit, in order.
commitAliases :: [Text]
commitAliases = ["c" <> tshow i | i <- [0 :: Int ..]]

repoVariables :: Repo -> [(Text, Variable)]
repoVariables repo = [("owner", StringVariable repo.owner), ("name", StringVariable repo.name)]

-- * The pull request

{- | What 'gatherQuery' reads of the PR. Every body has its CRLF line ends
made LF. Each list of comments is oldest first, so a thread's first
comment is its first: 'parseGather' sorts them, whatever order GitHub gave.
-}
data GatherReply = GatherReply
    { repository :: Repo
    -- ^ The PR's repository, from GitHub's @nameWithOwner@.
    , title :: Text
    , opening :: Comment
    -- ^ The PR's author and description: GitHub's PR is a comment too.
    , baseOid :: Sha
    , headOid :: Sha
    , comments :: Page Posted
    , issues :: Readable (Page Issue)
    , reviews :: Page Posted
    , threads :: Page Thread
    }
    deriving stock (Eq, Show)

{- | An optional source: read, or refused by GitHub while the rest of the
reply read, with the error's type when it names one.
-}
data Readable a = Readable a | Unreadable (Maybe ErrorType)
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

-- | An execution error's kind as GitHub names it, such as @FORBIDDEN@.
newtype ErrorType = ErrorType Text
    deriving stock (Eq, Show)

{- | Which optional source, if any, an execution error leaves unread. Every
error must sit at or under one of these paths, else the reply is 'Left':
an outage. An error's @path@ names the field that failed, aliases by their
alias and list items by index (GraphQL spec, September 2026, 7.1.4 and
7.1.6). One under them makes the source 'Unreadable', named by the first
error's type. Its null may have bubbled higher, past the source: the
caller's parse of @data@ still refuses that.
-}
optionalErrors :: [[Text]] -> Value -> Either String (Readable ())
optionalErrors prefixes = parseEither $ withObject "reply" $ \reply -> do
    errors <- fromMaybe [] <$> reply .:? "errors"
    types <- traverse optionalError errors
    pure
        (maybe (Readable ()) (Unreadable . NonEmpty.head) (NonEmpty.nonEmpty types))
  where
    optionalError = withObject "error" $ \e -> do
        path <- e .:? "path"
        case path of
            Just segments
                | any (\prefix -> map String prefix `isPrefixOf` segments) prefixes ->
                    errorType e
            _ -> do
                message <- e .:? "message"
                fail ("an error outside the optional sources: " <> maybe "" Text.unpack message)
    -- GitHub names the type at the top level, the spec's way is extensions.code.
    errorType e = do
        type' <- e .:? "type"
        code <- e .:? "extensions" >>= maybe (pure Nothing) (.:? "code")
        pure (ErrorType <$> (type' <|> code))

-- | A source's text, or for one GitHub would not show, an empty body with a note.
readableBody :: (a -> Text) -> Readable a -> Text
readableBody body = \case
    Readable a -> body a
    Unreadable Nothing -> "not readable"
    Unreadable (Just (ErrorType kind)) -> "not readable: " <> kind

-- | The first page of a list, and how long the whole list is.
data Page a = Page {total :: Natural, nodes :: [a]}
    deriving stock (Eq, Show)

-- | An issue the PR closes when merged, with its comments.
data Issue = Issue
    { number :: Natural
    , title :: Text
    , opening :: Comment
    -- ^ The issue's author and body: GitHub's issue is a comment too.
    , url :: Text
    , repository :: Repo
    -- ^ The issue's repository: a PR may close another repository's issue.
    , comments :: Page Comment
    }
    deriving stock (Eq, Show)

-- | A review thread as GitHub gives it, every comment's author still to judge.
data Thread = Thread
    { path :: Text
    , anchor :: Anchor
    , resolved :: Bool
    , outdated :: Bool
    , comments :: Page Posted
    }
    deriving stock (Eq, Show)

{- | A PR's comment, review or thread comment: an app bot's, or one by an
account 'trusted' judges. Ours first: under the workflow token our own
comments are a bot's too. Only an author whose @__typename@ is exactly
@Bot@ is a bot; an unknown or missing one is judged as before.
-}
data Posted = ByBot BotComment | ByAccount Comment
    deriving stock (Eq, Show)

postedAt :: Posted -> UTCTime
postedAt = \case
    ByBot b -> b.createdAt
    ByAccount c -> c.createdAt

{- | 'gatherQuery''s reply. A reply of another shape is a bug or an outage:
'Left'. So is an execution error anywhere but under the linked issues,
which GitHub may refuse to show while the PR reads.
-}
parseGather :: Value -> Either String GatherReply
parseGather value = do
    linked <-
        optionalErrors [["repository", "pullRequest", "closingIssuesReferences"]] value
    flip parseEither value $ withObject "reply" $ \reply -> do
        repo <- objectAt ["data", "repository"] reply
        pr <- objectAt ["pullRequest"] repo
        GatherReply
            <$> repoNamed repo
            <*> pr .: "title"
            <*> commentOf pr
            <*> (pr .: "baseRefOid" >>= named "commit sha" parseSha)
            <*> (pr .: "headRefOid" >>= named "commit sha" parseSha)
            <*> postsOf pr
            <*> for linked (\() -> pr .: "closingIssuesReferences" >>= page issue)
            <*> (pr .: "reviews" >>= page (withObject "comment" postedOf))
            <*> threadsOf pr
  where
    issue = withObject "issue" $ \o ->
        Issue
            <$> o .: "number"
            <*> o .: "title"
            <*> commentOf o
            <*> o .: "url"
            <*> (o .: "repository" >>= repoNamed)
            <*> commentsOf o

-- | A repository node's own name, which its query asks for as @nameWithOwner@.
repoNamed :: Object -> Parser Repo
repoNamed o = o .: "nameWithOwner" >>= named "repo" parseRepo

commentsOf :: Object -> Parser (Page Comment)
commentsOf o = oldestFirst (.createdAt) <$> (o .: "comments" >>= page comment)

postsOf :: Object -> Parser (Page Posted)
postsOf o =
    oldestFirst postedAt
        <$> (o .: "comments" >>= page (withObject "comment" postedOf))

threadsOf :: Object -> Parser (Page Thread)
threadsOf o = o .: "reviewThreads" >>= page thread
  where
    thread = withObject "thread" $ \t ->
        Thread
            <$> t .: "path"
            <*> (anchorOf <$> t .:? "subjectType" <*> t .:? "diffSide" <*> t .:? "line")
            <*> t .: "isResolved"
            <*> t .: "isOutdated"
            <*> postsOf t

{- | Sorted in code, not trusted to GitHub's order. A stable sort: comments
stamped alike keep GitHub's order.
-}
oldestFirst :: (a -> UTCTime) -> Page a -> Page a
oldestFirst at p = p {nodes = sortOn at p.nodes}

comment :: Value -> Parser Comment
comment = withObject "comment" commentOf

-- | A comment's fields, in a comment or in an issue, which carries them too.
commentOf :: Object -> Parser Comment
commentOf o = do
    viewer <- o .: "viewerDidAuthor"
    login <- o .:? "author" >>= traverse (.: "login")
    association <- associationOf <$> o .: "authorAssociation"
    createdAt <- o .: "createdAt"
    body <- bodyOf o
    -- An issue has no isMinimized: GitHub never hides one.
    visibility <-
        o .:? "isMinimized" >>= \case
            Just True -> Hidden . fmap Reason <$> o .:? "minimizedReason"
            Just False -> pure Shown
            Nothing -> pure Shown
    pure
        Comment
            { author = authorOf viewer login
            , association
            , createdAt
            , body
            , visibility
            }

-- | A comment, by an app bot when its author's @__typename@ is @Bot@ and not ours.
postedOf :: Object -> Parser Posted
postedOf o = do
    c <- commentOf o
    typename <- o .:? "author" >>= fmap join . traverse (.:? "__typename")
    pure $ case (c.author, typename :: Maybe Text) of
        (Login login, Just "Bot") ->
            ByBot
                BotComment
                    { login
                    , createdAt = c.createdAt
                    , body = c.body
                    , visibility = c.visibility
                    }
        (Login _, _) -> ByAccount c
        (Viewer, _) -> ByAccount c

{- | A deleted account's comments have a null author, which GitHub shows as
@ghost@.
-}
authorOf :: Bool -> Maybe Text -> Author
authorOf viewer login
    | viewer = Viewer
    | otherwise = Login (fromMaybe "ghost" login)

anchorOf :: Maybe Text -> Maybe Text -> Maybe Natural -> Anchor
anchorOf (Just "LINE") (Just "RIGHT") (Just line) = OnLine line
anchorOf _ _ _ = OnFile

page :: (Value -> Parser a) -> Value -> Parser (Page a)
page node = withObject "connection" $ \o ->
    Page <$> o .: "totalCount" <*> (o .: "nodes" >>= traverse node)

objectAt :: [Text] -> Object -> Parser Object
objectAt keys start = foldl step (pure start) keys
  where
    step parent key = parent >>= \o -> o .: Key.fromText key >>= withObject (Text.unpack key) pure

{- | A body with LF line ends: bodies edited on github.com end theirs in
CRLF, and 'lfBreaks' maps every other break too.
-}
bodyOf :: Object -> Parser Text
bodyOf o = lfBreaks <$> o .: "body"

{- | The PR's three sources, and our earlier findings: what triage decides
this round.
-}
data FromPr = FromPr
    { sources :: [Source]
    , earlier :: [Earlier]
    , lastPosted :: Maybe Round
    -- ^ The latest round any of our markers names: none before our first review.
    }
    deriving stock (Eq, Show)

-- | A finding an earlier round posted, and the latest round that posted it.
data Earlier = Earlier {posted :: Round, finding :: Finding FindingId}
    deriving stock (Eq, Show)

{- | Ours is a comment the query's account wrote that ends in a marker: an
inline thread's first comment, or a bullet of a summary review. Each reads
back into a finding, once per id: an inline thread's text wins over the
bullets that raised it again. Its round is the latest of every marker that
posted it, so a round that only raised earlier findings again still counts.
A summary's own marker counts its round too, so a round that kept no
finding still counts. A comment that does not read back is no finding: its
text stays in the conversation for the lead to read. What else the
'trusted' authors wrote on the PR or its issues is data, in the
conversation and the @linked_issue@ body, and never a finding. Other
authors' comments are left out of every source, and counted, and so are the
title and body of an issue another author opened.
-}
fromPr :: GatherReply -> FromPr
fromPr reply =
    FromPr
        { sources =
            [ case source of
                Description ->
                    Log.Description reply.opening.author reply.opening.association (prBody reply)
                Issues ->
                    Body (prKind source) (readableBody (issuesBody reply.repository) reply.issues)
                Talk -> Log.Conversation (conversationOf reply unread)
            | source <- [minBound .. maxBound]
            ]
        , earlier =
            Map.elems
                ( Map.unionWith
                    inlineText
                    ( Map.fromListWith
                        later
                        [(f.id, Earlier posted f) | ((_, posted), Just f) <- threads]
                    )
                    ( Map.fromListWith
                        later
                        [(b.id, Earlier b.posted (summaryFinding b)) | b <- bullets]
                    )
                )
        , lastPosted =
            fmap maximum . NonEmpty.nonEmpty $
                [posted | ((_, posted), _) <- threads]
                    <> [b.posted | b <- bullets]
                    <> [ markerRound marker
                       | ByAccount Comment {author = Viewer, body} <- reply.reviews.nodes
                       , Just marker <- [parseMarker body]
                       ]
        }
  where
    -- The comment's own location marker places it, not the line GitHub shows it on, which an outdated thread loses.
    threads =
        [ (marker, fst <$> parseInline first)
        | thread <- reply.threads.nodes
        , Just (first, marker) <- [ourMarker thread]
        ]
    (unread, bullets) =
        partitionEithers
            ( concat
                [ parseBullets body
                | ByAccount Comment {author = Viewer, body} <- reply.reviews.nodes
                ]
            )
    later a b = if a.posted >= b.posted then a else b
    inlineText inline bullet = Earlier (max inline.posted bullet.posted) inline.finding

-- | A PR's own sources, in the order 'fromPr' builds them.
data PrSource = Description | Issues | Talk
    deriving stock (Eq, Show, Enum, Bounded)

prKind :: PrSource -> BodyKind
prKind = \case
    Description -> PrBody
    Issues -> LinkedIssue
    Talk -> EarlierThreads

-- | The kinds of a PR's own sources: a diff with no PR logs each empty.
prKinds :: [BodyKind]
prKinds = map prKind [minBound .. maxBound]

-- | Our thread's first comment and the marker it ends in: none when a bot opened it.
ourMarker :: Thread -> Maybe (Text, (FindingId, Round))
ourMarker thread = case thread.comments.nodes of
    ByAccount c : _ -> firstMarker [c]
    ByBot _ : _ -> Nothing
    [] -> Nothing

{- | Who opened a thread of these comments, oldest first: ours when the first
is ours and ends in a finding's marker. The log's decoder rebuilds it from
the comments it reads back, so the two cannot disagree.
-}
threadOwner :: [Comment] -> Owner
threadOwner comments = case firstMarker comments of
    Just (first, (fid, posted)) ->
        Ours
            fid
            posted
            (maybe NotAFinding (ReadAs . (.location) . fst) (parseInline first))
    Nothing -> Others

-- | The first comment, when ours, and the finding's marker it ends in.
firstMarker :: [Comment] -> Maybe (Text, (FindingId, Round))
firstMarker = \case
    Comment {author = Viewer, body} : _ -> case parseMarker body of
        Just (FindingMarker fid posted _) -> Just (body, (fid, posted))
        Just (SummaryMarker _) -> Nothing
        Just (PartMarker {}) -> Nothing
        Nothing -> Nothing
    Comment {author = Login _} : _ -> Nothing
    [] -> Nothing

-- | A bullet shows no why nor fix: the finding points at the summary that listed it.
summaryFinding :: PostedBullet -> Finding FindingId
summaryFinding b =
    Finding
        { id = b.id
        , location = b.location
        , severity = b.severity
        , title = b.title
        , why = sentence ("Raised in round " <> roundText b.posted <> " summary.")
        , fix = sentence ("See round " <> roundText b.posted <> " summary.")
        , exposure = b.exposure
        }
  where
    sentence = knownNonBlank

{- | The title and the description: the conversation is its own source. The
description is the PR author's, whoever that is: the log keeps the author,
so a reader that must trust it checks.
-}
prBody :: GatherReply -> Text
prBody reply =
    paragraphs
        (["# " <> reply.title] <> [capped body | not (Text.null body)])
  where
    body = reply.opening.body

{- | What 'trusted' lets through of every comment, review with a body and
review thread, with the summary bullets given that did not read back.
Entries sort oldest first here, never trusted to GitHub's order. A stable
sort: comments stamped alike keep the order given.
-}
conversationOf :: GatherReply -> [Text] -> Conversation
conversationOf reply unread =
    Conversation
        { entries = sortOn ((.createdAt) . trustedValue . (.comment)) entries
        , threads = map reviewThread reply.threads.nodes
        , bots =
            sortOn
                (.createdAt)
                ( timelineBots
                    <> [b | thread <- reply.threads.nodes, b <- botsOf thread.comments.nodes]
                )
        , bulletsNotRead = unread
        , commentsNotRead = notRead reply.comments
        , reviewsNotRead = notRead reply.reviews
        , threadsNotRead = notRead reply.threads
        , untrusted = untrusted + fromIntegral (length timelineBots)
        }
  where
    timelineBots = botsOf reply.comments.nodes <> botsOf (filter hasBody reply.reviews.nodes)
    (entries, untrusted) =
        keepTrusted
            Entry
            ( map (PrComment,) (accounts reply.comments.nodes)
                <> [(ReviewBody, r) | r <- accounts (filter hasBody reply.reviews.nodes)]
            )
    hasBody = \case
        ByBot b -> not (Text.null (Text.strip b.body))
        ByAccount c -> not (Text.null (Text.strip c.body))

-- | A thread with its path parsed, its owner read and its comments judged.
reviewThread :: Thread -> ReviewThread
reviewThread thread =
    ReviewThread
        { file = maybe (AtOddPath thread.path) AtPath (parsePath thread.path)
        , anchor = thread.anchor
        , resolved = thread.resolved
        , outdated = thread.outdated
        , {- Our comments are always trusted, so a thread we opened starts its
          trusted comments too. From those, as the log's decoder reads them.
          -}
          owner = threadOwner (map trustedValue comments)
        , comments
        , notRead = notRead thread.comments
        , untrusted = untrusted + fromIntegral (length (botsOf thread.comments.nodes))
        }
  where
    (comments, untrusted) = trustedComments (accounts thread.comments.nodes)

-- | The comments not by an app bot: 'trusted' judges them.
accounts :: [Posted] -> [Comment]
accounts posts = [c | ByAccount c <- posts]

{- | The app bots' comments. A conversation counts them among those it left
out too, as 'trusted' did before bots were told apart, so a reader that
never sees them reads the same text.
-}
botsOf :: [Posted] -> [BotComment]
botsOf posts = [b | ByBot b <- posts]

{- | Each issue of the PR's own repository: its number, title, URL, body and
comments. Another repository's issue is left out: anyone
may write one, and @Fixes other/repo#1@ links it. An issue 'trusted' does
not let through keeps only its number and its trusted comments.
-}
issuesBody :: Repo -> Page Issue -> Text
issuesBody repository issues =
    paragraphs
        ( concatMap issuePart own
            <> unreadLine issues "linked issue" "linked issues"
            <> leftOutLine
                (fromIntegral (length issues.nodes - length own))
                "linked issue of another repository"
                "linked issues of other repositories"
        )
  where
    own = [i | i <- issues.nodes, i.repository == repository]
    issuePart i =
        maybe (withheld i) (pure . opened) (trusted (.opening) i)
            <> issueComments i.comments
    withheld i =
        [ "## #" <> tshow i.number
        , "Issue title and body " <> notTrusted <> " left out."
        ]

-- | A trusted issue's number, title, URL and body.
opened :: Trusted Issue -> Text
opened t =
    "## #"
        <> tshow i.number
        <> " "
        <> i.title
        <> "\n"
        <> i.url
        <> "\n\n"
        <> capped i.opening.body
  where
    i = trustedValue t

{- | An issue's comments 'trusted' lets through, oldest first as the parse
sorted them, then a line if a page left comments out and one counting the
untrusted ones.
-}
issueComments :: Page Comment -> [Text]
issueComments comments =
    map (stampedText ["comment"]) kept
        <> unreadLine comments "comment" "comments"
        <> untrustedLine left
  where
    (kept, left) = trustedComments comments.nodes

-- | The comments 'trusted' lets through, and how many it left out.
trustedComments :: [Comment] -> ([Trusted Comment], Natural)
trustedComments = keepTrusted (const id) . map ((),)

-- | The comments 'trusted' lets through, each made with its label, and how many it left out.
keepTrusted ::
    (label -> Trusted Comment -> a) -> [(label, Comment)] -> ([a], Natural)
keepTrusted made given = (kept, fromIntegral (length given - length kept))
  where
    kept = [made label t | (label, c) <- given, Just t <- [trusted id c]]

-- | How many more a page holds than it read.
notRead :: Page a -> Natural
notRead p = p.total - fromIntegral (length p.nodes)

-- | A line naming what a page left out, if anything.
unreadLine :: Page a -> Text -> Text -> [Text]
unreadLine = notReadLine . notRead

-- * Similar PRs

-- | A commit from ctx's @similar@ file: an earlier commit on the changed paths.
data SimilarCommit = SimilarCommit {sha :: Sha, subject :: Text}
    deriving stock (Eq, Show)

-- | ctx's @similar@ file: @<sha> <subject>@ per line, newest first.
parseSimilarCommits :: Text -> Either String [SimilarCommit]
parseSimilarCommits = traverse row . filter (not . Text.null) . Text.lines
  where
    row line = case Text.breakOn " " line of
        (raw, subject) | Just sha <- parseSha raw -> Right (SimilarCommit sha (Text.drop 1 subject))
        _ -> Left ("not a similar commit: " <> Text.unpack line)

-- | An earlier PR, as a link: its discussion stays on GitHub.
data SimilarPr = SimilarPr
    { number :: Natural
    , title :: Text
    , url :: Text
    , status :: PrStatus
    }
    deriving stock (Eq, Show)

{- | Where an earlier PR stands. A merged PR's day is 'Nothing' when GitHub
gave no readable @mergedAt@. A @state@ GitHub may add later is
'StatusUnknown', its text never echoed.
-}
data PrStatus = Merged (Maybe Day) | Open | Closed | StatusUnknown
    deriving stock (Eq, Show)

{- | 'similarPrsQuery''s reply, each commit with its PR. Total: an earlier
PR is context, so a bad reply never fails the gather. A commit GitHub does
not know is null, one it links to no PR has none and one whose PR node is
malformed is skipped: all three have no PR. An execution error under a
commit leaves the whole source unread, named by its kind; any other error,
or a reply with no repository object, leaves it unread with no kind.
-}
parseSimilarPrs ::
    NonEmpty SimilarCommit ->
    Value ->
    Readable [(SimilarCommit, Maybe SimilarPr)]
parseSimilarPrs commits value =
    fromRight (Unreadable Nothing) $
        optionalErrors [["repository", alias] | (alias, _) <- aliased] value >>= \case
            Unreadable kind -> Right (Unreadable kind)
            Readable () -> flip parseEither value $ withObject "reply" $ \reply -> do
                repo <- objectAt ["data", "repository"] reply
                Readable
                    <$> for
                        aliased
                        (\(alias, commit) -> (commit,) <$> (prOf repo alias <|> pure Nothing))
  where
    aliased = zip commitAliases (NonEmpty.toList commits)
    prOf repo alias = do
        object <- repo .: Key.fromText alias
        join <$> traverse firstPr object
    firstPr = withObject "commit" $ \o -> do
        prs <- o .: "associatedPullRequests" >>= (.: "nodes")
        traverse pr (listToMaybe prs)
    pr = withObject "pull request" $ \o ->
        SimilarPr
            <$> o .: "number"
            <*> o .: "title"
            <*> o .: "url"
            <*> (o .: "state" >>= statusOf o)
    statusOf o = \case
        "MERGED" -> Merged <$> ((fmap utctDay <$> o .:? "mergedAt") <|> pure Nothing)
        "OPEN" -> pure Open
        "CLOSED" -> pure Closed
        (_ :: Text) -> pure StatusUnknown

{- | Each earlier PR once, as one link line, in the order of the newest
commit that carries it. GitHub lists a commit's PRs oldest first, so a
commit's PR is the first to carry it, usually the one that merged it. Then
the commits with no PR. A title is untrusted text: its line breaks become
spaces, so one PR is one line.
-}
similarPrsBody :: [(SimilarCommit, Maybe SimilarPr)] -> Text
similarPrsBody commits =
    paragraphs . filter (not . Text.null) $
        [ case nubOrdOn (.number) (mapMaybe snd commits) of
            [] -> ""
            prs ->
                Text.intercalate "\n" $
                    "Earlier PRs on the changed paths, newest first:\n" : map prLine prs
        , similarCommitsBody [c | (c, Nothing) <- commits]
        ]
  where
    prLine pr =
        "- #"
            <> tshow pr.number
            <> " "
            <> oneLine pr.title
            <> statusText pr.status
            <> " "
            <> oneLine pr.url
    statusText = \case
        Merged (Just day) -> " (merged " <> Text.pack (iso8601Show day) <> ")"
        Merged Nothing -> " (merged)"
        Open -> " (open)"
        Closed -> " (closed)"
        StatusUnknown -> ""

{- | Text on one line: each run of whitespace one space. 'Data.Char.isSpace'
misses NEL, LINE SEPARATOR and PARAGRAPH SEPARATOR, which some renderers
still break on.
-}
oneLine :: Text -> Text
oneLine =
    Text.unwords
        . Text.words
        . Text.map (\c -> if c `elem` ['\x85', '\x2028', '\x2029'] then ' ' else c)

-- | Each commit, newest first, with no PR looked up: a diff with no PR asks GitHub nothing.
similarCommitsBody :: [SimilarCommit] -> Text
similarCommitsBody = \case
    [] -> ""
    commits ->
        Text.intercalate "\n" $
            "Earlier commits on the changed paths, newest first:\n" : map commitLine commits

commitLine :: SimilarCommit -> Text
commitLine c = "- `" <> shortSha c.sha <> "` " <> c.subject

-- * The diff index

{- | The files of a @ctx diff@ folder the diff index reads. @attributes@ is
@git check-attr -a -z@ on the changed paths, as 'parseAttributes' reads it.
-}
data DiffFolder = DiffFolder
    { index :: Text
    , status :: Text
    , diff :: Text
    , attributes :: Text
    }
    deriving stock (Eq, Show)

{- | The diff's files: paths from @index@ (from @--name-only -z@, so never
quoted), each change from @status@, row for row in the same order, and the
hunks from the @\@\@@ headers inside each file's range of @diff@. Its filter
is the one 'classify' gives from its attributes and its change's 'Defaults';
its marks, the ones 'readMarks' reads from its attributes and hunks. A folder
whose files disagree is a bug: 'Left'.

A path 'parsePath' refuses, with a space or a colon, is left out: no finding
can name it, and the reviewers still read it in the diff.
-}
diffIndex :: DiffFolder -> Either String [DiffFile]
diffIndex folder = do
    sections <- diffSections folder
    changes <- traverse changeOf (Text.lines folder.status)
    when (length sections /= length changes) $
        Left
            ( show (length sections)
                <> " index rows for "
                <> show (length changes)
                <> " status rows"
            )
    byPath <- parseAttributes folder.attributes
    catMaybes <$> zipWithM (file byPath) sections changes
  where
    file byPath section change = do
        (hunks, texts) <- unzip <$> traverse hunkText (hunkSections section.body)
        pure $ do
            path <- parsePath section.path
            change' <- change
            let given = Map.findWithDefault (attrs []) path byPath
            pure
                DiffFile
                    { path
                    , change = change'
                    , filtered = classify given path (defaultsOf change' section.body)
                    , marks = readMarks (attrState TestAttr given) path texts
                    , hunks
                    }

-- | A file's section of the @diff@ file.
data DiffSection = DiffSection
    { path :: Text
    -- ^ As @index@ writes it, never quoted.
    , first :: Int
    -- ^ Its first line's number in @diff@, from 1.
    , body :: [Text]
    }
    deriving stock (Eq, Show)

-- | Each file's section, in @index@'s order.
diffSections :: DiffFolder -> Either String [DiffSection]
diffSections folder = map section <$> traverse indexRow (Text.lines folder.index)
  where
    diffLines = Text.lines folder.diff
    section (path, first, final) =
        DiffSection
            { path
            , first
            , body = take (final - first + 1) (drop (first - 1) diffLines)
            }

{- | What the default rules may read of a file with this change and diff
section. An added file's header is its first 40 lines, the @+@ lines of its one
hunk. A renamed or copied file gets no default: a PR that moves an edited file
into vendor\/ must not hide its edits, as git shows no deletion beside it.
-}
defaultsOf :: Change -> [Text] -> Defaults
defaultsOf = \case
    Added ->
        PathAndHeader
            . take 40
            . mapMaybe (Text.stripPrefix "+")
            . drop 1
            . dropWhile (not . isHunkHeader)
    Modified -> const PathRules
    Deleted -> const PathRules
    TypeChanged -> const PathRules
    Renamed _ -> const NoDefaults
    Copied _ -> const NoDefaults

-- | @<path> <first> <last>@, read from the right: the path may hold spaces.
indexRow :: Text -> Either String (Text, Int, Int)
indexRow row = case reverse (Text.splitOn " " row) of
    final : first : path@(_ : _)
        | Right (f, "") <- decimal first
        , Right (l, "") <- decimal final ->
            Right (Text.intercalate " " (reverse path), f, l)
    _ -> Left ("not an index row: " <> Text.unpack row)

{- | A @git diff --name-status@ row's change. 'Right' 'Nothing' for a rename
or copy whose source path 'parsePath' refuses.
-}
changeOf :: Text -> Either String (Maybe Change)
changeOf row = case Text.splitOn "\t" row of
    [code, _] -> case code of
        "A" -> Right (Just Added)
        "M" -> Right (Just Modified)
        "D" -> Right (Just Deleted)
        "T" -> Right (Just TypeChanged)
        _ -> unknown
    [code, from, _] -> case Text.uncons code of
        Just ('R', _) -> Right (Renamed <$> (gitPath from >>= parsePath))
        Just ('C', _) -> Right (Copied <$> (gitPath from >>= parsePath))
        _ -> unknown
    _ -> unknown
  where
    unknown = Left ("not a status row: " <> Text.unpack row)

-- | Each hunk of a file's diff section: its @\@\@@ header and the lines up to the next.
hunkSections :: [Text] -> [(Text, [Text])]
hunkSections section = case dropWhile (not . isHunkHeader) section of
    [] -> []
    header : rest ->
        let (body, next) = break isHunkHeader rest in (header, body) : hunkSections next

isHunkHeader :: Text -> Bool
isHunkHeader = Text.isPrefixOf "@@ "

{- | A hunk's range from its header, and its text: the funcname git prints
after the header's closing @\@\@@ and one space, and the body.
-}
hunkText :: (Text, [Text]) -> Either String (Hunk, HunkText)
hunkText (header, body) = do
    hunk <- hunkOf header
    let closed = Text.drop 3 (snd (Text.breakOn " @@" (Text.drop 3 header)))
    pure
        ( hunk
        , HunkText
            { newStart = hunk.start
            , funcname = fromMaybe closed (Text.stripPrefix " " closed)
            , body
            }
        )

{- | A hunk header, @\@\@ -a[,b] +c[,d] \@\@@: the new side's range from @c@,
@d@ lines long, 1 when @d@ is left out (GNU diffutils unified format).
-}
hunkOf :: Text -> Either String Hunk
hunkOf header = maybe (Left ("not a hunk header: " <> Text.unpack header)) Right $ do
    rest <- Text.stripPrefix "@@ -" header
    range <-
        Text.takeWhile (/= ' ') <$> Text.stripPrefix " +" (snd (Text.breakOn " +" rest))
    case Text.splitOn "," range of
        [start] -> Hunk <$> natural start <*> pure 1
        [start, count] -> Hunk <$> natural start <*> natural count
        _ -> Nothing
  where
    natural raw = case decimal raw of
        Right (n, "") -> Just n
        _ -> Nothing

{- | A path as git prints it under @core.quotePath@: as is, or in double
quotes with C escapes and each byte past ASCII in octal. 'Nothing' for
quoting git never writes, or bytes that are not UTF-8.
-}
gitPath :: Text -> Maybe Text
gitPath raw = case Text.stripPrefix "\"" raw >>= Text.stripSuffix "\"" of
    Nothing -> Just raw
    Just quoted ->
        bytes (Text.unpack quoted)
            >>= either (const Nothing) Just . decodeUtf8' . ByteString.pack
  where
    bytes = \case
        [] -> Just []
        '\\' : a : b : c : rest
            | all isOctDigit [a, b, c]
            , [(n, "")] <- readOct [a, b, c] ->
                (fromIntegral (n :: Int) :) <$> bytes rest
        '\\' : c : rest -> lookup c escapes >>= \e -> (fromIntegral (ord e) :) <$> bytes rest
        c : rest -> (ByteString.unpack (encodeUtf8 (Text.singleton c)) <>) <$> bytes rest
    escapes =
        [ ('a', '\a')
        , ('b', '\b')
        , ('t', '\t')
        , ('n', '\n')
        , ('v', '\v')
        , ('f', '\f')
        , ('r', '\r')
        , ('"', '"')
        , ('\\', '\\')
        ]
