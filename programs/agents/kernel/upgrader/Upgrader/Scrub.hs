{- | Redacts what must not reach a public issue: paths, local names,
addresses, deny words and secrets. Pure: the shell ('Upgrader.Shell')
gathers every local fact into a 'Context' first, and maps the result to
@upgrader-scrub@'s exit code.

One left-to-right scan over the body. At each position every class's
matcher runs; the leftmost match wins, then the longest, then the earlier
'Class' (POSIX leftmost-longest). A match becomes @[redacted:<class>]@,
which every later scan keeps as one opaque piece, its brackets delimiters.
Every mention of the target repository is opaque the same way: no class
redacts it. Scans repeat until one redacts nothing, so scrubbing the output
finds no hit.
-}
module Upgrader.Scrub (
    Class (..),
    classId,
    Line (..),
    Column (..),
    Hit (..),
    renderHit,
    Span (..),
    Visibility (..),
    ghAnswer,
    UserName (..),
    HostName (..),
    RepoName,
    parseRepoName,
    repoNameText,
    repoCandidates,
    DenyWord,
    parseDenyWord,
    parseDenyFile,
    Context (..),
    Scrubbed (..),
    scrub,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (eitherDecodeStrict, withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.Char (
    isAlphaNum,
    isAscii,
    isAsciiLower,
    isAsciiUpper,
    isDigit,
    isHexDigit,
    isMark,
    isSpace,
    toLower,
    toUpper,
 )
import Data.List (dropWhileEnd, find, isPrefixOf, isSuffixOf, nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Network.URI (isIPv4address, isIPv6address)
import Numeric (readHex)
import System.Exit (ExitCode (..))
import Text.Read (readMaybe)

-- | The order is the overlap priority: on a tie the earlier class wins.
data Class
    = Secret
    | DenyList
    | AbsPath
    | UserHost
    | Email
    | PrivateRepo
    | Ip
    | User
    | Host
    deriving stock (Eq, Ord, Show, Enum, Bounded)

classId :: Class -> Text
classId = \case
    Secret -> "secret"
    DenyList -> "deny-list"
    AbsPath -> "abs-path"
    UserHost -> "user-host"
    Email -> "email"
    PrivateRepo -> "private-repo"
    Ip -> "ip"
    User -> "user"
    Host -> "host"

-- | 1-based. Only LF ends a line: a CR stays in it as a column.
newtype Line = Line Int
    deriving stock (Eq, Show)

-- | 1-based, in code points.
newtype Column = Column Int
    deriving stock (Eq, Show)

-- | Where a redacted match started in the input.
data Hit = Hit {hitClass :: Class, hitLine :: Line, hitColumn :: Column}
    deriving stock (Eq, Show)

-- | The stderr line of a hit: @<class>\\t<line>:<col>@.
renderHit :: Hit -> Text
renderHit (Hit cls (Line line) (Column column)) =
    classId cls <> "\t" <> tshow line <> ":" <> tshow column

-- | Code-point offsets into the body, the end exclusive.
data Span = Span {start :: Int, end :: Int}
    deriving stock (Eq, Show)

-- | gh's answer for a repository.
data Visibility = Public | NotFound | Private | Internal
    deriving stock (Eq, Show)

{- | What @gh repo view <owner/name> --json visibility@ said: its exit code,
stdout and stderr. GitHub answers not-found for a private repository the
token cannot see too, so that one is left like a public one. Any other
failure (no auth exits 4, a network error 1) is our error text: an
unanswered check must never let a body through.
-}
ghAnswer :: ExitCode -> ByteString -> ByteString -> Either Text Visibility
ghAnswer exit out err = case exit of
    ExitSuccess -> case parseEither (withObject "repository" (.: "visibility"))
        =<< eitherDecodeStrict out of
        Right ("PUBLIC" :: Text) -> Right Public
        Right "PRIVATE" -> Right Private
        Right "INTERNAL" -> Right Internal
        Right other -> Left ("gh answered visibility " <> other)
        Left reason -> Left ("unreadable gh answer: " <> Text.pack reason)
    ExitFailure 1
        | "GraphQL: Could not resolve to a Repository" `Text.isPrefixOf` stderr ->
            Right NotFound
    ExitFailure code ->
        Left $
            "gh exited "
                <> tshow code
                <> foldMap (": " <>) (listToMaybe (Text.lines stderr))
  where
    stderr = decodeUtf8Lenient err

newtype UserName = UserName Text
    deriving stock (Eq, Show)

-- | The machine's node name, as @uname -n@ prints it.
newtype HostName = HostName Text
    deriving stock (Eq, Show)

{- | @owner/name@ in lower case: GitHub compares both case-insensitively.
Built by 'parseRepoName' and 'repoCandidates'.
-}
newtype RepoName = RepoName Text
    deriving stock (Eq, Ord, Show)

-- | The whole text one @owner/name@, such as @--repo@ takes.
parseRepoName :: Text -> Maybe RepoName
parseRepoName text = case ownerName (Text.unpack text) of
    Just (name, n, []) | n == Text.length text -> Just name
    _ -> Nothing

repoNameText :: RepoName -> Text
repoNameText (RepoName name) = name

{- | Every repository a scan of the body may ask 'Context' about, so the shell
can ask gh about each first. Text inside a secret's span is never sent to
gh: the scan never asks about it either. Whatever ends a secret counts as
the end of a redaction, as it is to the scan. The target is listed too.
-}
repoCandidates :: [Span] -> Text -> Set RepoName
repoCandidates secrets = Set.fromList . go 0 Nothing . Text.unpack
  where
    go _ _ [] = []
    go offset before s@(c : more)
        -- What follows a secret follows its placeholder.
        | any (inside offset) secrets = go (offset + 1) (Just ']') more
        | otherwise =
            [mention.name | Just mention <- [mentionAt secrets offset before s]]
                <> go (offset + 1) (Just c) more

-- | A literal from the deny file: trimmed and non-empty.
newtype DenyWord = DenyWord Text
    deriving stock (Eq, Show)

-- | Nothing for a blank line or a @#@ comment.
parseDenyWord :: Text -> Maybe DenyWord
parseDenyWord line = case Text.strip line of
    "" -> Nothing
    word
        | "#" `Text.isPrefixOf` word -> Nothing
        | otherwise -> Just (DenyWord word)

-- | One word per line; an empty file is an empty list.
parseDenyFile :: Text -> [DenyWord]
parseDenyFile = mapMaybe parseDenyWord . Text.lines

-- | Every local fact the scan needs, gathered by the shell.
data Context = Context
    { user :: UserName
    , host :: HostName
    , target :: RepoName
    , deny :: [DenyWord]
    , visibility :: Map RepoName Visibility
    -- ^ gh's answer for every name 'repoCandidates' lists
    , secrets :: [Span]
    -- ^ gitleaks' finds, from 'Upgrader.Scrub.Gitleaks.gitleaksSpans'
    }
    deriving stock (Show)

data Scrubbed = Scrubbed {body :: Text, hits :: [Hit]}
    deriving stock (Eq, Show)

scrub :: Context -> Text -> Scrubbed
scrub ctx input =
    Scrubbed
        { body = Text.concat (map pieceText final)
        , hits = [Hit cls at.line at.column | Redacted at cls <- final]
        }
  where
    final = fixpoint (scan (longest ctx)) (pieces ctx.target input)
    fixpoint step ps = maybe ps (fixpoint step) (step ps)

{- | A body cut at its placeholders and target mentions, each kept character
at its input position. Both are opaque: no matcher looks into them.
-}
data Piece
    = Kept Position Char
    | Placeholder Text
    | Target Text
    | Redacted Position Class

data Position = Position {offset :: Int, line :: Line, column :: Column}

pieces :: RepoName -> Text -> [Piece]
pieces target = go Nothing (Position 0 (Line 1) (Column 1)) . Text.unpack
  where
    go _ _ [] = []
    go before at s@(c : more) = case opaqueAt before s of
        -- Neither a placeholder nor a repository name holds an LF.
        Just (piece, n) -> piece (Text.pack (take n s)) : go (Just ']') (along n at) (drop n s)
        Nothing -> Kept at c : go (Just c) (next c at) more
    opaqueAt before s =
        listToMaybe $
            [(Placeholder, length held) | held <- placeholders, held `isPrefixOf` s]
                <> [ (Target, n)
                   | not (maybe False isOwnerChar before)
                   , Just (name, n, _) <- [ownerName s]
                   , name == target
                   ]
    placeholders = map (Text.unpack . placeholder) [minBound ..]
    along n (Position o l (Column col)) = Position (o + n) l (Column (col + n))
    next = \case
        '\n' -> \(Position o (Line l) _) -> Position (o + 1) (Line (l + 1)) (Column 1)
        _ -> along 1

pieceText :: Piece -> Text
pieceText = \case
    Kept _ c -> Text.singleton c
    Placeholder held -> held
    Target held -> held
    Redacted _ cls -> placeholder cls

placeholder :: Class -> Text
placeholder cls = "[redacted:" <> classId cls <> "]"

{- | What a matcher sees at a position: the character before, or Nothing at
the start; the kept characters before it back to the last placeholder,
nearest first; and the kept characters up to the next placeholder.
@cutShort@ says that placeholder hid text that went on: a redaction of an
earlier pass, which hid what followed @rest@ when that pass looked here, or
the target, which is cut out of a longer token.
-}
data Cursor = Cursor
    { offset :: Int
    , before :: Maybe Char
    , behind :: String
    , rest :: String
    , cutShort :: Bool
    }

-- | The length of the longest match starting at the cursor, at least 1.
type Matcher = Cursor -> Maybe Int

-- | One pass; Nothing when it redacts nothing.
scan :: (Cursor -> Maybe (Class, Int)) -> [Piece] -> Maybe [Piece]
scan match input = case go Nothing [] input of
    (_, False) -> Nothing
    (out, True) -> Just out
  where
    go _ _ [] = ([], False)
    go before behind ps@(Kept at c : more) =
        case match (cursorAt at.offset before behind ps) of
            Just (cls, n) -> (Redacted at cls : fst (opaque (drop n ps)), True)
            Nothing -> prepend (Kept at c) (go (Just c) (c : behind) more)
    go _ _ (piece@(Placeholder _) : more) = prepend piece (opaque more)
    go _ _ (piece@(Target _) : more) = prepend piece (opaque more)
    go _ _ (piece@(Redacted _ _) : more) = prepend piece (opaque more)
    opaque = go (Just ']') []
    prepend piece (out, changed) = (piece : out, changed)
    -- Lazy: a matcher reads a short prefix of the run, and the end only
    -- when it reaches it.
    cursorAt offset before behind ps =
        let (rest, cutShort) = keptRun ps
         in Cursor {offset, before, behind, rest, cutShort}
    keptRun = \case
        Kept _ c : more -> let (cs, cut) = keptRun more in (c : cs, cut)
        [] -> ([], False)
        Placeholder _ : _ -> ([], False)
        Target _ : _ -> ([], True)
        Redacted _ _ : _ -> ([], True)

longest :: Context -> Cursor -> Maybe (Class, Int)
longest ctx cursor =
    listToMaybe . sortOn (\(cls, n) -> (Down n, cls)) $
        [(cls, n) | cls <- [minBound ..], Just n <- [matcher ctx cls cursor]]

matcher :: Context -> Class -> Matcher
matcher ctx = \case
    Secret -> inSecret ctx.secrets
    DenyList -> wordsOf [word | DenyWord word <- ctx.deny]
    AbsPath -> pathMatching isAbsPath
    UserHost -> atMatching (isUserHost ctx.user ctx.host)
    Email -> atMatching isEmail
    PrivateRepo -> privateRepo ctx.secrets ctx.visibility
    Ip -> ip
    User -> pathMatching (isOwnedBy ctx.user)
    Host -> wordsOf (hostWords ctx.host)

{- | The rest of a secret's span from the cursor on. Anywhere inside, not only
at its start: when another match cut into the span first, the rest of the
secret still goes. A span stops at a placeholder and goes on behind it.
-}
inSecret :: [Span] -> Matcher
inSecret secrets cursor =
    maximumMaybe
        [ length (take (secret.end - cursor.offset) cursor.rest)
        | secret <- secrets
        , inside cursor.offset secret
        ]

inside :: Int -> Span -> Bool
inside offset secret = secret.start <= offset && offset < secret.end

{- | A repository gh called private or internal, or one it cannot see named
by a GitHub reference: GitHub answers not-found for a private repository
the token cannot see too. A bare name it cannot see stays, as most such
pairs are paths. A name gh was not asked about is a shell bug, so it
throws: 'repoCandidates' lists every name a scan reaches. Hence no
repository starts inside a secret, and none runs on into a redaction of an
earlier pass or the target: the candidate saw its whole name.
-}
privateRepo :: [Span] -> Map RepoName Visibility -> Matcher
privateRepo secrets visibility cursor
    | any (inside cursor.offset) secrets = Nothing
    | otherwise = do
        mention <- mentionAt secrets cursor.offset cursor.before cursor.rest
        guard (not (null mention.after && cursor.cutShort))
        case (Map.lookup mention.name visibility, mention.reference) of
            (Just Private, _) -> Just mention.end
            (Just Internal, _) -> Just mention.end
            (Just NotFound, GitHubReference) -> Just mention.end
            (Just NotFound, BareName) -> Nothing
            (Just Public, _) -> Nothing
            (Nothing, _) -> error ("no gh answer for " <> show mention.name)

-- Repositories ---------------------------------------------------------------

-- | A repository named in the body, from the position it starts at.
data Mention = Mention
    { name :: RepoName
    , nameStart :: Int
    -- ^ where @owner/name@ starts
    , end :: Int
    -- ^ where @owner/name@ ends
    , after :: String
    -- ^ what follows the name's characters, as 'ownerName' gives it
    , reference :: Reference
    }

-- | How a body names a repository.
data Reference
    = -- | A GitHub URL, or @owner/name@ with an issue @#12@ or a ref @\@v4@
      GitHubReference
    | -- | @owner/name@, perhaps with more path behind it
      BareName

{- | 'repoAt', unless a secret holds part of the name: gh never sees a
secret, and the scan asks gh only about what 'repoCandidates' listed.
-}
mentionAt :: [Span] -> Int -> Maybe Char -> String -> Maybe Mention
mentionAt secrets offset before s = do
    mention <- repoAt before s
    let name = Span (offset + mention.nameStart) (offset + mention.end)
    guard (not (any (overlaps name) secrets))
    pure mention
  where
    overlaps a b = a.start < b.end && b.start < a.end

{- | A repository named at the cursor: a GitHub URL (web, raw, API, SSH,
git) with what follows it, or a bare @owner/name@ that starts a token.
-}
repoAt :: Maybe Char -> String -> Maybe Mention
repoAt before s
    | maybe False isInToken before = Nothing
    | otherwise = gitHubUrl s <|> bare
  where
    isInToken c = isAlphaNum c || c `elem` ("-_./\\@~" :: String)
    bare = do
        (name, n, after) <- ownerName s
        pure
            Mention
                { name
                , nameStart = 0
                , end = n
                , after
                , reference = if isIssueOrRef after then GitHubReference else BareName
                }
    isIssueOrRef = \case
        '#' : c : _ -> isDigit c
        '@' : c : _ -> isAlphaNum c
        _ -> False

{- | A URL of a host GitHub serves repositories at (RFC 3986): any scheme or
none, as scheme-relative @//@, userinfo, a port, or the SCP form
@git\@github.com:owner/name@.
-}
gitHubUrl :: String -> Maybe Mention
gitHubUrl s = do
    let scheme = maybe 0 length (find (`isPrefixFold` s) schemes)
        afterScheme = drop scheme s
        userinfo = case span isUserinfoChar afterScheme of
            (info, '@' : _) -> length info + 1
            _ -> 0
        atHost = drop userinfo afterScheme
    host <- find (`isPrefixFold` atHost) hosts
    (separator, atOwner) <- pathStart (drop (length host) atHost)
    (name, n, after) <- ownerName atOwner
    let nameStart = scheme + userinfo + length host + separator
    pure
        Mention
            { name
            , nameStart
            , end = nameStart + n
            , after
            , reference = GitHubReference
            }
  where
    schemes = ["https://", "http://", "ssh://", "git+ssh://", "git://", "//"]
    hosts =
        [ "api.github.com/repos"
        , "raw.githubusercontent.com"
        , "www.github.com"
        , "github.com"
        ]
    isUserinfoChar c = not (isSpace c || c `elem` ("/@[]()<>\"'`" :: String))
    pathStart = \case
        '/' : path -> Just (1, path)
        ':' : more -> case span isDigit more of
            (port@(_ : _), '/' : path) -> Just (length port + 2, path)
            _ -> Just (1, more)
        _ -> Nothing

{- | @owner/name@ at the start: the name in lower case, the length it takes
and what follows the name's characters. A name loses the full stops that
end a sentence and a @.git@ suffix.
-}
ownerName :: String -> Maybe (RepoName, Int, String)
ownerName s = case span isOwnerChar s of
    (owner@(first : _), '/' : afterSlash) | first /= '-' -> do
        let (run, after) = span isNameChar afterSlash
            name = dropGit (dropWhileEnd (== '.') run)
        guard (name `notElem` ["", ".", ".."])
        pure
            ( RepoName (Text.pack (map foldCase (owner <> "/" <> name)))
            , length owner + 1 + length name
            , after
            )
    _ -> Nothing
  where
    isNameChar c = isOwnerChar c || c `elem` ("._" :: String)
    dropGit name
        | ".git" `isSuffixOf` name = take (length name - 4) name
        | otherwise = name

-- | GitHub owners: ASCII letters, digits and hyphens.
isOwnerChar :: Char -> Bool
isOwnerChar c = (isAscii c && isAlphaNum c) || c == '-'

{- | A whole word, in any case. Boundaries are any non-alphanumeric
character, so @AcmeApp@ hides @acme@ from the word @acme@: camelCase is
missed.
-}
wordsOf :: [Text] -> Matcher
wordsOf literals cursor
    | isWordChar cursor.before = Nothing
    | otherwise =
        maximumMaybe
            [ n
            | word <- map Text.unpack literals
            , let n = length word
            , n > 0
            , sameFold word (take n cursor.rest)
            , not (isWordChar (listToMaybe (drop n cursor.rest)))
            ]
  where
    isWordChar = maybe False isAlphaNum

-- | The full node name and its first label; @localhost@ names nothing.
hostWords :: HostName -> [Text]
hostWords (HostName name) =
    filter (`notElem` ["", "localhost"]) . map (Text.map foldCase) $
        nub [name, firstLabel name]

firstLabel :: Text -> Text
firstLabel = Text.takeWhile (/= '.')

-- Paths ------------------------------------------------------------------

{- | A token that starts a path: after a delimiter or a short flag such as
@-I@, up to white space or a closing quote or bracket, without a sentence's
final punctuation. A path with a space stops at the space.
-}
pathMatching :: (String -> Bool) -> Matcher
pathMatching holds cursor
    | startsToken, holds token = Just (length token)
    | otherwise = Nothing
  where
    startsToken = maybe True isTokenStart cursor.before || isFlag cursor.behind
    token =
        dropWhileEnd
            (`elem` (".,;:" :: String))
            (takeWhile (not . isTokenEnd) cursor.rest)
    -- Nearest first: letters, then the dash that starts a token.
    isFlag behind = case span isAsciiLetter behind of
        (_ : _, '-' : more) -> maybe True isTokenStart (listToMaybe more)
        _ -> False
    isTokenStart c = isSpace c || c `elem` ("([{<>\"'`=,:|]*" :: String)
    isTokenEnd c = isSpace c || c `elem` ("`'\")]}<>|[*" :: String)

{- | POSIX paths under a root of FHS 3.0, macOS or Nix, so a web route like
@/api/v1@ stays; a home path; a Windows drive or UNC path; a file URI.
-}
isAbsPath :: String -> Bool
isAbsPath = \case
    '/' : path -> case splitOn '/' path of
        root : more -> root `elem` roots && not (all null more)
        [] -> False
    '~' : '/' : path -> startsSegment path
    '\\' : '\\' : path -> case splitOn '\\' path of
        server : share : _ -> not (null server || null share)
        _ -> False
    drive : ':' : separator : path
        | isAsciiLetter drive && separator `elem` ("\\/" :: String) ->
            startsSegment path
    token -> sameFold "file:/" (take 6 token)
  where
    startsSegment = \case
        c : _ -> c `notElem` ("\\/" :: String)
        [] -> False

roots :: [String]
roots =
    words
        "bin boot dev etc home lib lib32 lib64 media mnt opt proc root run sbin srv\
        \ sys tmp usr var nix Users Volumes private Applications Library System"

-- | @~user@, or an absolute path through a directory named for the user.
isOwnedBy :: UserName -> String -> Bool
isOwnedBy (UserName name) = \case
    '~' : home -> isName (takeWhile (/= '/') home)
    '/' : path -> any isName (splitOn '/' path)
    _ -> False
  where
    isName segment = not (null segment) && sameFold (Text.unpack name) segment

-- user@host and email ------------------------------------------------------

{- | @local\@domain@, the domain dotted labels, and what follows the last
label.
-}
data At = At {local :: String, domain :: [String], after :: String}

{- | A local part starts at a letter or digit that starts a word, so the
Markdown or URL around an address stays: @\`a\@b.io\`@, @ssh:\/\/git\@host@.
-}
atMatching :: (At -> Bool) -> Matcher
atMatching holds cursor = case span isLocalChar cursor.rest of
    (local@(first : _), '@' : afterAt)
        | isWordChar first
        , not (maybe False isWordChar cursor.before)
        , Just (domain, n, after) <- labels afterAt
        , holds At {local, domain, after} ->
            Just (length local + 1 + n)
    _ -> Nothing
  where
    labels s = case span isLabelChar s of
        ([], _) -> Nothing
        (label, '.' : more)
            | Just (others, n, after) <- labels more ->
                Just (label : others, length label + 1 + n, after)
        (label, after) -> Just ([label], length label, after)
    isWordChar c = isAlphaNum c || isMark c

{- | WHATWG's local part: ASCII atext and full stops, with letters and
digits Unicode, as in an internationalized address. Combining marks count,
so a decomposed (NFD) letter stays in it.
-}
isLocalChar :: Char -> Bool
isLocalChar c = isAlphaNum c || isMark c || c `elem` ("!#$%&'*+/=?^_`{|}~-." :: String)

isLabelChar :: Char -> Bool
isLabelChar c = isAlphaNum c || isMark c || c == '-'

-- | The local user at any host, or anyone at the local host.
isUserHost :: UserName -> HostName -> At -> Bool
isUserHost (UserName name) host at =
    sameFold (Text.unpack name) at.local
        || any ((`elem` hostWords host) . Text.pack . map foldCase) (take 1 at.domain)

{- | A dotted domain whose last label is not all digits (RFC 3696 2), so
@pkg\@1.2.3@ stays. RFC 2606's reserved names identify nobody, nor does
git's shared SSH user in a remote URL: @git\@host:owner/name@ or
@ssh:\/\/git\@host\/owner/name@.
-}
isEmail :: At -> Bool
isEmail at = case reverse (map (map foldCase) at.domain) of
    tld : second : _ ->
        not (all isDigit tld)
            && tld `notElem` ["test", "example", "invalid", "localhost"]
            && not (second == "example" && tld `elem` ["com", "net", "org"])
            && not (map foldCase at.local == "git" && take 1 at.after `elem` [":", "/"])
    _ -> False

-- Addresses ---------------------------------------------------------------

{- | A maximal run of address characters between non-word neighbours, so
@v1.2.3.4@ and @std::io@ stay. A trailing full stop ends a sentence; a
trailing colon may too. An IPv4 address takes its port. After a colon only
an IPv4 address starts, as in @host:10.0.0.1@: the tail of an IPv6
address, such as @db8::1@ in a documentation one, is one too.
-}
ip :: Matcher
ip cursor = case cursor.before of
    Just c | isNeighbour c -> Nothing
    Just ':' -> addressBy isIPv4WithPort
    _ -> addressBy isAddress
  where
    addressBy valid = case span isAddressChar cursor.rest of
        (_, c : _) | isNeighbour c -> Nothing
        (run, _) -> case find valid (candidates (dropWhileEnd (== '.') run)) of
            Just address | not (isExempt address) -> Just (length address)
            _ -> Nothing
    isNeighbour c = isAlphaNum c || c `elem` ("_." :: String)
    isAddressChar c = isHexDigit c || c `elem` (".:" :: String)
    candidates run = case reverse run of
        ':' : shorter -> [run, reverse shorter]
        _ -> [run]
    -- A bare @::@ is valid IPv6 but is Haskell's type annotation in prose.
    isAddress a = (isIPv6address a && any isHexDigit a) || isIPv4WithPort a
    isIPv4WithPort a = case break (== ':') a of
        (address, ':' : port) -> isIPv4address address && isPort port
        (address, _) -> isIPv4address address
    isPort port = not (null port) && length port <= 5 && all isDigit port

{- | Documentation ranges (RFC 5737, RFC 6676; RFC 3849 as updated by
RFC 9637) and loopback identify no machine.
-}
isExempt :: String -> Bool
isExempt address = case traverse readMaybe (splitOn '.' (takeWhile (/= ':') address)) of
    Just [a, b, c, _] -> a == 127 || [a, b, c] `elem` documentationV4
    _ -> maybe False exemptV6 (v6Groups (Text.pack address))
  where
    documentationV4 = [[192, 0, 2], [198, 51, 100], [203, 0, 113], [233, 252, 0 :: Int]]
    exemptV6 = \case
        0x2001 : 0x0db8 : _ -> True
        0x3fff : second : _ -> second < 0x1000
        [0, 0, 0, 0, 0, 0, 0, 1] -> True
        _ -> False

-- | The eight 16-bit groups of a valid IPv6 address.
v6Groups :: Text -> Maybe [Int]
v6Groups address = case Text.breakOn "::" address of
    (whole, "") -> groups whole
    (front, back) -> do
        heads <- groups front
        tails <- groups (Text.drop 2 back)
        pure (heads <> replicate (8 - length heads - length tails) 0 <> tails)
  where
    groups t
        | Text.null t = Just []
        | otherwise = concat <$> traverse group (splitOn ':' (Text.unpack t))
    group g = case traverse readMaybe (splitOn '.' g) of
        Just [a, b, c, d] -> Just [a * 256 + b, c * 256 + d]
        _ -> case readHex g of
            [(n, "")] -> Just [n]
            _ -> Nothing

-- Helpers -----------------------------------------------------------------

-- | Case-insensitive per character, so lengths never change.
sameFold :: String -> String -> Bool
sameFold a b = map foldCase a == map foldCase b

isPrefixFold :: String -> String -> Bool
isPrefixFold prefix s = sameFold prefix (take (length prefix) s)

isAsciiLetter :: Char -> Bool
isAsciiLetter c = isAsciiLower c || isAsciiUpper c

foldCase :: Char -> Char
foldCase = toLower . toUpper

splitOn :: Char -> String -> [String]
splitOn separator s = case break (== separator) s of
    (segment, _ : more) -> segment : splitOn separator more
    (segment, []) -> [segment]

maximumMaybe :: [Int] -> Maybe Int
maximumMaybe = \case
    [] -> Nothing
    ns -> Just (maximum ns)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
