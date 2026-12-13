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
    RepoName (..),
    parseRepoName,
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
            [name | Just (name, _, _) <- [repoAt before s]]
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
at its input position.
-}
data Piece
    = Kept Position Char
    | Opaque Text
    | Redacted Position Class

data Position = Position {offset :: Int, line :: Line, column :: Column}

pieces :: RepoName -> Text -> [Piece]
pieces target = go Nothing (Position 0 (Line 1) (Column 1)) . Text.unpack
  where
    go _ _ [] = []
    go before at s@(c : more) = case opaqueAt before s of
        -- Neither a placeholder nor a repository name holds an LF.
        Just n -> Opaque (Text.pack (take n s)) : go (Just ']') (along n at) (drop n s)
        Nothing -> Kept at c : go (Just c) (next c at) more
    opaqueAt before s =
        listToMaybe $
            [length held | held <- placeholders, held `isPrefixOf` s]
                <> [ n
                   | not (maybe False isOwnerChar before)
                   , Just (name, n, _) <- [ownerName s]
                   , name == foldRepo target
                   ]
    placeholders = map (Text.unpack . placeholder) [minBound ..]
    along n (Position o l (Column col)) = Position (o + n) l (Column (col + n))
    next = \case
        '\n' -> \(Position o (Line l) _) -> Position (o + 1) (Line (l + 1)) (Column 1)
        _ -> along 1

pieceText :: Piece -> Text
pieceText = \case
    Kept _ c -> Text.singleton c
    Opaque held -> held
    Redacted _ cls -> placeholder cls

placeholder :: Class -> Text
placeholder cls = "[redacted:" <> classId cls <> "]"

{- | What a matcher sees at a position: the character before, or Nothing at
the start, and the kept characters up to the next placeholder. @cutShort@
says that placeholder is a redaction of an earlier pass: what it hides
followed @rest@ when that pass looked here.
-}
data Cursor = Cursor
    { offset :: Int
    , before :: Maybe Char
    , rest :: String
    , cutShort :: Bool
    }

-- | The length of the longest match starting at the cursor, at least 1.
type Matcher = Cursor -> Maybe Int

-- | One pass; Nothing when it redacts nothing.
scan :: (Cursor -> Maybe (Class, Int)) -> [Piece] -> Maybe [Piece]
scan match input = case go Nothing input of
    (_, False) -> Nothing
    (out, True) -> Just out
  where
    go _ [] = ([], False)
    go before ps@(Kept at c : more) =
        case match (cursorAt at.offset before ps) of
            Just (cls, n) -> (Redacted at cls : fst (go (Just ']') (drop n ps)), True)
            Nothing -> prepend (Kept at c) (go (Just c) more)
    go _ (piece : more) = prepend piece (go (Just ']') more)
    prepend piece (out, changed) = (piece : out, changed)
    -- Lazy: a matcher reads a short prefix of the run, and the end only
    -- when it reaches it.
    cursorAt offset before ps =
        let (rest, after) = keptRun ps
         in Cursor
                { offset
                , before
                , rest
                , cutShort = case after of
                    Redacted {} : _ -> True
                    _ -> False
                }
    keptRun = \case
        Kept _ c : more -> let (cs, after) = keptRun more in (c : cs, after)
        after -> ([], after)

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

{- | A repository gh called private or internal. A name gh was not asked
about is a shell bug, so it throws: 'repoCandidates' lists every name a
scan reaches. Hence no repository starts inside a secret, and none runs on
into a redaction of an earlier pass: that pass saw its whole name.
-}
privateRepo :: [Span] -> Map RepoName Visibility -> Matcher
privateRepo secrets visibility cursor
    | any (inside cursor.offset) secrets = Nothing
    | otherwise = do
        (name, n, after) <- repoAt cursor.before cursor.rest
        guard (not (null after && cursor.cutShort))
        case Map.lookup name visibility of
            Just Private -> Just n
            Just Internal -> Just n
            Just Public -> Nothing
            Just NotFound -> Nothing
            Nothing -> error ("no gh answer for " <> show name)

-- Repositories ---------------------------------------------------------------

{- | A repository named at the cursor, and the length to the end of its name:
a GitHub URL (web, raw, API, SSH) with what follows it, or a bare
@owner/name@ that is a whole token of two segments, perhaps with an issue
@#12@ or a ref @\@v4@ behind it. A path @docs/adr/x@ is no repository.
Also what follows the name's characters, as 'ownerName' gives it.
-}
repoAt :: Maybe Char -> String -> Maybe (RepoName, Int, String)
repoAt before s
    | maybe False isInToken before = Nothing
    | otherwise = listToMaybe (mapMaybe url urlPrefixes) <|> bare
  where
    isInToken c = isAlphaNum c || c `elem` ("-_./\\@~" :: String)
    url prefix = do
        guard (sameFold prefix (take (length prefix) s))
        (name, n, after) <- ownerName (drop (length prefix) s)
        pure (name, length prefix + n, after)
    bare = case ownerName s of
        Just found@(_, _, after) | take 1 after /= "/" -> Just found
        _ -> Nothing

-- | What comes before @owner/name@ in a URL GitHub serves the repository at.
urlPrefixes :: [String]
urlPrefixes =
    ["ssh://git@github.com/", "git@github.com:"]
        <> [ scheme <> host
           | scheme <- ["https://", "http://", ""]
           , host <-
                [ "raw.githubusercontent.com/"
                , "api.github.com/repos/"
                , "www.github.com/"
                , "github.com/"
                ]
           ]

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

foldRepo :: RepoName -> RepoName
foldRepo (RepoName name) = RepoName (Text.map foldCase name)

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

{- | A token that starts a path: after a delimiter, up to white space or a
closing quote or bracket, without a sentence's final punctuation. A path
with a space stops at the space.
-}
pathMatching :: (String -> Bool) -> Matcher
pathMatching holds cursor
    | maybe True isTokenStart cursor.before, holds token = Just (length token)
    | otherwise = Nothing
  where
    token =
        dropWhileEnd
            (`elem` (".,;:" :: String))
            (takeWhile (not . isTokenEnd) cursor.rest)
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
    isAsciiLetter c = isAsciiLower c || isAsciiUpper c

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

-- | @local\@domain@, the domain dotted labels.
data At = At {local :: String, domain :: [String]}

atMatching :: (At -> Bool) -> Matcher
atMatching holds cursor = case span isLocalChar cursor.rest of
    (local@(_ : _), '@' : after)
        | not (maybe False isLocalChar cursor.before)
        , Just (domain, n) <- labels after
        , holds At {local, domain} ->
            Just (length local + 1 + n)
    _ -> Nothing
  where
    labels s = case span isLabelChar s of
        ([], _) -> Nothing
        (label, '.' : more)
            | Just (others, n) <- labels more -> Just (label : others, length label + 1 + n)
        (label, _) -> Just ([label], length label)

{- | WHATWG's local part narrowed to what an address in prose holds: atext
also allows backticks, quotes and slashes, which would swallow Markdown.
Letters are Unicode, as in an internationalized address.
-}
isLocalChar :: Char -> Bool
isLocalChar c = isAlphaNum c || c `elem` ("._%+-" :: String)

isLabelChar :: Char -> Bool
isLabelChar c = isAlphaNum c || c == '-'

-- | The local user at any host, or anyone at the local host.
isUserHost :: UserName -> HostName -> At -> Bool
isUserHost (UserName name) host at =
    sameFold (Text.unpack name) at.local
        || any ((`elem` hostWords host) . Text.pack . map foldCase) (take 1 at.domain)

{- | A dotted domain whose last label is not all digits (RFC 3696 2), so
@pkg\@1.2.3@ stays. RFC 2606's reserved names and git's shared SSH user
identify nobody.
-}
isEmail :: At -> Bool
isEmail at = case reverse (map (map foldCase) at.domain) of
    tld : second : _ ->
        not (all isDigit tld)
            && tld `notElem` ["test", "example", "invalid", "localhost"]
            && not (second == "example" && tld `elem` ["com", "net", "org"])
            && map foldCase at.local /= "git"
    _ -> False

-- Addresses ---------------------------------------------------------------

{- | A maximal run of address characters between non-word neighbours, so
@v1.2.3.4@ and @std::io@ stay. A trailing full stop ends a sentence; a
trailing colon may too. An IPv4 address takes its port.
-}
ip :: Matcher
ip cursor
    | maybe False isNeighbour cursor.before = Nothing
    | otherwise = case span isAddressChar cursor.rest of
        (_, c : _) | isNeighbour c -> Nothing
        (run, _) -> case find isAddress (candidates (dropWhileEnd (== '.') run)) of
            Just address | not (isExempt address) -> Just (length address)
            _ -> Nothing
  where
    isNeighbour c = isAlphaNum c || c `elem` ("_.:" :: String)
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
