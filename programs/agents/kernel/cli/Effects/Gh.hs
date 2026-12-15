{- | GitHub, read with @gh@ in the directory 'Effects.FileSystem.inDirectory'
scopes, under a timeout. The run's PR: the branch's, or the one a URL names; the effect
hands back what @gh@ did, unread, and
'State.Protocol.Advice.pullRequestOf' reads it. And a GraphQL query's
reply, which a review cannot do without: a failure throws 'GhOutage', a
partial reply comes back. And GitHub's REST API, a POST or a paginated
list: the HTTP response comes back whatever its status, a timeout is a
result too.
-}
module Effects.Gh (
    Gh (..),
    GhOutage (..),
    ApiPath (..),
    RestResult (..),
    RestResponse (..),
    Headers,
    headers,
    header,
    prView,
    graphql,
    restPost,
    restList,
    parseIncluded,
    runGhIO,
    runGhWith,
) where

import Control.Exception (Exception)
import Data.Aeson (Value (Object), eitherDecodeStrictText)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Text (encodeToLazyText)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy qualified as LazyText
import Effectful (
    Dispatch (Dynamic),
    DispatchOf,
    Eff,
    Effect,
    IOE,
    liftIO,
    (:>),
 )
import Effectful.Dispatch.Dynamic (interpret, send)
import Effectful.Exception (throwIO)
import Effects.FileSystem (RoFileSystem, procHere)
import State.Protocol.Advice (PrRef (..), PrView (..), prViewFields)
import State.Review.Gather (GraphQl (..), Variable (..))
import State.Run.Observation (HttpStatus, httpOk, parseHttpStatus)
import State.Step.Artifact (urlText)
import System.Exit (ExitCode (..))
import System.Process (readCreateProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)

data Gh :: Effect where
    PrView :: PrRef -> Gh m PrView
    GraphQlQuery :: GraphQl -> Gh m Value
    RestPost :: ApiPath -> Value -> Gh m RestResult
    RestList :: ApiPath -> Gh m RestResult

type instance DispatchOf Gh = Dynamic

{- | Why GitHub gave no answer: gh's stderr, a timeout, or a reply that is
no JSON (GraphQL); gh's stderr with no HTTP response (REST).
-}
newtype GhOutage = GhOutage Text
    deriving stock (Show)

instance Exception GhOutage

{- | A REST endpoint's path, as @gh api@ takes it: @repos/{owner}/{repo}/...@,
with no query string.
-}
newtype ApiPath = ApiPath Text
    deriving stock (Eq, Show)

{- | What a REST call got: an HTTP response, any status, or none in time. A
POST that timed out may still have landed.
-}
data RestResult = Responded RestResponse | RestTimeout
    deriving stock (Eq, Show)

data RestResponse = RestResponse
    { status :: HttpStatus
    , headers :: Headers
    , body :: ByteString
    }
    deriving stock (Eq, Show)

{- | A response's header fields, looked up by a case-insensitive name (RFC
9110 s5.1). A repeated field is one value, joined in order by ", " (s5.3).
-}
newtype Headers = Headers (Map Text Text)
    deriving stock (Eq, Show)

-- | These fields, in the order they came.
headers :: [(Text, Text)] -> Headers
headers =
    Headers
        . Map.fromListWith (\later earlier -> earlier <> ", " <> later)
        . map (first Text.toLower)

-- | The field of this name, in any case.
header :: Text -> Headers -> Maybe Text
header name (Headers fields) = Map.lookup (Text.toLower name) fields

-- | What @gh pr view@ did for this PR.
prView :: (Gh :> es) => PrRef -> Eff es PrView
prView = send . PrView

{- | The reply of @gh api graphql@, or 'GhOutage' thrown. A partial reply,
@data@ beside @errors@, is a reply: its parser decides which errors it
can do without.
-}
graphql :: (Gh :> es) => GraphQl -> Eff es Value
graphql = send . GraphQlQuery

{- | POST this JSON to the path: the response whatever its status, or
'RestTimeout'. 'GhOutage' when gh got no HTTP response at all.
-}
restPost :: (Gh :> es) => ApiPath -> Value -> Eff es RestResult
restPost path = send . RestPost path

{- | Every page of the list at the path, slurped into one JSON array of
pages, or 'RestTimeout'. A failed list throws 'GhOutage': a rerun resumes.
-}
restList :: (Gh :> es) => ApiPath -> Eff es RestResult
restList = send . RestList

-- | The @gh@ on PATH.
runGhIO :: (IOE :> es, RoFileSystem :> es) => Eff (Gh : es) a -> Eff es a
runGhIO = runGhWith "gh"

{- | The @gh@ at this path: absolute, or a bare name PATH finds. A relative
path with a directory in it is not one: with a child's own directory, where
it is looked up depends on the platform.
-}
runGhWith ::
    (IOE :> es, RoFileSystem :> es) => FilePath -> Eff (Gh : es) a -> Eff es a
runGhWith gh = interpret $ \_ -> \case
    PrView ref ->
        timed gh seconds "" (prViewArgs ref) >>= \case
            Nothing -> pure (PrViewTimedOut seconds)
            Just (ExitSuccess, out, _) -> pure (PrViewPrinted (Text.pack out))
            Just (ExitFailure _, _, err) -> pure (PrViewFailed (Text.pack err))
    RestPost path payload ->
        -- The body goes on stdin only: argv is visible to every process.
        timed
            gh
            restSeconds
            (LazyText.unpack (encodeToLazyText payload))
            (postArgs path)
            >>= \case
                Nothing -> pure RestTimeout
                -- gh exits 1 on an HTTP error status: still a response.
                Just (_, out, err) -> case parseIncluded (Text.pack out) of
                    Just response -> pure (Responded response)
                    Nothing -> throwIO (GhOutage (restWhy path err))
    RestList path ->
        timed gh restSeconds "" (listArgs path) >>= \case
            Nothing -> pure RestTimeout
            -- --slurp cannot take -i: exit 0 says every page answered, and a list answers 200.
            Just (ExitSuccess, out, _) ->
                pure (Responded (RestResponse httpOk (headers []) (encodeUtf8 (Text.pack out))))
            Just (ExitFailure _, _, err) -> throwIO (GhOutage (restWhy path err))
    GraphQlQuery query ->
        timed gh seconds "" (graphqlArgs query) >>= \case
            Nothing ->
                throwIO
                    (GhOutage ("gh api graphql: no reply in " <> Text.pack (show seconds) <> " s"))
            Just (ExitSuccess, out, _) ->
                either
                    ( throwIO
                        . GhOutage
                        . ("gh api graphql: a reply that is no JSON: " <>)
                        . Text.pack
                    )
                    pure
                    (eitherDecodeStrictText (Text.pack out))
            Just (ExitFailure _, out, err) -> case partialReply out of
                Just reply -> pure reply
                Nothing -> throwIO (GhOutage ("gh api graphql: " <> Text.pack err))

{- | Exit code, stdout and stderr of @gh@ on these arguments and this
stdin, or Nothing past the timeout in seconds.
-}
timed ::
    (IOE :> es, RoFileSystem :> es) =>
    FilePath ->
    Int ->
    String ->
    [String] ->
    Eff es (Maybe (ExitCode, String, String))
timed gh limit input args =
    procHere gh args
        >>= liftIO . timeout (limit * 1000000) . (`readCreateProcessWithExitCode` input)

{- | The response @gh api -i@ printed: the status line, the header fields,
a blank line, the body. gh ends the status line with LF and each field with
CRLF; either is read. 'Nothing' for anything else, as gh's output when no
response came.
-}
parseIncluded :: Text -> Maybe RestResponse
parseIncluded out = do
    let (statusLine, rest) = line out
    code <- statusCodeOf statusLine
    (fields, payload) <- fieldsThenBody rest
    pure (RestResponse code (headers fields) (encodeUtf8 payload))

-- | The status code of a status line, @HTTP/2.0 201 Created@ (RFC 9112 s4).
statusCodeOf :: Text -> Maybe HttpStatus
statusCodeOf statusLine = case Text.words statusLine of
    version : code : _
        | "HTTP/" `Text.isPrefixOf` version
        , Text.length code == 3
        , Text.all isDigit code ->
            readMaybe (Text.unpack code) >>= parseHttpStatus
    _ -> Nothing

-- | The fields up to the blank line, and the body after it; 'Nothing' with no blank line.
fieldsThenBody :: Text -> Maybe ([(Text, Text)], Text)
fieldsThenBody text
    | Text.null text = Nothing
    | otherwise = case line text of
        ("", payload) -> Just ([], payload)
        (field, rest) -> do
            named <- fieldOf field
            first (named :) <$> fieldsThenBody rest

-- | A field line's name and value, the value without its surrounding whitespace.
fieldOf :: Text -> Maybe (Text, Text)
fieldOf field = case Text.breakOn ":" field of
    (name, value)
        | not (Text.null name)
        , Just rest <- Text.stripPrefix ":" value ->
            Just (name, Text.strip rest)
    _ -> Nothing

{- | The first line, without its CRLF or LF, and the text after it. Text
with no line break is one line, followed by nothing.
-}
line :: Text -> (Text, Text)
line text =
    let (start, rest) = Text.breakOn "\n" text
     in (Text.dropWhileEnd (== '\r') start, Text.drop 1 rest)

postArgs :: ApiPath -> [String]
postArgs (ApiPath path) =
    [ "api"
    , "-i"
    , "--method"
    , "POST"
    , "-H"
    , apiVersion
    , Text.unpack path
    , "--input"
    , "-"
    ]

-- | Every page, 100 a page, the most GitHub serves.
listArgs :: ApiPath -> [String]
listArgs (ApiPath path) =
    [ "api"
    , "--paginate"
    , "--slurp"
    , "-H"
    , apiVersion
    , Text.unpack path <> "?per_page=100"
    ]

-- | The REST API version every call pins: the one the poster's probes ran on.
apiVersion :: String
apiVersion = "X-GitHub-Api-Version: 2022-11-28"

restWhy :: ApiPath -> String -> Text
restWhy (ApiPath path) err = "gh api " <> path <> ": " <> Text.pack err

{- | A partial result, which gh exits 1 on: a reply whose @data@ is a
non-null object (GraphQL spec, September 2026, 7.1.3 and 7.1.5). A request
error has no @data@ and a failed execution has it null: neither is one.
-}
partialReply :: String -> Maybe Value
partialReply out = case eitherDecodeStrictText (Text.pack out) of
    Right reply@(Object o) | Just (Object _) <- KeyMap.lookup "data" o -> Just reply
    _ -> Nothing

prViewArgs :: PrRef -> [String]
prViewArgs ref = ["pr", "view"] <> which <> ["--json", Text.unpack prViewFields]
  where
    which = case ref of
        BranchPr -> []
        PrAt url -> [Text.unpack (urlText url)]

-- | Each variable with the flag 'Variable' names for its type.
graphqlArgs :: GraphQl -> [String]
graphqlArgs query =
    ["api", "graphql", "-f", "query=" <> Text.unpack query.document]
        <> concatMap variable query.variables
  where
    variable (name, value) = case value of
        StringVariable text -> ["-f", Text.unpack (name <> "=" <> text)]
        IntVariable n -> ["-F", Text.unpack name <> "=" <> show n]

-- | How long a @gh@ call may take: @gh pr view@ then goes on without GitHub, a query throws.
seconds :: Int
seconds = 10

-- | How long a REST call may take: a review of 30 comments of 60 KB each is slow.
restSeconds :: Int
restSeconds = 60
