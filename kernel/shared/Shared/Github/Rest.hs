{- | A GitHub REST call and what it got, as plain values: "Shared.Effects.Github" runs
the call, and pure code names its path and reads its result, as
"Shared.Github.Answer" does, without naming an effect.
-}
module Shared.Github.Rest (
    ApiPath (..),
    inRepo,
    RestResult (..),
    RestResponse (..),
    ListResult (..),
    Headers,
    headers,
    header,
) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Shared.Stored.HttpStatus (HttpStatus)
import Shared.Stored.StepArtifact (Repo, repoText)

{- | A REST endpoint's path, as @gh api@ takes it: @repos/{owner}/{repo}/...@,
with no query string.
-}
newtype ApiPath = ApiPath Text
    deriving stock (Eq, Show)

-- | The path of this endpoint of a repository, such as @pulls@.
inRepo :: Repo -> Text -> ApiPath
inRepo repo endpoint = ApiPath ("repos/" <> repoText repo <> "/" <> endpoint)

{- | What a REST call got: an HTTP response, any status, none in time, or
none at all with gh's error. A POST that got no response may still have
landed.
-}
data RestResult = Responded RestResponse | RestTimeout | RestFailed Text
    deriving stock (Eq, Show)

{- | What a paginated list got: every page, slurped into one JSON array of
pages, none in time, or gh's error when it failed. gh prints no status or
headers for it, so a failed list says only gh's words.
-}
data ListResult = Listed ByteString | ListTimeout | ListFailed Text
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
