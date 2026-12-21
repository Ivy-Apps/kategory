{- | The published ologs over HTTP: @/olog/@ lists them, @/olog/<slug>.svg@
draws one. Read only, so GET and HEAD alone.
-}
module Olog.Serve (
    Host (..),
    parseHost,
    defaultHost,
    hostText,
    Port (..),
    parsePort,
    defaultPort,
    serve,
    Target (..),
    Route (..),
    route,
    Reply (..),
    indexReply,
    svgReply,
    notFound,
    notAllowed,
    indexHtml,
) where

import Control.Exception (bracketOnError)
import Data.ByteString qualified as Strict
import Data.ByteString.Lazy qualified as Lazy
import Data.Char (isDigit)
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word16, Word8)
import Network.HTTP.Types (
    Method,
    ResponseHeaders,
    Status,
    hCacheControl,
    hContentType,
    methodGet,
    methodHead,
    status200,
    status404,
    status405,
 )
import Network.Socket (
    Family (AF_INET),
    PortNumber,
    SockAddr (SockAddrInet),
    Socket,
    SocketOption (ReuseAddr),
    SocketType (Stream),
    defaultProtocol,
    getSocketName,
    maxListenQueue,
    setSocketOption,
    socket,
    tupleToHostAddress,
 )
import Network.Socket qualified as Socket
import Network.Wai (Application, pathInfo, requestMethod, responseLBS)
import Network.Wai.Handler.Warp (defaultSettings, runSettingsSocket)
import Olog.Slug (Slug, parseSlug, slugText)
import Olog.Store (Store, published, readSvg)
import Text.Read (readMaybe)

{- | The IPv4 address to listen on, as its four octets. IPv4 only: the
loopback default and a tailnet address both are.
-}
newtype Host = Host (Word8, Word8, Word8, Word8)
    deriving stock (Eq, Show)

{- | A dotted quad in canonical decimal, as @127.0.0.1@: no leading zero,
which @inet_aton@ would read as octal, no sign or space.
-}
parseHost :: String -> Maybe Host
parseHost raw = case traverse octet (splitOn '.' raw) of
    Just [a, b, c, d] -> Just (Host (a, b, c, d))
    _ -> Nothing
  where
    octet part = case readMaybe @Integer part of
        Just n | all isDigit part, show n == part, n <= 255 -> Just (fromIntegral n)
        _ -> Nothing
    splitOn separator text = case break (== separator) text of
        (part, []) -> [part]
        (part, _ : rest) -> part : splitOn separator rest

{- | Loopback: no other machine reaches the ologs unless the host opens
them with @--host@, the address it trusts.
-}
defaultHost :: Host
defaultHost = Host (127, 0, 0, 1)

hostText :: Host -> String
hostText (Host (a, b, c, d)) = intercalate "." (map show [a, b, c, d])

-- | A TCP port, 0 for any free one.
newtype Port = Port Word16
    deriving stock (Eq, Show)

parsePort :: String -> Maybe Port
parsePort raw = case readMaybe @Integer raw of
    Just n | n >= 0, n <= 65535 -> Just (Port (fromIntegral n))
    _ -> Nothing

{- | The port the user's devices open ologs on, the one literal: a module
or a person starting @olog serve@ never picks it.
-}
defaultPort :: Port
defaultPort = Port 3098

{- | Serves on @host@ until killed. Calls @bound@ with the port it got once
listening.
-}
serve :: Store -> Host -> Port -> (PortNumber -> IO ()) -> IO ()
serve store host port bound = do
    sock <- listening host port
    bound =<< portOf sock
    runSettingsSocket defaultSettings sock (app store)
  where
    portOf sock =
        getSocketName sock >>= \case
            SockAddrInet number _ -> pure number
            other -> ioError (userError ("olog: bound to " <> show other))

listening :: Host -> Port -> IO Socket
listening (Host address) (Port port) =
    bracketOnError (socket AF_INET Stream defaultProtocol) Socket.close $ \sock -> do
        -- A restart may bind while the last one's connections linger.
        setSocketOption sock ReuseAddr 1
        Socket.bind
            sock
            (SockAddrInet (fromIntegral port) (tupleToHostAddress address))
        Socket.listen sock maxListenQueue
        pure sock

-- | Warp sends no body for HEAD, so both methods share one reply.
app :: Store -> Application
app store request respond = do
    Reply {status, headers, body} <- case route (requestMethod request) (pathInfo request) of
        Found Index -> indexReply <$> published store
        Found (Drawing slug) -> maybe notFound svgReply <$> readSvg store slug
        NotAllowed -> pure notAllowed
        NotFound -> pure notFound
    respond (responseLBS status headers body)

-- | What a known path shows.
data Target = Index | Drawing Slug
    deriving stock (Eq, Show)

data Route
    = Found Target
    | -- | A known path, a method other than GET or HEAD.
      NotAllowed
    | NotFound
    deriving stock (Eq, Show)

{- | A request's route from its method and its decoded path segments. A
segment is a slug or nothing, so @..@ or an encoded @/@ never reach the
store.
-}
route :: Method -> [Text] -> Route
route method segments = case target segments of
    Nothing -> NotFound
    Just found
        | method `elem` [methodGet, methodHead] -> Found found
        | otherwise -> NotAllowed
  where
    target = \case
        ["olog", ""] -> Just Index
        ["olog", file] -> Drawing <$> (parseSlug =<< Text.stripSuffix ".svg" file)
        _ -> Nothing

data Reply = Reply
    { status :: Status
    , headers :: ResponseHeaders
    , body :: Lazy.ByteString
    }
    deriving stock (Eq, Show)

indexReply :: [Slug] -> Reply
indexReply slugs =
    page "text/html; charset=utf-8" (Lazy.fromStrict (encodeUtf8 (indexHtml slugs)))

svgReply :: Strict.ByteString -> Reply
svgReply = page "image/svg+xml" . Lazy.fromStrict

notFound :: Reply
notFound = Reply {status = status404, headers = [], body = ""}

notAllowed :: Reply
notAllowed = Reply {status = status405, headers = [("Allow", "GET, HEAD")], body = ""}

{- | A 200 page. An SVG is a document that could hold a script: the CSP
lets it keep only its inline styles and embedded fonts, in a sandbox.
-}
page :: Strict.ByteString -> Lazy.ByteString -> Reply
page contentType body =
    Reply
        { status = status200
        , headers =
            [ (hContentType, contentType)
            ,
                ( "Content-Security-Policy"
                , "default-src 'none'; style-src 'unsafe-inline'; font-src data:; sandbox"
                )
            , ("X-Content-Type-Options", "nosniff")
            , (hCacheControl, "no-cache")
            ]
        , body
        }

{- | One link per slug, in the given order. A slug needs no escaping in
HTML or a URL (see 'Slug').
-}
indexHtml :: [Slug] -> Text
indexHtml slugs =
    Text.unlines $
        [ "<!DOCTYPE html>"
        , "<html><head><meta charset=\"utf-8\"><title>ologs</title></head>"
        , "<body><ul>"
        ]
            <> map link slugs
            <> ["</ul></body></html>"]
  where
    link slug =
        let name = slugText slug
         in "<li><a href=\"" <> name <> ".svg\">" <> name <> "</a></li>"
