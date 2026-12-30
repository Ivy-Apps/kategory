{- | A host as data, and the one way to ask any of them: a line of JSON each way
over its socket, in the shape of JSON-RPC 2.0, one request per connection.
-}
module Processes.Relay.View.Host (
    Host (..),
    Request (..),
    requestLine,
    readReply,
) where

import Data.Aeson (Object, Value (..), decodeStrict, encode, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Text (Text)
import Processes.Relay.Data.Derived.Answer (
    Answer (..),
    Cause (..),
    ErrorCode,
    Oddity (..),
    Reply (..),
    Report (..),
 )
import Processes.Relay.Data.Derived.Host (PaneId, Tab, Variables, WorkspaceId)
import Processes.Relay.Data.Derived.Process (Pid)

data Host = Host
    { variables :: Variables
    , envelope :: Object
    -- ^ What each request holds beside its id, method and params.
    , errorCode :: Value -> Maybe ErrorCode
    -- ^ Reads an error's @code@. Nothing: the host has no code of that type.
    , rootPid :: PaneId -> Request Pid
    -- ^ The first process of a pane.
    , workspace :: PaneId -> Request WorkspaceId
    -- ^ Where the pane is now: the user may have moved it.
    , openTab :: Tab -> Request ()
    }

data Request a = Request
    { method :: Text
    , params :: Value
    , result :: Value -> Parser a
    }

{- | The bytes to send. The id is the method: a connection carries one request,
so it only has to tell our answer from one to no request.
-}
requestLine :: Host -> Request a -> ByteString
requestLine host request = Lazy.toStrict (encode (host.envelope <> own)) <> "\n"
  where
    own =
        KeyMap.fromList
            [ "id" .= request.method
            , "method" .= request.method
            , "params" .= request.params
            ]

{- | Clear and Refused take our id and exactly one of a result and an error. All
else is Unclear. A key we do not know is ignored.
-}
readReply :: Host -> Request a -> Reply -> Answer a
readReply host request = \case
    NobodyListens -> Gone
    NoReply silence -> unclear (Silent silence)
    Line line ->
        either (unclear . Odd (ByteString.length line)) id (readLine host request line)
  where
    unclear cause = Unclear Report {method = request.method, cause}

readLine :: Host -> Request a -> ByteString -> Either Oddity (Answer a)
readLine host request line = case decodeStrict line of
    Nothing -> Left NotJson
    Just (Object fields) ->
        case (KeyMap.lookup "result" fields, KeyMap.lookup "error" fields) of
            (Just value, Nothing)
                | isOurs fields ->
                    maybe (Left UnreadableResult) (Right . Clear) (parseMaybe request.result value)
                | otherwise -> Left ResultWithOtherId
            (Nothing, Just failure)
                | isOurs fields ->
                    maybe (Left ErrorWithoutCode) (Right . Refused) (codeIn failure)
                | otherwise -> Left (ErrorWithOtherId (codeIn failure))
            (Just _, Just failure) -> Left (ResultAndError (codeIn failure))
            (Nothing, Nothing) -> Left NoResultNoError
    Just _ -> Left NotAnObject
  where
    isOurs fields = KeyMap.lookup "id" fields == Just (String request.method)
    codeIn = \case
        Object failure -> host.errorCode =<< KeyMap.lookup "code" failure
        _ -> Nothing
