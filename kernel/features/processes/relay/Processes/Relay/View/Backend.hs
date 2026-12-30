-- | The backend's data file (RFC 8259).
module Processes.Relay.View.Backend (readBackend, commandOf, nameOf) where

import Control.Monad ((>=>))
import Data.Aeson (Object, Value, decodeStrict, parseJSON, withObject, (.:))
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Numeric.Natural (Natural)
import Processes.Relay.Data.Derived.Backend (
    Backend (..),
    Command (..),
    FlagValue (..),
    Limits (..),
    When (..),
 )
import Processes.Relay.Data.Derived.Environment (Name, parseName)
import Processes.Relay.Logic.Limits (inTime)
import Shared.Stored.Codec (keyed, named, nonBlankAt, pathOf, unknownCase)
import Shared.Stored.StepArtifact (NonBlank)
import Shared.Stored.Words (positive)

{- | Nothing when it is no such file. The reason is not kept: the parser's words
quote what they read, and no such text may reach a log.
-}
readBackend :: ByteString -> Maybe Backend
readBackend = decodeStrict >=> parseMaybe backendOf

backendOf :: Value -> Parser Backend
backendOf = closed "backend" keys $ \obj ->
    Backend
        <$> (obj .: "command" >>= commandOf)
        <*> obj .: "login"
        <*> (obj .: "pidVariable" >>= nameOf)
        <*> (Set.fromList <$> (obj .: "drop" >>= traverse nameOf))
        <*> (obj .: "flags" >>= traverse flagOf >>= keyed "flag")
        <*> (obj .: "trust" >>= pathOf)
        <*> (obj .: "seconds" >>= limitsOf)
  where
    keys = ["command", "login", "pidVariable", "drop", "flags", "trust", "seconds"]

commandOf :: NonEmpty Text -> Parser Command
commandOf (program :| arguments) = (`Command` arguments) <$> pathOf program

flagOf :: Value -> Parser (NonBlank, FlagValue)
flagOf = closed "flag rule" ["when", "flag", "value"] $ \obj -> do
    when' <- obj .: "when" >>= whenOf
    value <- obj .: "value"
    source <- case (value :: Text, when') of
        ("session-name", _) -> pure (FromSessionName when')
        ("variable", AnyOf names) -> pure (FromVariable names)
        ("variable", Always) -> fail "a value from a variable names the variable"
        _ -> unknownCase "value" value
    flag <- nonBlankAt "flag" obj
    pure (flag, source)

-- | @"always"@, or the names of which one must be set.
whenOf :: Value -> Parser When
whenOf = \case
    "always" -> pure Always
    listed -> AnyOf <$> (parseJSON listed >>= traverse nameOf)

limitsOf :: Value -> Parser Limits
limitsOf = closed "seconds" ["open", "answer", "idle", "end", "poll"] $ \obj -> do
    limits <-
        Limits
            <$> secondsAt "open" obj
            <*> secondsAt "answer" obj
            <*> secondsAt "idle" obj
            <*> secondsAt "end" obj
            <*> secondsAt "poll" obj
    if inTime limits
        then pure limits
        else fail "the relay could be cut before it knows if a tab took over"

secondsAt :: Key -> Object -> Parser Natural
secondsAt key obj = obj .: key >>= maybe (fail "0 seconds") pure . positive

nameOf :: Text -> Parser Name
nameOf = named "variable name" parseName

{- | An object of these keys alone: another may be a typo, and the relay would
run without what it was meant to say.
-}
closed :: String -> [Key] -> (Object -> Parser a) -> Value -> Parser a
closed what known parser = withObject what $ \obj -> do
    traverse_
        (fail . ("unknown key: " <>) . Key.toString)
        (filter (`notElem` known) (KeyMap.keys obj))
    parser obj
