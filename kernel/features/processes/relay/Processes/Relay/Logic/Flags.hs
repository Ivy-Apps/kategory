-- | Which flags the next agent starts with.
module Processes.Relay.Logic.Flags (flagArguments) where

import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (asum)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Processes.Relay.Data.Derived.Backend (FlagValue (..), When (..))
import Processes.Relay.Data.Derived.Environment (
    Name,
    RawEnvironment,
    nameBytes,
    utf8Text,
 )
import Shared.Stored.StepArtifact (NonBlank, nonBlankText)

{- | Each flag whose rule holds, once, followed by its value. It reads the old
agent's environment before any name is dropped, as a rule may name one that is.
-}
flagArguments :: Map NonBlank FlagValue -> NonBlank -> RawEnvironment -> [Text]
flagArguments rules sessionName environment =
    concat
        [ [nonBlankText flag, value]
        | (flag, source) <- Map.toList rules
        , Just value <- [valueOf source]
        ]
  where
    valueOf = \case
        FromVariable names -> asum (fmap (filled >=> utf8Text) names)
        FromSessionName when'
            | holds when' -> Just (nonBlankText sessionName)
            | otherwise -> Nothing
    holds = \case
        Always -> True
        AnyOf names -> any (isJust . filled) names

    filled :: Name -> Maybe ByteString
    filled name = case lookup (nameBytes name) environment of
        Just value | not (ByteString.null value) -> Just value
        _ -> Nothing
