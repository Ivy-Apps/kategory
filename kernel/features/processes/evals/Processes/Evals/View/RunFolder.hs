{- | What the runner leaves beside the turns of a run, as JSON (RFC 8259): one
@meta.json@ a run, one @act.ids.json@ a trial.
-}
module Processes.Evals.View.RunFolder (
    readMeta,
    readIds,
    Ids (..),
    uncountedText,
) where

import Data.Aeson (
    Object,
    Value (Object),
    eitherDecodeStrict,
    parseJSON,
    withObject,
    (.:),
 )
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (ModelId (..))
import Processes.Evals.Data.Derived.Outcome (Reason (..), Side (..))
import Processes.Evals.Data.Derived.Run (ClientVersion (..))
import Processes.Evals.Data.Derived.Transcript (Session (..))
import Processes.Evals.Logic.Counted (Meta, Uncounted (..))
import Processes.Evals.View.Baseline (BadRun (NoTrial), badRunText, metaOf)
import Processes.Evals.View.Report (reasonText)
import Shared.Stored.Artifact (AbsPath, absPath)

readMeta :: ByteString -> Either Text Meta
readMeta = readObject "meta" metaOf

-- | What the seed of a trial's world says of it.
data Ids = Ids
    { cwd :: AbsPath
    -- ^ The directory the turn started in.
    , values :: Map Text Text
    -- ^ What each @{name}@ in the case stands for in this trial.
    }
    deriving stock (Eq, Show)

readIds :: ByteString -> Either Text Ids
readIds = readObject "ids" $ \obj ->
    Ids
        <$> (obj .: "cwd" >>= maybe (fail "cwd is no absolute path") pure . absPath)
        <*> parseJSON (Object obj)

readObject :: String -> (Object -> Parser a) -> ByteString -> Either Text a
readObject name parser bytes =
    first Text.pack $
        eitherDecodeStrict bytes >>= parseEither (withObject name parser)

uncountedText :: Uncounted -> Text
uncountedText = \case
    Untried case' -> badRunText (NoTrial case')
    AllBroke all' -> reasonText "the baseline" (TooManyErrors Now all' all')
    NoSession -> "no turn names its model and client"
    TwoSessions one other ->
        "its turns ran on both " <> sessionText one <> " and " <> sessionText other
  where
    sessionText (Session (ModelId model) (ClientVersion client)) = model <> ", client " <> client
