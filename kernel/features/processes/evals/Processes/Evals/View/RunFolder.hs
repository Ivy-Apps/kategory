{- | What the runner leaves beside the turns of a run, as JSON (RFC 8259): one
@meta.json@ a run, one @act.ids.json@ a trial.
-}
module Processes.Evals.View.RunFolder (
    readMeta,
    readReviewMeta,
    readIds,
    Ids (..),
    uncountedText,
) where

import Data.Aeson (
    Value (Object),
    parseJSON,
    (.:),
 )
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Processes.Evals.Data.Derived.Case (Placeholder (..))
import Processes.Evals.Data.Derived.Outcome (Reason (..), Side (..))
import Processes.Evals.Data.Derived.Transcript (Session (..))
import Processes.Evals.Logic.Counted (Meta, Uncounted (..))
import Processes.Evals.Logic.ReviewRun (ReviewMeta (..))
import Processes.Evals.View.Baseline (
    BadRun (NoTrial),
    badRunText,
    metaOf,
    sessionOf,
 )
import Processes.Evals.View.JsonObject (readObject)
import Processes.Evals.View.Report (ranOnText, reasonText)
import Shared.Stored.Artifact (AbsPath, absPath)

readMeta :: ByteString -> Either Text Meta
readMeta = readObject "meta" metaOf

-- | The same note of a review eval, which also names the model and client, and the day as @2026-12-29@ (ISO 8601).
readReviewMeta :: ByteString -> Either Text ReviewMeta
readReviewMeta = readObject "meta" $ \obj ->
    ReviewMeta <$> metaOf obj <*> sessionOf obj <*> obj .: "date"

-- | What the seed of a trial's world says of it.
data Ids = Ids
    { cwd :: AbsPath
    -- ^ The directory the turn started in.
    , values :: Map Placeholder Text
    -- ^ What each placeholder in the case stands for in this trial.
    }
    deriving stock (Eq, Show)

readIds :: ByteString -> Either Text Ids
readIds = readObject "ids" $ \obj ->
    Ids
        <$> (obj .: "cwd" >>= maybe (fail "cwd is no absolute path") pure . absPath)
        <*> ( fmap (Map.mapKeys Placeholder) . parseJSON . Object . KeyMap.delete "cwd" $
                obj
            )

uncountedText :: Uncounted -> Text
uncountedText = \case
    Untried case' -> badRunText (NoTrial case')
    AllBroke all' -> reasonText "the baseline" (TooManyErrors Now all' all')
    NoSession -> "no turn names its model and client"
    TwoSessions one other ->
        "its turns ran on both " <> sessionText one <> " and " <> sessionText other
  where
    sessionText session = ranOnText session.model session.client
