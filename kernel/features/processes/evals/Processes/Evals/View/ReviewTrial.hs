{- | What a trial of the review eval leaves in its folder: @review.json@, the
review's own report (@kernel/schema/review-report.v3.schema.json@), and
@trial.json@, its day and what it used. A trial that left no folder is 'Lost'.
-}
module Processes.Evals.View.ReviewTrial (readReview, readTrialUse, unfinishedText) where

import Control.Monad (when)
import Data.Aeson (Object, Value (Object), (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Api (
    decodePostPlan,
    parseReviewerId,
    parseSeverity,
    reviewerIdText,
 )
import Processes.Evals.Data.Derived.Review (
    ReviewFinding (..),
    ReviewShortfall (..),
    ReviewTrial (..),
    TrialUse (..),
    UnfinishedReason (..),
    UnknownReportWord (..),
    placementText,
 )
import Processes.Evals.Data.Derived.Run (cacheOverInput)
import Processes.Evals.View.Baseline (
    BadRun (CacheOverInput),
    badRunText,
    tokensOf,
 )
import Processes.Evals.View.JsonObject (readObject)
import Shared.Stored.Codec (named)
import Shared.Stored.FilePath (parsePath)
import Shared.Stored.Fuel (parseByName)

-- | The trial by its @review.json@, which is empty when no review began. Or why the file is no report.
readReview :: ByteString -> Either Text ReviewTrial
readReview bytes
    | Char8.all isSpace bytes = Right (Unfinished NoReviewBegan)
    | otherwise =
        -- The plan's own reader refuses a report of another version.
        first Text.pack (decodePostPlan bytes) *> readObject "review" reviewOf bytes

readTrialUse :: ByteString -> Either Text TrialUse
readTrialUse = readObject "trial" $ \obj -> do
    tokens <- tokensOf (Object obj)
    when (cacheOverInput tokens) . fail . Text.unpack . badRunText $ CacheOverInput
    day <- obj .: "day"
    cost <- obj .: "cost"
    lookedAt <- obj .: "lookedAt"
    pure TrialUse {day, tokens, cost, lookedAt}

unfinishedText :: UnfinishedReason -> Text
unfinishedText = \case
    NoReviewBegan -> "no review began"
    FellShort shortfalls _ -> Text.intercalate ", " (map shortfallText (toList shortfalls))
  where
    shortfallText shortfall =
        Text.replace "_" " " shortfall.kind
            <> foldMap (\reviewer -> " (" <> reviewerText reviewer <> ")") shortfall.reviewer
    reviewerText = either (\(UnknownReportWord word) -> word) reviewerIdText

-- | Only the verdict tells an unfinished review, as it may hold findings too.
reviewOf :: Object -> Parser ReviewTrial
reviewOf obj =
    obj .: "verdict" >>= \case
        "incomplete" ->
            fmap Unfinished $
                FellShort <$> (obj .: "shortfalls" >>= traverse shortfallOf) <*> kept
        verdict
            | verdict `elem` judged -> Finished <$> kept
            | otherwise -> fail ("unknown verdict " <> Text.unpack verdict)
  where
    kept = catMaybes <$> (obj .: "findings" >>= traverse findingOf)
    judged = ["mergeable", "changes_needed", "dont_merge"]

shortfallOf :: Object -> Parser ReviewShortfall
shortfallOf obj = do
    kind <- obj .: "kind"
    reviewer <- fmap (known parseReviewerId) <$> obj .:? "reviewer"
    pure ReviewShortfall {kind, reviewer}

{- | None for a finding the lead dropped, which alone has a suppression. Only an
older kernel's report leaves out a kept one's why. It is refused, as a bug named
in the why alone would count as missed.
-}
findingOf :: Object -> Parser (Maybe ReviewFinding)
findingOf obj =
    obj .: "suppressions" >>= \case
        _ : _ -> pure Nothing
        ([] :: [Object]) -> do
            properties <- obj .: "properties"
            title <- obj .: "message" >>= (.: "text")
            why <- properties .: "why"
            location :| _ <- obj .: "locations"
            path <-
                location .: "physicalLocation"
                    >>= (.: "artifactLocation")
                    >>= (.: "uri")
                    >>= named "path" parsePath
            severity <- known parseSeverity <$> properties .: "severity"
            placement <- known (parseByName placementText) <$> properties .: "placement"
            pure . Just $
                ReviewFinding {path, title, why, severity, placement}

known :: (Text -> Maybe a) -> Text -> Either UnknownReportWord a
known parse word = maybe (Left (UnknownReportWord word)) Right (parse word)
