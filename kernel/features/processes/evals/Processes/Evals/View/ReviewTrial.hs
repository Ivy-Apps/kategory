{- | What a trial of the review eval leaves in its folder: @review.json@, the
review's own report (@kernel/schema/review-report.v3.schema.json@), and
@trial.json@, what it used. A trial that left no folder is 'Lost'.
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
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Api (
    Finding (..),
    FindingId,
    PartFile (..),
    PartInline (..),
    PostPlan (..),
    bodyText,
    decodePostPlan,
    parseFindingId,
    parseInline,
    parseSeverity,
    partFileLevel,
    partInline,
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
import Shared.Stored.StepArtifact (nonBlankText)

-- | The trial by its @review.json@, which is empty when no review began. Or why the file is no report.
readReview :: ByteString -> Either Text ReviewTrial
readReview bytes
    | Char8.all isSpace bytes = Right (Unfinished NoReviewBegan)
    | otherwise = do
        plan <- first Text.pack (decodePostPlan bytes)
        readObject "review" (reviewOf plan) bytes

readTrialUse :: ByteString -> Either Text TrialUse
readTrialUse = readObject "trial" $ \obj -> do
    tokens <- tokensOf (Object obj)
    when (cacheOverInput tokens) . fail . Text.unpack . badRunText $ CacheOverInput
    TrialUse tokens <$> obj .: "cost" <*> obj .: "wentLooking"

unfinishedText :: UnfinishedReason -> Text
unfinishedText = \case
    NoReviewBegan -> "no review began"
    FellShort shortfalls -> Text.intercalate ", " (map shortfallText (toList shortfalls))
  where
    shortfallText shortfall =
        Text.replace "_" " " shortfall.kind
            <> foldMap (\reviewer -> " (" <> reviewer <> ")") shortfall.reviewer

-- | Only the verdict tells an unfinished review: it may hold findings too.
reviewOf :: PostPlan -> Object -> Parser ReviewTrial
reviewOf plan obj =
    obj .: "verdict" >>= \case
        "incomplete" ->
            Unfinished . FellShort <$> (obj .: "shortfalls" >>= traverse shortfallOf)
        verdict
            | verdict `elem` judged -> do
                whys <- whysOf plan
                Finished . catMaybes <$> (obj .: "findings" >>= traverse (findingOf whys))
            | otherwise -> fail ("unknown verdict " <> Text.unpack verdict)
  where
    judged = ["mergeable", "changes_needed", "dont_merge"]

shortfallOf :: Object -> Parser ReviewShortfall
shortfallOf obj = ReviewShortfall <$> obj .: "kind" <*> obj .:? "reviewer"

-- | The why of each finding with a comment of its own.
whysOf :: PostPlan -> Parser (Map FindingId Text)
whysOf plan = Map.fromList <$> traverse whyOf (foldMap bodiesOf plan.parts)
  where
    bodiesOf part =
        map (bodyText . (.body)) (partInline part)
            <> map (bodyText . (.body)) (partFileLevel part)
    whyOf body = case parseInline body of
        Just (finding, _) -> pure (finding.id, nonBlankText finding.why)
        Nothing -> fail "a comment does not read back as a finding"

-- | None for a finding the lead dropped, which alone has a suppression.
findingOf :: Map FindingId Text -> Object -> Parser (Maybe ReviewFinding)
findingOf whys obj =
    obj .: "suppressions" >>= \case
        _ : _ -> pure Nothing
        ([] :: [Object]) -> do
            properties <- obj .: "properties"
            fid <- properties .: "findingId" >>= named "finding id" parseFindingId
            title <- obj .: "message" >>= (.: "text")
            location :| _ <- obj .: "locations"
            path <-
                location .: "physicalLocation"
                    >>= (.: "artifactLocation")
                    >>= (.: "uri")
                    >>= named "path" parsePath
            severity <- known parseSeverity <$> properties .: "severity"
            placement <- known (parseByName placementText) <$> properties .: "placement"
            pure . Just $
                ReviewFinding {path, title, why = Map.lookup fid whys, severity, placement}
  where
    known parse word = maybe (Left (UnknownReportWord word)) Right (parse word)
