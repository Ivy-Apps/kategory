{- | The clamp re-run over 37 findings the reviewer posted on this repo's own
PRs before the clamp existed. Each row's Exposure and Category were labelled
blind, from its title and location only (test/golden/rescore/findings.json).
The posted severity stands in for the verifier's: the caps are measured alone.
-}
module Facts.Review.Logic.RescoreSpec (spec) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Facts.Review.Data.Stored.Finding (
    Category (..),
    CategoryCase (..),
    Confidence,
    Severity (..),
    Stated (..),
    exposureOf,
    parseCategoryLabel,
    parseConfidence,
    parseLocation,
    parseSeverity,
 )
import Facts.Review.Logic.Clamp (clamp)
import Facts.Review.Logic.Log (locationCode)
import Facts.Review.Logic.TestCode (Code (..))
import Shared.Stored.FilePath (parsePath)
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = describe "clamp over 37 labelled historic findings" $ do
    rows <-
        runIO $
            either fail pure
                =<< Aeson.eitherDecodeFileStrict "test/golden/rescore/findings.json"
    it "posts them at these severities before and after the clamp" $
        (counts (map (.posted) rows), counts (map clamped rows))
            `shouldBe` ( [(Nit, 3), (Minor, 15), (Major, 15), (Blocker, 4)]
                       , [(Nit, 3), (Minor, 20), (Major, 10), (Blocker, 4)]
                       )
    it "keeps these rows Major or above" $
        [(row.pr, row.number, clamped row) | row <- rows, clamped row >= Major]
            `shouldBe` [ (1, 1, Blocker)
                       , (1, 7, Major)
                       , (51, 11, Major)
                       , (51, 12, Major)
                       , (67, 17, Major)
                       , (68, 18, Major)
                       , (68, 19, Major)
                       , (68, 20, Major)
                       , (68, 21, Major)
                       , (68, 22, Major)
                       , (74, 31, Blocker)
                       , (74, 32, Blocker)
                       , (74, 35, Blocker)
                       , (75, 36, Major)
                       ]

-- | One labelled finding: the facts the clamp reads.
data Row = Row
    { number :: Int
    , pr :: Int
    , posted :: Severity
    , stated :: Stated
    , category :: Category
    , code :: Code
    }

clamped :: Row -> Severity
clamped row = clamp row.posted row.stated row.category (row.code :| [])

counts :: [Severity] -> [(Severity, Int)]
counts severities =
    [ (severity, length (filter (== severity) severities))
    | severity <- [minBound .. maxBound]
    ]

instance FromJSON Row where
    parseJSON = withObject "rescore row" $ \o -> do
        number <- o .: "row"
        pr <- o .: "pr"
        posted <- o .: "severity" >>= parsed "severity" parseSeverity
        stated <- Stated <$> (o .: "exposure" >>= parsed "exposure" exposureOf)
        label <- o .: "category" >>= parsed "category" parseCategoryLabel
        confidence <-
            o .:? "confidence" >>= traverse (parsed "confidence" parseConfidence)
        rule <- o .:? "rule"
        category <- categoryOf label confidence rule
        -- A finding with no file path (row 8) is on shipped code.
        location <- o .:? "location" >>= traverse (parsed "location" parseLocation)
        pure
            Row
                { number
                , pr
                , posted
                , stated
                , category
                , code = maybe Production (locationCode []) location
                }

categoryOf :: CategoryCase -> Maybe Confidence -> Maybe Text -> Parser Category
categoryOf label confidence rule = case label of
    BugCase -> Bug <$> required "confidence" confidence
    SecurityCase -> (`Security` Nothing) <$> required "confidence" confidence
    DataIntegrityCase -> DataIntegrity <$> required "confidence" confidence
    RequirementCase -> fail "no historic finding names a requirement"
    PerformanceCase -> pure Performance
    DesignCase -> pure Design
    RuleCase -> Rule <$> (required "rule" rule >>= parsed "rule" parsePath)
    TestsCase -> pure Tests
    OtherCase -> pure Other

parsed :: String -> (Text -> Maybe a) -> Text -> Parser a
parsed field parse raw = maybe (fail (field <> ": cannot read " <> show raw)) pure (parse raw)

required :: String -> Maybe a -> Parser a
required field = maybe (fail (field <> " missing")) pure
