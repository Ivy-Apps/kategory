{- | The highest severity a pr-review finding may post at: the least of the
severity the verifier proved and every cap that holds for it. A cap is the
kernel's, decided from the finding's data alone: its stated 'Exposure', its
'Category', and whether every location it names is test code. No cap that
holds leaves the severity as reported.
-}
module Facts.Review.Logic.Clamp (
    capSourceName,
    capped,
    clamp,
    cappedSeverity,
    codeCap,
    exposureCap,
    categoryCap,

    -- * For task owners: import these from their home, then drop them here
    CapSource (..),
    Capped (Uncapped, CappedBy),
    bindingCap,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Facts.Review.Data.Derived.Verification (
    CapSource (..),
    Capped (..),
    bindingCap,
 )
import Facts.Review.Data.Stored.Finding (
    Category,
    CategoryCase (..),
    Exposure (..),
    Severity (..),
    Stated (..),
    categoryCase,
 )
import Facts.Review.Logic.TestCode (Code (..))

-- | As SARIF properties and the cap block spell it: @test_code@.
capSourceName :: CapSource -> Text
capSourceName = \case
    ByTestCode -> "test_code"
    ByExposure -> "exposure"
    ByCategory -> "category"

-- | What the caps that hold for a finding do to its reported severity.
capped :: Severity -> Stated -> Category -> NonEmpty Code -> Capped
capped reported stated category codes = bindingCap reported (caps stated category codes)

-- | The severity a finding posts at: the reported one, lowered by the cap that bound it.
clamp :: Severity -> Stated -> Category -> NonEmpty Code -> Severity
clamp reported stated category codes = cappedSeverity reported (capped reported stated category codes)

-- | The severity a reported one posts at under what 'capped' found.
cappedSeverity :: Severity -> Capped -> Severity
cappedSeverity reported = \case
    Uncapped -> reported
    CappedBy _ severity -> severity

-- | Every cap that holds for the finding, in the order a tie is won.
caps :: Stated -> Category -> NonEmpty Code -> [(Severity, CapSource)]
caps stated category codes =
    [ (severity, source)
    | (Just severity, source) <-
        [ (codeCap codes, ByTestCode)
        , (exposureCap stated kind, ByExposure)
        , (categoryCap kind, ByCategory)
        ]
    ]
  where
    kind = categoryCase category

-- | Minor when every location is test code ('Unshipped'), whatever the reviewer stated.
codeCap :: NonEmpty Code -> Maybe Severity
codeCap codes
    | all (== Test) codes = Just Minor
    | otherwise = Nothing

{- | The cap of the exposure the reviewer stated. An exposure left unstated,
or stated 'Unshipped' on code the kernel finds ships, caps as low as test
code does: the reviewer gave no reach to weigh.
-}
exposureCap :: Stated -> CategoryCase -> Maybe Severity
exposureCap stated kind = case stated of
    Stated Unshipped -> Just Minor
    Stated Exposed -> Nothing
    Stated Stored -> Nothing
    Stated Published -> Just Major
    Stated Internal -> case kind of
        BugCase -> Just Major
        SecurityCase -> Just Minor
        DataIntegrityCase -> Just Minor
        RequirementCase -> Just Minor
        PerformanceCase -> Just Minor
        DesignCase -> Just Minor
        RuleCase -> Just Minor
        TestsCase -> Just Minor
        OtherCase -> Just Minor
    Unstated -> Just Minor

{- | The cap of the category: a requirement not met or a written rule broken
never blocks a merge on its own.
-}
categoryCap :: CategoryCase -> Maybe Severity
categoryCap = \case
    RequirementCase -> Just Minor
    RuleCase -> Just Minor
    BugCase -> Nothing
    SecurityCase -> Nothing
    DataIntegrityCase -> Nothing
    PerformanceCase -> Nothing
    DesignCase -> Nothing
    TestsCase -> Nothing
    OtherCase -> Nothing
