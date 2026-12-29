-- | A starting session is told the page it has due, and after a compaction what prints the read ones.
module Processes.Handover.View.SessionStartSpec (spec) where

import Data.Maybe (isJust)
import Data.Text qualified as Text
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Derived.Takeover (PageDue (..))
import Processes.Handover.View.SessionStart (sessionStartLines)
import Shared.Stored.Id (runIdText)
import Shared.Stored.Trigger (StartSource (Compact))
import Shared.Stored.Words (tshow)
import Shared.Testlib.IdGen (genRunId)
import Test.Hspec (Spec, describe, it)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec =
    describe "sessionStartLines"
        . it
            "names a page exactly when one is due, and state resume exactly after a compaction"
        . hedgehog
        $ do
            run <- forAll genRunId
            source <- forAll Gen.enumBounded
            owed <- forAll (Gen.maybe genPageDue)
            cover 10 "a compaction with a page due" (source == Compact && isJust owed)

            let told = sessionStartLines run source owed

            filter ("page " `Text.isPrefixOf`) told
                === [ "page " <> tshow page.number <> " is due: run state next" | Just page <- [owed]
                    ]
            length (filter (("state resume " <> runIdText run) `Text.isInfixOf`) told)
                === (if source == Compact then 1 else 0)
            length told === length owed + (if source == Compact then 1 else 0)
  where
    genPageDue =
        PageDue
            <$> Gen.integral (Range.linear 1 1000)
            <*> Gen.integral (Range.linear 1 50)
            <*> Gen.bool
