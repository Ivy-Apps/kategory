-- | The fingerprint's laws: the same across rounds, another for another path, rule or title.
module Facts.Review.Logic.FingerprintSpec (spec) where

import Data.Text qualified as Text
import Facts.Review.Data.Stored.Finding (
    Finding (..),
    FindingId (..),
    Location (..),
    Severity (Major),
    atLine,
    locationPath,
 )
import Facts.Review.Data.Stored.Reviewer (ReviewerId (..), ruleText)
import Facts.Review.Logic.Fingerprint (fingerprint, fingerprintText)
import Facts.Review.Testlib.FindingGen (
    genFinding,
    genFindingId,
    genLocation,
    genPath,
    genReviewerId,
 )
import Facts.Review.Testlib.Fixtures (findingAt, line, path, text)
import Hedgehog (Gen, assert, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Shared.Stored.FilePath (Path)
import Shared.Stored.StepArtifact (NonBlank, nonBlankText)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Review.Logic.Fingerprint" $ do
    describe "fingerprint" $ do
        it "is the same across rounds whatever the id, line, severity, why or fix"
            . hedgehog
            $ do
                finding <- forAll (genFinding genFindingId genLocation)
                other <- forAll (genFinding genFindingId genLocation)
                reviewer <- forAll (sameRule finding.id.reviewer)
                title <- forAll (respelled finding.title)
                let again =
                        other
                            { id = other.id {reviewer}
                            , location = atPath (locationPath finding.location) other.location
                            , title
                            }
                fingerprint again === fingerprint finding

        it "differs when the path, the rule or the title differs" . hedgehog $ do
            finding <- forAll (genFinding genFindingId genLocation)
            path' <- forAll (Gen.filter (/= locationPath finding.location) genPath)
            reviewer <- forAll (otherRule finding.id.reviewer)
            let moved = finding {location = atPath path' finding.location}
                ruled = finding {id = finding.id {reviewer}}
                retitled = finding {title = text (nonBlankText finding.title <> " also")}
            assert (all ((/= fingerprint finding) . fingerprint) [moved, ruled, retitled])

        it "is the SHA-256 of path, rule and folded title joined by NUL, frozen as v1" $ do
            let finding =
                    (findingAt "2.G3.1" (atLine (path "src/a.ts") (line 4)) Major)
                        { title = text "  Leaks   the KEY "
                        }
            -- printf 'src/a.ts\0requirements\0leaks the key' | sha256sum
            fingerprintText (fingerprint finding)
                `shouldBe` "179db7f084faf9fb7285330019382de87911456b893e77d247c6f1dfda8421bd"

-- | Another reviewer of the same rule: the lane itself, or any group.
sameRule :: ReviewerId -> Gen ReviewerId
sameRule = \case
    LaneId lane -> pure (LaneId lane)
    GroupId _ -> GroupId <$> Gen.integral (Range.linear 1 12)

-- | A reviewer of another rule.
otherRule :: ReviewerId -> Gen ReviewerId
otherRule reviewer = Gen.filter ((/= ruleText reviewer) . ruleText) genReviewerId

-- | The same title in other case and spacing: each word upper or lower, any run of blanks around it.
respelled :: NonBlank -> Gen NonBlank
respelled title = do
    words' <- traverse cased (Text.words (nonBlankText title))
    gaps <- traverse (const blanks) ("" : words')
    pure . text . mconcat . zipWith (<>) gaps $ words' <> [""]
  where
    cased word = Gen.element [word, Text.toUpper word, Text.toLower word]
    blanks = Gen.text (Range.linear 1 3) (Gen.element [' ', '\t'])

atPath :: Path -> Location -> Location
atPath to = \case
    InFile _ -> InFile to
    AtLines _ lines' -> AtLines to lines'
