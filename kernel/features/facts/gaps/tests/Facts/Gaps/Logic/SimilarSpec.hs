module Facts.Gaps.Logic.SimilarSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Gaps.Data.Stored.Gap (GapSource (..), GapText, gapTextText)
import Facts.Gaps.Logic.Similar
import Facts.Gaps.Testlib.GapGen (gapText)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.Id (EventRef (..))
import Shared.Stored.StepArtifact (Repo (..))
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Facts.Gaps.Logic.Similar" $ do
    describe "similar" $ do
        it "scores two texts by the share of the words they hold in common" $
            scores "build cache misses" [harness (at "r" 1) "the build cache is cold"]
                `shouldBe` [1 / 2]

        it "lists no gap that shares exactly a fifth of the words" $
            scores "alpha beta gamma" [harness (at "r" 1) "alpha delta epsilon"]
                `shouldBe` []

        it "reads the same words whatever their case and punctuation" $
            scores "Build-cache MISSES!" [harness (at "r" 1) "build cache, misses"]
                `shouldBe` [1]

        it "keeps the best 3, ties by run then seq" $
            map
                (.root.ref)
                ( similar
                    (gapText "slow grep")
                    Harness
                    Nothing
                    [ harness line "slow grep" | line <- [at "r2" 1, at "r1" 5, at "r1" 2, at "r1" 9]
                    ]
                )
                `shouldBe` [at "r1" 2, at "r1" 5, at "r1" 9]

        it "lists a harness gap of any repository" $
            scores
                "slow grep"
                [OpenRoot (at "r" 1) Harness (Just (Repo "ivy" "other")) (gapText "slow grep")]
                `shouldBe` [1]

        it "lists a code gap of the same repository, its name in another case" $
            map
                (.score)
                ( similar
                    (gapText "slow grep")
                    Code
                    (Just (Repo "Ivy-Apps" "Kategory"))
                    [ OpenRoot
                        (at "r" 1)
                        Code
                        (Just (Repo "ivy-apps" "kategory"))
                        (gapText "slow grep")
                    ]
                )
                `shouldBe` [1]

        it "lists no code gap when the new gap's run named no repository" $
            similar
                (gapText "slow grep")
                Code
                Nothing
                [OpenRoot (at "r" 1) Code Nothing (gapText "slow grep")]
                `shouldBe` []

        it "lists at most 3 of the open gaps given, each scored over a fifth" . hedgehog $ do
            (text, source, repo, roots) <- forAll genAsk
            let found = similar text source repo roots
            cover 20 "some found" (not (null found))
            assert (length found <= 3)
            assert (all (\scored -> scored.root `elem` roots) found)
            assert (all (\scored -> scored.score > 1 / 5 && scored.score <= 1) found)

        it "lists the best first, ties by run then seq" . hedgehog $ do
            (text, _, repo, roots) <- forAll genAsk
            let harnessRoots = map (\root -> OpenRoot root.ref Harness root.repo root.text) roots
                keys =
                    map
                        (\scored -> (negate scored.score, scored.root.ref.run, scored.root.ref.seq))
                        (similar text Harness repo harnessRoots)
            cover 10 "several found" (length keys > 1)
            and (zipWith (<) keys (drop 1 keys)) === True

        it "lists no setup gap of another repository" $
            similar
                (gapText "slow grep")
                Setup
                (Just kategory)
                [ OpenRoot (at "r" 1) Setup (Just (Repo "Ivy-Apps" "other")) (gapText "slow grep")
                ]
                `shouldBe` []

        it "lists no code gap of a run that named no repository" $
            similar
                (gapText "slow grep")
                Code
                (Just kategory)
                [OpenRoot (at "r" 1) Code Nothing (gapText "slow grep")]
                `shouldBe` []

        it "lists only gaps of the same source" . hedgehog $ do
            (text, source, repo, roots) <- forAll genAsk
            let found = similar text source repo roots
            cover 10 "code or setup found" (source /= Harness && not (null found))
            assert (all (\scored -> scored.root.source == source) found)

        it "does not depend on the order the open gaps come in" . hedgehog $ do
            (text, source, repo, roots) <- forAll genAsk
            shuffled <- forAll (Gen.shuffle roots)
            similar text source repo shuffled === similar text source repo roots

        it "lists the same gaps whatever the new text's case and punctuation" . hedgehog $ do
            (text, source, repo, roots) <- forAll genAsk
            separator <- forAll (Gen.element [", ", " - ", "... ", "/", " ("])
            let loud =
                    gapText . Text.intercalate separator . Text.words . Text.toUpper . gapTextText $
                        text
            similar loud source repo roots === similar text source repo roots

        it "suggests nothing for a text of stopwords alone" . hedgehog $ do
            (_, source, repo, roots) <- forAll genAsk
            text <-
                forAll
                    (gapText . Text.unwords <$> Gen.list (Range.linear 1 5) (Gen.element stops))
            similar text source repo roots === []

kategory :: Repo
kategory = Repo "Ivy-Apps" "kategory"

scores :: Text -> [OpenRoot] -> [Rational]
scores text = map (.score) . similar (gapText text) Harness Nothing

harness :: EventRef -> Text -> OpenRoot
harness ref text = OpenRoot ref Harness Nothing (gapText text)

at :: Text -> Natural -> EventRef
at run = EventRef (runId run)

-- | A new gap and open gaps whose words overlap often, each open gap at its own line.
genAsk :: Gen (GapText, GapSource, Maybe Repo, [OpenRoot])
genAsk = do
    text <- genText
    source <- Gen.enumBounded
    repo <- genRepo
    count <- Gen.int (Range.constant 0 12)
    roots <- traverse genRoot (take count [1 ..])
    pure (text, source, repo, roots)
  where
    genRoot seq' =
        OpenRoot
            <$> (EventRef . runId <$> Gen.element ["r1", "r2"] <*> pure seq')
            <*> Gen.enumBounded
            <*> genRepo
            <*> genText
    genRepo =
        Gen.frequency
            [ (1, pure Nothing)
            ,
                ( 4
                , Just
                    <$> Gen.element [Repo "ivy" "kategory", Repo "Ivy" "Kategory", Repo "ivy" "other"]
                )
            ]

genText :: Gen GapText
genText =
    gapText . Text.unwords
        <$> Gen.list
            (Range.constant 1 4)
            ( Gen.frequency
                [ (4, Gen.element ["cache", "build", "lint", "hook", "grep", "nix"])
                , (1, Gen.element stops)
                ]
            )

stops :: [Text]
stops = ["the", "a", "is", "run", "state"]
