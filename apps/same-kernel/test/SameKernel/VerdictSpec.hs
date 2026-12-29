module SameKernel.VerdictSpec (spec) where

import Data.ByteString.Char8 qualified as Char8
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import SameKernel.Verdict
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the verdict" $ do
    it "is the same for equal streams" . hedgehog $ do
        left <- forAll streams
        verdict (Right [case' NoWrite left left])
            === Same Counts {noWrite = 1, wrote = 0, wroteNothing = 0}

    it "names the one stream that changed, is missing or is new" . hedgehog $ do
        left <- forAll streams
        name <- forAll (Gen.element (Map.keys left))
        missing <- forAll Gen.bool
        let right = Map.alter (if missing then const Nothing else fmap longer) name left
        verdict (Right [case' NoWrite left right])
            === Different (("c", name :| []) :| [])
        verdict (Right [case' NoWrite right left])
            === Different (("c", name :| []) :| [])

    it "counts the write commands that wrote" $
        verdictLines
            ( verdict
                (Right [case' effect one one | effect <- [NoWrite, Wrote, WroteNothing]])
            )
            `shouldBe` ["same: 3 cases, 1 of 2 write commands wrote their event"]

    it "says which case differs, and in what" $
        verdictLines (verdict (Right [case' Wrote one one, case' Wrote one two]))
            `shouldBe` ["different: c: events, stdout"]

    it "is none when nothing ran" $
        exitOf (verdict (Right [])) `shouldBe` 2

    it "keeps the text of a failure to itself" $ do
        let failed = verdict (Left (Trouble "refold" "SQLError" "secret"))
        exitOf failed `shouldBe` 2
        verdictLines failed `shouldSatisfy` (not . any (Text.isInfixOf "secret"))

    it "exits 0 for the same and 1 for a difference" $
        map (exitOf . verdict . Right) [[case' Wrote one one], [case' Wrote one two]]
            `shouldBe` [0, 1]

    it "shows the lines between the first and the last that differ" $
        shown (case' NoWrite (stdout "a\nb\nc\n") (stdout "a\nx\ny\nc\n"))
            `shouldBe` "@@ stdout\n-b\n+x\n+y\n"
  where
    case' effect left right =
        Compared {name = "c", effect, differs = differing left right}
    stdout = Map.singleton "stdout" . Content
    one =
        Map.fromList
            [("stdout", Content "1"), ("events", Content ""), ("exit", Content "0")]
    two =
        Map.fromList
            [("stdout", Content "2"), ("events", Content "e"), ("exit", Content "0")]
    longer = \case
        Content bytes -> Content (bytes <> "!")
        Digest digest -> Digest digest

streams :: Gen Streams
streams =
    Map.fromList
        <$> Gen.list
            (Range.linear 1 6)
            ( (,)
                <$> Gen.text (Range.linear 1 4) Gen.lower
                <*> (Content . Char8.pack <$> Gen.string (Range.linear 0 9) Gen.unicode)
            )
