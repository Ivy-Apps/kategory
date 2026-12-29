-- | The pages of a takeover: each fits with its lines, and @state next@ alone leads through all.
module Processes.Handover.View.TakeoverSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List (genericLength, unfoldr)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Semigroup (stimes)
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, cover, diff, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Handover.Data.Derived.Takeover (PageDue (..))
import Processes.Handover.Data.Stored.Handout (Handout (..))
import Processes.Handover.Logic.Handout (due)
import Processes.Handover.Testlib.PageGen (genSections)
import Processes.Handover.View.Page (Page (..), PageNo (..))
import Processes.Handover.View.Section (Section (..), sectionText)
import Processes.Handover.View.Takeover
import Run.Event (Event (HandedOut))
import Run.Testlib.LogLines (line)
import Shared.Show (utf8Bytes)
import Shared.Stored.StepArtifact (pathWord)
import Shared.Testlib.IdGen (genRunId)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "takeoverPages" $ do
        it "never prints a page over the limit, with a path as long as a system allows"
            . hedgehog
            $ do
                around <- forAllAround
                restored <- forAll (Gen.integral (Range.linear 0 999_999))
                sections <- forAll genPacket
                let cut = takeoverPages around sections
                    first = NonEmpty.head cut
                cover 20 "several pages" (length cut > 1)
                cover 20 "a first page cut inside a line" $
                    not ("\n" `Text.isSuffixOf` first.body || Text.null first.body)
                cover 5 "a command over 4,096 bytes" (utf8Bytes around.command > 4096)
                diff (utf8Bytes (initText around restored first)) (<=) 25_000
                for_ cut $ \page -> diff (utf8Bytes (nextText around.command page)) (<=) 25_000

        it "hands out every page once and in order, though each is refused first"
            . hedgehog
            $ do
                around <- forAllAround
                sections <- forAll genPacket
                let cut = takeoverPages around sections
                    step logged = do
                        asked <- due Nothing logged
                        let page = pageNumbered asked.number cut
                            out = if asked.refused then handoutOf page else PageRefused
                        pure ((out, page), logged <> [logLine (genericLength logged + 1) out])
                    walked = take 500 (unfoldr step [logLine 1 TakenOver])
                    printed = [page | (out, page) <- walked, out /= PageRefused]
                cover 20 "several pages" (length cut > 1)
                printed === toList cut
                foldMap (.body) printed === foldMap sectionText sections

    describe "pageNumbered" $
        it "is the last page past the end, which ends the takeover" $ do
            let page = pageNumbered 9 threePages
            (page.number, handoutOf page) `shouldBe` (PageNo 3, LastPageOut)

    describe "handoutOf" $
        it "ends the takeover at the last page, also at the only one" $ do
            map handoutOf (toList threePages) `shouldBe` [PageOut, PageOut, LastPageOut]
            fmap handoutOf (takeoverPages plain onePage) `shouldBe` LastPageOut :| []

    describe "initText" $ do
        it "opens with the run and closes with the command to run next" $
            initText plain 0 (NonEmpty.head (takeoverPages plain onePage))
                `shouldBe` "resumed 0a1b2c3d\n\
                           \run 0a1b2c3d\n\
                           \goal:\n\
                           \  ship it\n\
                           \run 0a1b2c3d\n\
                           \cd /work && state next\n"
        it "says in one line how many files it restored" $
            take 3 (Text.lines (initText plain 12 (NonEmpty.head threePages)))
                `shouldBe` ["resumed 0a1b2c3d", "run 0a1b2c3d", "restored 12 files"]

    describe "nextText" $
        it "prints the page over the command, the last page too" $ do
            let ends printed = (take 1 printed, drop (length printed - 1) printed)
            map (ends . Text.lines . nextText plain.command) (toList threePages)
                `shouldBe` [ (["page 1 of 3"], ["cd /work && state next"])
                           , (["page 2 of 3"], ["cd /work && state next"])
                           , (["page 3 of 3"], ["cd /work && state next"])
                           ]
  where
    forAllAround = do
        run <- forAll genRunId
        path <- forAll genPath
        pure (Around run "run 0a1b2c3d" ("cd " <> pathWord path <> " && state next"))
    logLine n = line n . HandedOut

plain :: Around
plain = Around (runId "0a1b2c3d") "run 0a1b2c3d" "cd /work && state next"

onePage :: NonEmpty Section
onePage = Section (Just "goal:") ["  ship it"] :| []

threePages :: NonEmpty Page
threePages = takeoverPages plain (Section Nothing (replicate 15_000 "  r") :| [])

-- | A packet, half of them opening with a line that fills page 1 to its last byte.
genPacket :: Gen (NonEmpty Section)
genPacket = do
    sections <- stimes <$> Gen.int (Range.constant 1 20) <*> genSections
    Gen.element [sections, Section Nothing [longLine] :| toList sections]
  where
    longLine = Text.replicate 60_000 "x" :: Text

-- | A path of up to 4,096 characters, some of which a shell line quotes.
genPath :: Gen FilePath
genPath = do
    long <- Gen.int (Range.linear 0 4095)
    part <- Gen.element ["a", "b c", "it's", "'"]
    pure ('/' : take long (cycle part))
