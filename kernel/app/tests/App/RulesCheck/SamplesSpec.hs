module App.RulesCheck.SamplesSpec (spec) where

import App.RulesCheck.Samples (
    droppedVersions,
    goldenIn,
    goneLines,
    samplesIn,
    skippedLines,
 )
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Text.IO qualified as TextIO
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the frozen samples" $ do
    describe "of a base" $ do
        it "are all there in a head that only adds, in any order and folder" . hedgehog $ do
            base <- forAll genTree
            more <- forAll genTree
            rows <- forAll . Gen.shuffle $ base.rows <> more.rows
            [old, new] <- forAll (traverse (const genRoot) [(), ()])
            cover 20 "a renamed folder" (old /= new)
            let grown = Tree {files = base.files <> more.files, rows}
            gone "" (treeIn old base) (treeIn new grown) === Right []

        it "are each missed when deleted, unless their version is DROPPED" . hedgehog $ do
            base <- forAll genTree
            (sample, cut) <- forAll . Gen.element . cuts $ base
            other <- forAll . Gen.element . filter (/= fst sample) $ versions
            entries <- forAll (Gen.element ["", entryFor sample, entryFor (other, "")])
            cover 20 "one of a duplicate" (timesIn base sample > 1)
            cover 20 "of a scoped type" ("/" `Text.isInfixOf` typeOf sample)
            let isDropped = entries == entryFor sample
                isLast = fst sample `notElem` map fst (samplesOf cut)
            cover 1 "the last of a DROPPED version" (isDropped && isLast)
            cover 1 "one of a DROPPED version still in use" (isDropped && not isLast)
            cover 10 "another version is DROPPED" (entries == entryFor (other, ""))
            fmap (map subject) (gone entries (atRoot base) (atRoot cut))
                === Right [subjectOf sample | not (isDropped && isLast)]

        it "are compared as usual when changed in a DROPPED version still in use" $
            gone
                (entry "a" 1)
                (folder [("a/v1.json", "1"), ("a/v1/two.json", "2")] [("b", 1, "3")])
                (folder [("a/v1.json", "1"), ("a/v1/two.json", "9")] [("b", 1, "3")])
                `shouldBe` Right ["a v1: a sample was changed or deleted, 0 of 1 left: 2"]

        it "are each missed when changed, also when another sample repeats them"
            . hedgehog
            $ do
                base <- forAll genTree
                (path, payload) <- forAll . Gen.element . Map.toList $ base.files
                let sample = (versionOf path, payload)
                    changed = base {files = Map.insert path "{\"changed\":1}" base.files}
                cover 20 "one of a duplicate" (timesIn base sample > 1)
                fmap (map subject) (gone "" (atRoot base) (atRoot changed))
                    === Right [subjectOf sample]

        it "are named by type, version, what is left and the payload" $
            gone
                ""
                (folder [("a/b/v1.json", "{}")] [("a/b", 1, "{}")])
                (folder [("a/b/v1.json", "{ }")] [("a/b", 1, "{}")])
                `shouldBe` Right ["a/b v1: a sample was changed or deleted, 1 of 2 left: {}"]

        it "may move between the table and a file, which ends in a newline" $
            gone
                ""
                (folder [("a/v1.json", "1")] [("a", 1, "2"), ("a", 1, "3")])
                (folder [("a/v1.json", "1"), ("a/v1/two.json", "2\n")] [("a", 1, "3")])
                `shouldBe` Right []

        it "are skipped by name when their version is DROPPED, and by the exact type" $ do
            let base = folder [("a/b/v1.json", "1")] [("b", 1, "2")]
                without = folder [("a/b/v1.json", "1")] [("c", 1, "2")]
                skipped changelog new =
                    skippedLines
                        <$> droppedVersions changelog
                        <*> (samplesIn =<< goldenIn base)
                        <*> (samplesIn =<< goldenIn new)
            skipped (entry "b" 1) without
                `shouldBe` Right ["b v1: skipped, CHANGELOG.md marks it DROPPED"]
            skipped (entry "b" 1) base `shouldBe` Right []
            skipped (entry "gone-long-ago" 1) without `shouldBe` Right []

    describe "of one commit" $ do
        it "are refused when a part is missing, empty or there twice" $ do
            let tree = folder [("a/v1.json", "1")] [("a", 1, "2")]
                without part = filter (not . (part `Text.isInfixOf`) . fst) tree
            for_
                [ []
                , without "events/"
                , without "event-cases.tsv"
                , folder [("a/v1.json", "1")] []
                , tree <> [("old/golden/events/a/v1.json", "1")]
                ]
                $ \files -> gone "" files files `shouldSatisfy` isLeft

        it "are refused at a path that names no version, or two"
            $ for_
                [ "v1.json"
                , "v1/case.json"
                , "a/v1/v2.json"
                , "a/v0.json"
                , "a/v01.json"
                , "a/v1.txt"
                , "a/v1/.json"
                , "a/v1/deep/case.json"
                , "README.md"
                ]
            $ \path ->
                let files = folder [("a/v1.json", "1"), (path, "1")] [("a", 1, "2")]
                 in (path, gone "" files files) `shouldSatisfy` isLeft . snd

        it "are refused in a table with a bad header or line"
            $ for_
                [ "a\t1\t{}\n"
                , "type\tversion\tpayload\na\t1\n"
                , "type\tversion\tpayload\na\tone\t{}\n"
                , "type\tversion\tpayload\n\t1\t{}\n"
                , "type\tversion\tpayload\na\t1\t{}\n\n"
                ]
            $ \table ->
                let files =
                        [("golden/events/a/v1.json", "1"), ("golden/event-cases.tsv", table)]
                 in (table, gone "" files files) `shouldSatisfy` isLeft . snd

    describe "a CHANGELOG" $ do
        it "passes with a header and no entry, and drops nothing" $ do
            changelog <- TextIO.readFile "golden/CHANGELOG.md"
            let (header, _entries) = Text.breakOn "\n## " changelog
            fmap null (droppedVersions header) `shouldBe` Right True

        it "passes with entries, newest first, two on a day" $
            fmap length (droppedIn newestFirst) `shouldBe` Right 3

        it "is refused when it lists the oldest first, or a version twice" $ do
            droppedIn (reverse newestFirst)
                `shouldBe` Left "CHANGELOG.md does not list the newest version first"
            droppedVersions (entry "a" 1 <> entry "b" 1 <> entry "a" 1)
                `shouldBe` Left "CHANGELOG.md lists a v1 twice"

        it "is refused when an entry gives no reason, last or not" $
            for_ [bare, bare <> "\n \n" <> entry "b" 1] $ \changelog ->
                droppedVersions changelog
                    `shouldBe` Left ("CHANGELOG.md gives no reason below " <> bare)

        it "is refused on any other line that opens with two hashes"
            $ for_
                [ "## [a v1] - 2026-12-28"
                , "## [a v1] - 2026-02-30 [DROPPED]"
                , "## [a v1] - 2026-2-03 [DROPPED]"
                , "## [a] - 2026-12-28 [DROPPED]"
                , "## [a v0] - 2026-12-28 [DROPPED]"
                , "## [ v1] - 2026-12-28 [DROPPED]"
                , "## [a v1] - 2026-12-28 [DROPPED] "
                , "##[a v1] - 2026-12-28 [DROPPED]"
                , "  ## [a v1] - 2026-12-28 [DROPPED]"
                , "## [Unreleased]"
                , "### Removed"
                ]
            $ \heading ->
                (heading, droppedVersions (heading <> "\n\nWhy.\n"))
                    `shouldSatisfy` isLeft . snd
  where
    droppedIn = droppedVersions . Text.unlines
    bare = "## [a v1] - 2026-12-28 [DROPPED]"
    newestFirst =
        [ "## [a v2] - 2026-12-28 [DROPPED]\n\nWhy."
        , "## [a v1] - 2026-12-28 [DROPPED]\n\nWhy."
        , "## [b/c v1] - 2026-11-30 [DROPPED]\n\nWhy."
        ]

-- | A golden folder: its files by path below @events@, and the rows of its table.
data Tree = Tree {files :: Map Text ByteString, rows :: [(Text, Int, ByteString)]}
    deriving stock (Show)

-- | A sample as the tests see it: @\<type> v\<N>@ and its payload.
type Sample = (Text, ByteString)

-- | What the head lost of the base, under this CHANGELOG.
gone ::
    Text -> [(Text, ByteString)] -> [(Text, ByteString)] -> Either Text [Text]
gone changelog base new =
    goneLines <$> droppedVersions changelog <*> samples base <*> samples new
  where
    samples files = samplesIn =<< goldenIn files

folder ::
    [(Text, ByteString)] -> [(Text, Int, ByteString)] -> [(Text, ByteString)]
folder files rows = atRoot Tree {files = Map.fromList files, rows}

atRoot :: Tree -> [(Text, ByteString)]
atRoot = treeIn ""

-- | A commit's files, with the golden folder at this prefix and a file beside it.
treeIn :: Text -> Tree -> [(Text, ByteString)]
treeIn root tree =
    ("docs/events.md", "")
        : (root <> "golden/event-cases.tsv", Char8.unlines (header : map row tree.rows))
        : [ (root <> "golden/events/" <> path, text) | (path, text) <- Map.toList tree.files
          ]
  where
    header = "type\tversion\tpayload"
    row (name, version, payload) =
        Char8.intercalate "\t" [encodeUtf8 name, Char8.pack (show version), payload]

samplesOf :: Tree -> [Sample]
samplesOf = map fst . cuts

timesIn :: Tree -> Sample -> Int
timesIn tree sample = length . filter (== sample) . samplesOf $ tree

-- | Each sample with the tree that lacks it alone.
cuts :: Tree -> [(Sample, Tree)]
cuts tree =
    [ ((versionOf path, payload), tree {files = Map.delete path tree.files})
    | (path, payload) <- Map.toList tree.files
    ]
        <> [ ((versioned name version, payload), tree {rows = before <> after})
           | (n, (name, version, payload)) <- zip [0 ..] tree.rows
           , let (before, after) = drop 1 <$> splitAt n tree.rows
           ]

versionOf :: Text -> Text
versionOf path = case Text.breakOnEnd "/v" path of
    (name, version) -> Text.dropEnd 2 name <> " v" <> Text.take 1 version

versioned :: Text -> Int -> Text
versioned name version = name <> " v" <> Text.pack (show version)

typeOf :: Sample -> Text
typeOf = Text.dropEnd 3 . fst

-- | A line's version and payload, without how many are left.
subject :: Text -> (Text, Text)
subject line = (fst (Text.breakOn ": " line), snd (Text.breakOnEnd " left: " line))

subjectOf :: Sample -> (Text, Text)
subjectOf = fmap decodeUtf8

entryFor :: Sample -> Text
entryFor (version, _) = "## [" <> version <> "] - 2026-12-28 [DROPPED]\n\nNo row holds it.\n"

entry :: Text -> Int -> Text
entry name version = entryFor (versioned name version, "")

-- | Each version 'genTree' draws from.
versions :: [Text]
versions = versioned <$> types <*> numbers

types :: [Text]
types = ["pick.final", "security/pick.final"]

numbers :: [Int]
numbers = [1, 2]

genRoot :: Gen Text
genRoot = Gen.element ["", "kernel/", "programs/agents/kernel/test/"]

-- | At least two files and two rows, so that one can go, of few payloads, so that some repeat.
genTree :: Gen Tree
genTree =
    Tree
        <$> Gen.map (Range.linear 2 8) genFile
        <*> Gen.list (Range.linear 2 6) genRow
  where
    genFile = (,) <$> genPath <*> genPayload
    genPath = do
        name <- genType
        version <- genVersion
        file <- Gen.element ["", "/one", "/two"]
        pure (name <> "/v" <> Text.pack (show version) <> file <> ".json")
    genRow = (,,) <$> genType <*> genVersion <*> genPayload
    genType = Gen.element types
    genVersion = Gen.element numbers
    genPayload = Gen.element ["{}", "{\"a\":\"\195\169\"}"]
