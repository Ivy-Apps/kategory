module State.Review.AdrSpec (spec) where

import Data.ByteString qualified as ByteString
import Data.Foldable (toList, traverse_)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Golden (golden)
import State.Review.Adr (
    BlobId (..),
    Configs (..),
    Discovery (..),
    Entry (..),
    Listed (..),
    Mode (..),
    Picked (..),
    Spec (..),
    Status (..),
    adrFiles,
    configsOf,
    discover,
    firstSpecs,
    glossaries,
    indexBody,
    maxRead,
    parse,
    parseListing,
    pathspec,
    pick,
    yamlValue,
 )
import State.Review.BodyKind (bodyCap)
import State.Review.Finding (Path, pathText)
import State.Review.FindingGen (genPath)
import State.Review.Fixtures (path)
import State.Review.Log (shardPath)
import Test.Hspec (describe, it, runIO, shouldBe)
import Test.Hspec qualified as Hspec
import Test.Hspec.Hedgehog (hedgehog)

spec :: Hspec.Spec
spec = do
    samples <- runIO (traverse sample fixtures)
    yml <- runIO (fixtureText "log4brains.yml")

    describe "parseListing" $ do
        it "keeps the blobs of ls-tree -z -l output, with their mode and size" $
            parseListing
                ( records
                    [ "100644 blob 0a1b 1234\tdocs/adrs/0001-a.md"
                    , "100755 blob 0a1c   17\tdocs/adrs/0002-b.md"
                    , "120000 blob 0a1d   20\tdocs/adrs/0003-c.md"
                    ]
                )
                `shouldBe` [ Listed (path "docs/adrs/0001-a.md") Regular (BlobId "0a1b") 1234
                           , Listed (path "docs/adrs/0002-b.md") Executable (BlobId "0a1c") 17
                           , Listed (path "docs/adrs/0003-c.md") Symlink (BlobId "0a1d") 20
                           ]

        it "drops trees, submodules and names no path takes" $
            parseListing
                ( records
                    [ "040000 tree 0a1b       -\tdocs/adrs/templates"
                    , "160000 commit 0a1b       -\tvendor/lib"
                    , "100644 blob 0a1b      9\tdocs/adrs/0001 two words.md"
                    , "100644 blob 0a1b      9\tdocs/adrs/0001-line\nbreak.md"
                    , "100644 blob 0a1b      -\tdocs/adrs/0001-no-size.md"
                    , "100644 blob not-hex      9\tdocs/adrs/0001-bad-id.md"
                    ]
                )
                `shouldBe` []

        it "reads back any listing it is given as git prints it" $
            hedgehog $ do
                given <- forAll (Gen.list (Range.linear 0 20) genListed)
                parseListing (records (map record given)) === given

        it "is total on junk, every blob it keeps sized" $
            hedgehog $ do
                junk <- forAll genJunk
                assert (all ((>= 0) . (.size)) (parseListing junk))

    describe "pathspec" $
        it "asks for a directory's entries with a trailing slash and a file by its name" $
            map pathspec [Exact (path "CONTEXT.md"), Children (path "docs/adr")]
                `shouldBe` ["CONTEXT.md", "docs/adr/"]

    describe "firstSpecs" $
        it "lists the root's config and glossary files and every fallback directory" $
            map pathspec (toList firstSpecs)
                `shouldBe` [ ".adr-dir"
                           , ".log4brains.yml"
                           , "GLOSSARY.md"
                           , "GLOSSARY-MAP.md"
                           , "CONTEXT.md"
                           , "CONTEXT-MAP.md"
                           , "doc/adr/"
                           , "docs/adr/"
                           , "docs/adrs/"
                           , "docs/decisions/"
                           , "docs/architecture/decisions/"
                           , "doc/arch/"
                           ]

    describe "configsOf" $
        it "reads a small config file and never a large one or a symlink" $
            map
                configsOf
                [ [blobAt ".adr-dir" Regular 12, blobAt ".log4brains.yml" Regular 70000]
                , [blobAt ".adr-dir" Symlink 12, blobAt ".log4brains.yml" Regular 12]
                ]
                `shouldBe` [ Configs {adrDir = Just (BlobId "0a"), log4brains = Nothing}
                           , Configs {adrDir = Nothing, log4brains = Just (BlobId "0a")}
                           ]

    describe "discover" $ do
        it "takes the directory .adr-dir names, before any other" $
            discover
                (Configs (Just "\xFEFF\n  architecture/decisions  \r\n") (Just yml))
                adrListing
                `shouldBe` Configured (path "architecture/decisions")

        it "takes log4brains' project.adrFolder, its ./ dropped, never a package's" $
            discover (Configs Nothing (Just yml)) []
                `shouldBe` Configured (path "docs/adr")

        it "ignores a config naming a path outside the repository" $
            traverse_
                ( \bad ->
                    discover (Configs (Just bad) Nothing) adrListing `shouldBe` Fallback adrListing
                )
                ["../x", "/abs", "", ".", "a//b", "./../x"]

        it "takes the first fallback directory holding an ADR" $
            discover
                (Configs Nothing Nothing)
                ( [ blobAt "doc/adr/README.md" Regular 10
                  , blobAt "docs/architecture/decisions/0001-x.md" Regular 10
                  ]
                    <> adrListing
                )
                `shouldBe` Fallback adrListing

        it "takes only adr-N names in doc/arch, where other docs sit" $
            discover
                (Configs Nothing Nothing)
                [ blobAt "doc/arch/0001-overview.md" Regular 10
                , blobAt "doc/arch/adr-001.md" Regular 10
                ]
                `shouldBe` Fallback [blobAt "doc/arch/adr-001.md" Regular 10]

        it "finds none in a repository without ADRs" $
            discover (Configs Nothing Nothing) [blobAt "README.md" Regular 10]
                `shouldBe` Fallback []

        it "is total on junk, and a configured directory is one a shard could name" $
            hedgehog $ do
                adrDir <- forAll (Gen.maybe genJunk)
                log4brains <- forAll (Gen.maybe genJunk)
                -- Junk among records a fallback directory could hold, so a
                -- symlink sits where discovery looks.
                listing <-
                    forAll
                        ( Text.intercalate "\NUL"
                            <$> Gen.list
                                (Range.linear 0 10)
                                (Gen.choice [genJunk, record <$> genFallbackFile])
                        )
                cover
                    10
                    "a symlink in a fallback directory"
                    ( any
                        (\l -> l.mode == Symlink && l.path `elem` fallbackFiles)
                        (parseListing listing)
                    )
                case discover (Configs adrDir log4brains) (parseListing listing) of
                    Configured dir -> shardPath (pathText dir) === Just dir
                    Fallback files -> assert (all ((/= Symlink) . (.mode)) files)

    describe "adrFiles" $ do
        it "keeps numbered Markdown files, MADR's 0000 one too" $
            map
                (pathText . (.path))
                (adrFiles (path "d") (map (\n -> blobAt ("d/" <> n) Regular 10) kept))
                `shouldBe` map ("d/" <>) kept

        it
            "drops the index, templates, other files, symlinks, large files and nested ones"
            $ adrFiles
                (path "d")
                ( [blobAt ("d/" <> n) Regular 10 | n <- skipped]
                    <> [ blobAt "d/0002-link.md" Symlink 10
                       , blobAt "d/0003-huge.md" Regular 65537
                       , blobAt "d/sub/0004-nested.md" Regular 10
                       , blobAt "e/0005-elsewhere.md" Regular 10
                       ]
                )
                `shouldBe` []

    describe "glossaries" $
        it "lists the root's glossary files in a fixed order, never a nested one" $
            glossaries
                [ blobAt "CONTEXT.md" Regular 10
                , blobAt "docs/GLOSSARY.md" Regular 10
                , blobAt "GLOSSARY.md" Executable 10
                ]
                `shouldBe` [path "GLOSSARY.md", path "CONTEXT.md"]

    describe "yamlValue" $ do
        it "strips quotes and a trailing comment" $
            map yamlValue [" \"accepted\" ", "'draft' # x", "./docs/adr # where", "a#b"]
                `shouldBe` ["accepted", "draft", "./docs/adr", "a#b"]

        it "is total on junk and never grows" $
            hedgehog $ do
                junk <- forAll genJunk
                assert (Text.length (yamlValue junk) <= Text.length junk)

    describe "parse" $ do
        it "reads each format's title and status" $
            golden
                "adr/parsed.txt"
                (Text.unlines [describeEntry (parse at text) | (at, text) <- samples])

        it "takes the file's name as the title of an ADR with none" $
            (parse (path "docs/adrs/0001-no-title.md") "Some text.\n## Not a title").title
                `shouldBe` "0001-no-title"

        it "reads a title with CRLF lines, a byte order mark and closing hashes" $
            parse (path "a.md") "\xFEFF\r\n   # Use \x202Ethe\x200B C#  ##\r\n"
                `shouldBe` Entry (path "a.md") "Use the C#" (Current Nothing)

        it "keeps a title on one line of at most 120 characters" $
            (parse (path "a.md") ("# a\NUL\x2028\&b\tc " <> Text.replicate 200 "x")).title
                `shouldBe` Text.take 120 ("ab c " <> Text.replicate 200 "x")

        it "reads front matter only when it closes" $
            (parse (path "a.md") "---\n# Open").title `shouldBe` "Open"

        it "keeps an ADR that supersedes another current" $
            (parse (path "a.md") "# T\n\n## Status\n\nAccepted\n\nSupercedes [1](1.md)\n").status
                `shouldBe` Current (Just "accepted")

        it "reads status bullets with emphasis before the first section only" $
            map
                ((.status) . parse (path "a.md"))
                ["# T\n* **Status:** Deprecated\n", "# T\n## Context\n- Status: rejected\n"]
                `shouldBe` [Dropped, Current Nothing]

        it "gives an entry for any text, its title one safe line" $
            hedgehog $ do
                at <- forAll genPath
                junk <- forAll genJunk
                let entry = parse at junk
                entry.path === at
                assert (not (Text.null entry.title) && Text.length entry.title <= 120)
                assert
                    ( Text.all
                        (\c -> c >= ' ' && c `notElem` ['\x2028', '\x2029', '\x85', '\x202E'])
                        entry.title
                    )
                assert (entry.status /= Current (Just ""))

        it "drops or keeps an ADR whatever its status lines' order" $
            hedgehog $ do
                lines' <- forAll (Gen.list (Range.linear 0 6) genStatusLine)
                shuffled <- forAll (Gen.shuffle lines')
                dropped (statusSection lines') === dropped (statusSection shuffled)

        it "never revives a dropped ADR for one more status line" $
            hedgehog $ do
                lines' <- forAll (Gen.list (Range.linear 0 6) genStatusLine)
                extra <- forAll genStatusLine
                at <- forAll (Gen.int (Range.linear 0 (length lines')))
                let (before, after) = splitAt at lines'
                assert
                    ( not (dropped (statusSection lines'))
                        || dropped (statusSection (before <> [extra] <> after))
                    )

    describe "pick"
        $ it
            "reads the newest ADRs, at most 'maxRead', and names the rest unread, newest first"
        $ let at :: Int -> Path
              at n = path ("d/" <> Text.pack (show n) <> "-x.md")
              picked = pick [blobAt (pathText (at n)) Regular 10 | n <- [1 .. maxRead + 2]]
           in ((.path) <$> picked)
                `shouldBe` Picked (map at [maxRead + 2, maxRead + 1 .. 3]) [at 2, at 1]

    describe "indexBody" $ do
        it
            "lists the current ADRs newest first, marks the changed and names the glossary"
            $ let listing = parseListing (records (map listedRecord samples <> extraRecords))
                  files = adrFiles (path "docs/adrs") listing
                  entries = [parse f.path text | f <- files, (at, text) <- samples, at == f.path]
               in golden
                    "adr/index.txt"
                    ( fromMaybe "no index" $
                        indexBody
                            (Set.fromList [path "docs/adrs/0009-tech-checks.md", path "src/x.hs"])
                            (Picked entries [])
                            (glossaries listing)
                    )

        it "ends a cut index with how many ADRs it left out, and where" $
            fmap
                (last . Text.lines)
                ( indexBody
                    Set.empty
                    ( Picked
                        [ Entry
                            (path ("docs/adrs/" <> Text.pack (show n) <> "-x.md"))
                            (Text.replicate 100 "t")
                            (Current Nothing)
                        | n <- [1 .. 60 :: Int]
                        ]
                        []
                    )
                    []
                )
                `shouldBe` Just "29 ADRs in docs/adrs left out."

        it "counts the ADRs left unread among those left out" $
            fmap
                (drop 1 . Text.lines)
                ( indexBody
                    Set.empty
                    ( Picked
                        [Entry (path "docs/adrs/0003-c.md") "C" (Current Nothing)]
                        [path "docs/adrs/0002-b.md", path "docs/adrs/0001-a.md"]
                    )
                    []
                )
                `shouldBe` Just ["- docs/adrs/0003-c.md - C", "2 ADRs in docs/adrs left out."]

        it "says how many ADRs it left unread when it read no current one" $
            indexBody
                Set.empty
                (Picked [Entry (path "d/0002-b.md") "B" Dropped] [path "d/0001-a.md"])
                []
                `shouldBe` Just (indexHeading <> "\n1 ADR in d left out.")

        it "gives none with no current ADR and no glossary" $
            indexBody Set.empty (Picked [Entry (path "d/0001-a.md") "A" Dropped] []) []
                `shouldBe` Nothing

        it "names a glossary alone" $
            indexBody Set.empty (Picked [] []) [path "CONTEXT.md"]
                `shouldBe` Just (indexHeading <> "\nGlossary: CONTEXT.md")

        it "stays within the body cap, listing the newest and counting the rest" $
            hedgehog $ do
                numbers <-
                    forAll
                        (Set.toList <$> Gen.set (Range.linear 0 400) (Gen.int (Range.linear 0 99999)))
                titles <-
                    forAll
                        ( Gen.list
                            (Range.singleton (length numbers))
                            (Gen.text (Range.linear 1 120) Gen.alphaNum)
                        )
                isDropped <- forAll (Gen.list (Range.singleton (length numbers)) Gen.bool)
                let entries =
                        [ Entry
                            (path ("docs/adrs/" <> Text.pack (show n) <> "-x.md"))
                            t
                            (if d then Dropped else Current Nothing)
                        | (n, t, d) <- zip3 numbers titles isDropped
                        ]
                    current = [n | (n, d) <- zip numbers isDropped, not d]
                case indexBody Set.empty (Picked entries []) [] of
                    Nothing -> current === []
                    Just body -> do
                        let listedNumbers = mapMaybe numberOf (Text.lines body)
                            leftOut = filter (`notElem` listedNumbers) current
                        assert (Text.length body <= bodyCap)
                        listedNumbers
                            === reverse (drop (length leftOut) (Set.toList (Set.fromList current)))
                        length (filter ("left out." `Text.isSuffixOf`) (Text.lines body))
                            === (if null leftOut then 0 else 1)
  where
    dropped = (== Dropped) . (.status) . parse (path "a.md")
    statusSection lines' = Text.unlines ("# T" : "" : "## Status" : "" : lines')
    numberOf line =
        read @Int . Text.unpack . Text.takeWhile (/= '-')
            <$> Text.stripPrefix "- docs/adrs/" line

-- | The index's first line.
indexHeading :: Text
indexHeading =
    "ADRs at the PR head: read one at the head before raising a finding on it; raise a deviation as `Rule <path>`."

-- | Each fixture under @test/golden/adr/in@, and the path it sits at in the golden's repository.
fixtures :: [(FilePath, Text)]
fixtures =
    [ ("adr-tools", "docs/adrs/0001-record-architecture-decisions.md")
    , ("adr-tools-superseded", "docs/adrs/0002-use-mysql.md")
    , ("madr-v2", "docs/adrs/0003-use-postgresql-for-the-write-model.md")
    , ("madr-v3", "docs/adrs/0004-use-markdown-any-decision-records.md")
    , ("madr-v4", "docs/adrs/0005-use-yaml-front-matter.md")
    , ("madr-v4-nostatus", "docs/adrs/0006-use-dashes-in-filenames.md")
    , ("grill-with-docs", "docs/adrs/0007-ordering-and-billing-events.md")
    , ("grill-with-docs-old-status", "docs/adrs/0008-use-a-rest-api.md")
    , ("kategory-0009-tech-checks", "docs/adrs/0009-tech-checks.md")
    ,
        ( "kategory-0014-pure-core-event-sourced-flow"
        , "docs/adrs/0014-pure-core-event-sourced-flow.md"
        )
    , ("log4brains-draft", "docs/adrs/20201030-draft-adr.md")
    , ("log4brains", "docs/adrs/20201103-use-lunr-for-search.md")
    , ("kategory-0000-index", "docs/adrs/0000-index.md")
    ]

sample :: (FilePath, Text) -> IO (Path, Text)
sample (name, at) = (path at,) <$> fixtureText name

fixtureText :: FilePath -> IO Text
fixtureText name =
    decodeUtf8Lenient
        <$> ByteString.readFile ("test/golden/adr/in/" <> name <> ".txt")

-- | An entry as the parsed golden shows it, one line.
describeEntry :: Entry -> Text
describeEntry entry =
    pathText entry.path <> " | " <> entry.title <> " | " <> case entry.status of
        Current Nothing -> "current"
        Current (Just word) -> "current (" <> word <> ")"
        Dropped -> "dropped"

-- | A sample's ls-tree record, its size the text's length.
listedRecord :: (Path, Text) -> Text
listedRecord (at, text) = record (Listed at Regular (BlobId "0a") (Text.length text))

-- | What else the golden's repository holds beside the samples.
extraRecords :: [Text]
extraRecords =
    [ "100644 blob 0b 10\tdocs/adrs/README.md"
    , "100644 blob 0b 10\tdocs/adrs/adr-template.md"
    , "100644 blob 0b 10\tdocs/adrs/0010-diagram.png"
    , "120000 blob 0b 10\tdocs/adrs/0011-link.md"
    , "100644 blob 0b 70000\tdocs/adrs/0012-huge.md"
    , "040000 tree 0b -\tdocs/adrs/templates"
    , "100644 blob 0b 10\tCONTEXT.md"
    ]

-- | Records as @git ls-tree -z@ ends each one.
records :: [Text] -> Text
records = Text.concat . map (<> "\NUL")

-- | A listed blob as @git ls-tree -l@ prints it, its size padded to seven.
record :: Listed -> Text
record l =
    Text.unwords
        [ modeText l.mode
        , "blob"
        , blobText l.blob
        , Text.justifyRight 7 ' ' (Text.pack (show l.size))
        ]
        <> "\t"
        <> pathText l.path
  where
    blobText (BlobId object) = object
    modeText = \case
        Regular -> "100644"
        Executable -> "100755"
        Symlink -> "120000"

blobAt :: Text -> Mode -> Int -> Listed
blobAt at mode = Listed (path at) mode (BlobId "0a")

-- | A small ADR directory's listing, as a fallback directory holds it.
adrListing :: [Listed]
adrListing =
    [ blobAt "docs/adrs/0001-x.md" Regular 10
    , blobAt "docs/adrs/0002-y.md" Regular 10
    ]

-- | Names 'adrFiles' keeps.
kept :: [Text]
kept =
    [ "0000-use-markdown-architectural-decision-records.md"
    , "0001-x.md"
    , "20201103-use-lunr.md"
    , "adr-001.md"
    , "ADR-2-upper.MD"
    ]

-- | Names 'adrFiles' drops, in any case.
skipped :: [Text]
skipped =
    [ "README.md"
    , "index.md"
    , "template.md"
    , "backlog.md"
    , "adr-template.md"
    , "0000-index.md"
    , "0000-INDEX.md"
    , "0001-notes.txt"
    ]

genListed :: Gen Listed
genListed =
    Listed
        <$> genPath
        <*> Gen.enumBounded
        <*> (BlobId <$> Gen.text (Range.linear 1 40) Gen.hexit)
        <*> Gen.int (Range.linear 0 9999999)

{- | An ADR-named file of a fallback directory, of any mode and size. Not
@doc/adr@: the adr-refs check reads a numbered path there as one of this
repo's own ADRs.
-}
genFallbackFile :: Gen Listed
genFallbackFile =
    Listed
        <$> Gen.element fallbackFiles
        <*> Gen.enumBounded
        <*> pure (BlobId "0a")
        <*> Gen.int (Range.linear 0 99999)

fallbackFiles :: [Path]
fallbackFiles = [path "docs/adrs/0001-x.md", path "docs/adrs/0002-y.md"]

{- | Text a repository could hold, the forms the parsers look for mixed
with any characters: NUL, open front matter, bidi controls, huge lines.
-}
genJunk :: Gen Text
genJunk = Text.concat <$> Gen.list (Range.linear 0 40) piece
  where
    piece =
        Gen.frequency
            [ (6, Gen.element fragments)
            , (4, Gen.text (Range.linear 0 20) Gen.unicode)
            , (1, pure (Text.replicate 5000 "x"))
            ]
    fragments =
        [ "---"
        , "\n"
        , "\r\n"
        , "\NUL"
        , "\xFEFF"
        , "\x202E"
        , "\x2028"
        , "# "
        , "## Status"
        , "status: "
        , "* Status: "
        , "superseded"
        , "Supercedes "
        , "\""
        , "'"
        , " # "
        , "#"
        , "project:"
        , "\n  adrFolder: "
        , "./"
        , "../"
        , "100644 blob 0a 12\t"
        , "\t"
        , "docs/adrs/0001-x.md"
        ]

-- | A line of an ADR's status section, as the formats write one.
genStatusLine :: Gen Text
genStatusLine =
    Gen.element
        [ "Accepted"
        , "Proposed"
        , "Draft"
        , "Superseded by [3. Use X](0003-use-x.md)"
        , "Superceded by [3. Use X](0003-use-x.md)"
        , "Supercedes [1. Use Y](0001-use-y.md)"
        , "Deprecated"
        , "Rejected"
        , "Amended by [4. Z](0004-z.md)"
        ]
