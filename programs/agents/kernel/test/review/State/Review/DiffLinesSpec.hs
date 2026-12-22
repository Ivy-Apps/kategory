module State.Review.DiffLinesSpec (spec) where

import Data.Foldable (for_)
import Data.List (mapAccumL)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import State.Review.DiffLines (
    Sections,
    sectionsOf,
    sourceLine,
    sourcePlace,
    unplaced,
 )
import State.Review.Finding (
    LineCount (..),
    Location (..),
    Path,
    atLine,
    lineNumber,
    spanning,
 )
import State.Review.Fixtures (line, path)
import State.Review.Gather (DiffFolder (..))
import State.Review.Render (Hunk (..), Hunks)
import State.Show (tshow)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)
import Text.Read (readMaybe)

spec :: Spec
spec = describe "State.Review.DiffLines" $ do
    it
        "law: in any patch, a new-side line's number in the diff file reads back as that line"
        $ hedgehog
        $ do
            files <- forAll genPatch
            let folder = folderOf files
                sections = read' [(file, 1) | (file, _) <- files] folder
                owners =
                    [ (file, n)
                    | row <- Text.lines folder.index
                    , [file, first, final] <- [Text.words row]
                    , n <- [number first .. number final]
                    ]
            for_ (zip owners (Text.lines folder.diff)) $ \((file, n), text) ->
                for_ (newSideNumber text) $ \new ->
                    (lineNumber <$> sourceLine sections (path file) (line n)) === Just new

    describe "a line of the diff file that is on no new side" $ do
        -- Lines 5 to 7 of the diff file: a context line, then one line replaced by one.
        let sections = read' [("a.hs", 9)] (folderOf [("a.hs", [(1, [Context, Deleted, Added])])])
            source = fmap lineNumber . sourceLine sections (path "a.hs") . line
        it "reads as the nearest line of its hunk, a deleted one as what replaced it" $
            map source [4, 5, 6, 7] `shouldBe` [Just 1, Just 1, Just 2, Just 2]
        it "reads as none above the file's first hunk or past its section" $
            map source [3, 9] `shouldBe` [Nothing, Nothing]
        it "reads as none in a hunk that only deletes" $
            lineNumber
                <$> sourceLine
                    (read' [("a.hs", 9)] (folderOf [("a.hs", [(0, [Deleted])])]))
                    (path "a.hs")
                    (line 5)
                `shouldBe` Nothing

    describe "a hand-back's places" $ do
        it "convert once one in their file is past its end, a range by both its ends" $
            meant
                [ AtLines ledger (spanning (line 1483) (line 1484))
                , atLine ledger (line 200)
                ]
                `shouldBe` [ Just (AtLines ledger (spanning (line 243) (line 244)))
                           , Nothing
                           ]

        it "stay in another file, though one is past its own file's end" $
            meant
                [atLine ledger (line 1483), AtLines shell (spanning (line 2042) (line 2043))]
                `shouldBe` [Just (atLine ledger (line 243)), Nothing]

        it
            "stay with none past its file's end, though off every hunk and in its section"
            $ meant [atLine shell (line 2042), atLine ledger (line 20)]
                `shouldBe` [Nothing, Nothing]

        it "stay where they cite a hunk's line, a whole file or a file not in the diff" $
            drop
                1
                ( meant
                    [ atLine ledger (line 1483)
                    , atLine shell (line 805)
                    , InFile shell
                    , atLine (path "x.hs") (line 2042)
                    ]
                )
                `shouldBe` [Nothing, Nothing, Nothing]

    it "a folder that does not read gives no sections" $
        either
            (const True)
            (const False)
            (sectionsOf Map.empty (DiffFolder "a.hs x 3\n" "" "" ""))
            `shouldBe` True

    it "the files to read are the diff's, cited at a line outside every hunk" $
        unplaced
            roundOne
            [ atLine ledger (line 1483)
            , atLine shell (line 805)
            , InFile shell
            , atLine (path "x.hs") (line 1)
            ]
            `shouldBe` Set.fromList [ledger]

-- | What each place of a hand-back citing these means, in the dogfood's round 1 diff.
meant :: [Location] -> [Maybe Location]
meant cited = map (sourcePlace sections roundOne cited) cited
  where
    sections =
        either
            error
            id
            ( sectionsOf
                (Map.fromList [(ledger, LineCount 261), (shell, LineCount 8000)])
                folder
            )
    -- Each hunk's header stands two lines into its section.
    folder =
        DiffFolder
            { index = "Ledger.hs 1238 1501\nShell.hs 2036 2060\n"
            , status = ""
            , diff =
                Text.unlines $
                    replicate 1237 " "
                        <> hunkLines 1 261
                        <> replicate 534 " "
                        <> hunkLines 799 22
            , attributes = ""
            }
    hunkLines :: Natural -> Int -> [Text]
    hunkLines start count =
        ["diff --git", "+++", "@@ -0,0 +" <> tshow start <> "," <> tshow count <> " @@"]
            <> replicate count "+"

-- | The hunks the log stores of that diff.
roundOne :: Hunks
roundOne = Map.fromList [(ledger, [Hunk 1 261]), (shell, [Hunk 799 22])]

ledger, shell :: Path
ledger = path "Ledger.hs"
shell = path "Shell.hs"

read' :: [(Text, Natural)] -> DiffFolder -> Sections
read' lengths =
    either error id
        . sectionsOf
            (Map.fromList [(path file, LineCount count) | (file, count) <- lengths])

data Side = Context | Added | Deleted
    deriving stock (Eq, Show)

-- | A patch: each file with its hunks, each its first new-side line and its lines.
type Patch = [(Text, [(Natural, [Side])])]

genPatch :: Gen Patch
genPatch =
    zip ["a.hs", "b.hs", "c.hs"]
        <$> Gen.list
            (Range.linear 1 3)
            ( Gen.list (Range.linear 0 4) $
                (,)
                    <$> Gen.integral (Range.linear 1 50)
                    <*> Gen.list (Range.linear 1 12) (Gen.element [Context, Added, Deleted])
            )

-- | The folder ctx writes for the patch, each new-side line holding its own number as its text.
folderOf :: Patch -> DiffFolder
folderOf files =
    DiffFolder
        { index = Text.unlines (snd (mapAccumL row (1 :: Int) sections))
        , status = ""
        , diff = Text.unlines (concatMap snd sections)
        , attributes = ""
        }
  where
    sections = [(file, header file <> concatMap hunk hunks) | (file, hunks) <- files]
    row first (file, body) =
        let next = first + length body
         in (next, Text.unwords [file, tshow first, tshow (next - 1)])
    header file =
        ["diff --git a/" <> file <> " b/" <> file, "--- a/" <> file, "+++ b/" <> file]
    hunk (start, sides) =
        ( "@@ -1 +"
            <> tshow start
            <> ","
            <> tshow (length (filter (/= Deleted) sides))
            <> " @@"
        )
            : snd (mapAccumL numbered start sides)
                <> ["\\ No newline at end of file"]
    numbered next = \case
        Context -> (next + 1, " " <> tshow next)
        Added -> (next + 1, "+" <> tshow next)
        Deleted -> (next, "-gone")

-- | The number a new-side line of 'folderOf' holds.
newSideNumber :: Text -> Maybe Natural
newSideNumber text = case Text.uncons text of
    Just (mark, rest) | mark `elem` [' ', '+'] -> readMaybe (Text.unpack rest)
    _ -> Nothing

number :: Text -> Natural
number = read . Text.unpack
