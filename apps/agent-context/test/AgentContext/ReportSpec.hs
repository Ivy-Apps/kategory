module AgentContext.ReportSpec (spec) where

import AgentContext.Gen (genSections)
import AgentContext.Lock hiding (Provides (..))
import AgentContext.LockGen (genLockPair, lockOf, provides)
import AgentContext.Report
import AgentContext.Section
import Data.Bifunctor (bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Golden (Golden (..), defaultGolden)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "report" $ do
        it "is empty only for equal locks" $ hedgehog $ do
            (old, new) <- forAll genLockPair
            cover 10 "equal" (old == new)
            cover 40 "not equal" (old /= new)
            null (report old new) === (old == new)

        it "mirrors when the locks swap" $ hedgehog $ do
            (old, new) <- forAll genLockPair
            cover 5 "has a moved section" (any isMoved (report old new))
            sort (report new old) === sort (map mirrored (report old new))

        it "names each text that changed, not only as lost or gained" $ hedgehog $ do
            (old, new) <- forAll (bimap readOnce readOnce <$> genLockPair)
            let changed =
                    Map.keysSet . Map.filter id $
                        Map.intersectionWith (/=) old.texts new.texts
            cover 10 "a changed text" (not (null changed))
            changed `Set.difference` foldMap partlyNamed (report old new) === Set.empty

        it "has only moves for a file cut in two" $ hedgehog $ do
            sections <- forAll genSections
            cut <- forAll (genCut (length sections))
            let (top, bottom) = splitAt cut sections
            cover 30 "both have a section" (not (null top || null bottom))
            assert . all isMoved $
                report
                    (readByOne [("a.md", sections)])
                    (readByOne [("b.md", top), ("c.md", bottom)])

        it "sees another size under the same fingerprint" $ do
            let sized newlines =
                    lockOf [("a.md", "# A\n" <> Text.replicate newlines "\n")] [] []
                place = Place {key = Key "a.md", section = SectionName "A"}

            report (sized 0) (sized 1)
                `shouldBe` [Reaches (Edited place 4 5) OnDemand]

    describe "render" $ do
        golden "lost" $
            rendered
                base
                ( lockOf
                    (edit researching (const "# Researching\nr\n") texts)
                    (edit "role/skeptic" (filter (/= common)) contexts)
                    []
                )
        golden "gained" $
            rendered
                (lockOf (filter ((/= tests) . fst) texts) contexts [])
                ( lockOf
                    (edit researching (<> "## Notes\nn\n") texts)
                    (edit "skill/ship" (<> [common]) contexts)
                    []
                )
        golden "changed" $
            rendered base $
                lockOf
                    ( edit engineering (Text.replace "small" "smaller")
                        . edit researching (Text.replace "r\n" "q\n")
                        . edit tests (Text.replace "t\n" "tests\n")
                        $ texts
                    )
                    contexts
                    []
        golden "moved" $
            rendered base $
                lockOf
                    ( edit engineering (const "# Engineering\ne\n")
                        . edit common (<> "\n## Coding style\nsmall\n")
                        $ texts
                    )
                    contexts
                    []
        golden "renamed-reader" $
            rendered
                (lockOf texts [("role/researcher", [common, researching])] [])
                ( lockOf
                    (edit researching (const "# Researching\nr\n") texts)
                    [("role/scout", [common, researching])]
                    []
                )
        golden "split-file" $
            rendered base $
                lockOf
                    ( [("style.md", "## Coding style\nsmall\n"), ("intro.md", "# Engineering\ne\n")]
                        <> filter ((/= engineering) . fst) texts
                    )
                    [(who, foldMap halves keys) | (who, keys) <- contexts]
                    []
        golden "order" $
            rendered base $
                lockOf
                    (edit engineering (const "## Coding style\nsmall\n\n# Engineering\ne\n") texts)
                    (edit "role/skeptic" reverse contexts)
                    []
        golden "every-agent" $
            rendered
                ( lockOf
                    texts
                    contexts
                    [("opencode", everyAgent [tests]), ("review", everyAgent [tests])]
                )
                ( lockOf
                    (edit tests (const "# Tests\nq\n") texts)
                    contexts
                    [("opencode", everyAgent [tests]), ("review", everyAgent [])]
                )
        golden "flavor" $
            rendered
                ( lockOf
                    texts
                    contexts
                    [("claude-code", naming (map fst contexts)), ("review", naming [])]
                )
                ( lockOf
                    texts
                    (("role/new", [common]) : filter ((/= "skill/ship") . fst) contexts)
                    [("claude-code", naming ["lead/plain", "role/new"]), ("opencode", naming [])]
                )
        golden "installed" $
            rendered
                ( lockOf
                    (filter ((/= engineering) . fst) texts)
                    []
                    [("claude-code", installing [tests, common]), ("opencode", installing [tests])]
                )
                ( lockOf
                    (filter ((/= common) . fst) texts)
                    []
                    [ ("claude-code", installing [researching, engineering])
                    , ("opencode", installing [tests])
                    ]
                )
  where
    naming names = provides names [] []
    everyAgent keys = provides [] keys []
    installing = provides [] []
    halves key
        | key == engineering = ["intro.md", "style.md"]
        | otherwise = [key]

isMoved :: Entry -> Bool
isMoved = \case
    Reaches (Moved _ _) _ -> True
    _ -> False

-- | The texts an entry tells more of than that a reader lost or gained them.
partlyNamed :: Entry -> Set Key
partlyNamed = \case
    Reaches change _ -> case change of
        WholeText _ _ -> Set.empty
        OneSection _ place _ -> Set.singleton place.key
        Edited place _ _ -> Set.singleton place.key
        Moved from to -> Set.fromList [from.key, to.key]
        SectionOrder key -> Set.singleton key
        TextOrder -> Set.empty
    Context _ _ -> Set.empty
    WholeFlavor _ _ -> Set.empty
    Listed {} -> Set.empty
    InstalledFile {} -> Set.empty

-- | No context reads a text twice, as in a real lock.
readOnce :: Lock -> Lock
readOnce lock = lock {contexts = nubOrd <$> lock.contexts}

-- | What the same change is, seen from the other side.
mirrored :: Entry -> Entry
mirrored = \case
    Context way name -> Context (other way) name
    WholeFlavor way flavor -> WholeFlavor (other way) flavor
    Listed way flavor name -> Listed (other way) flavor name
    InstalledFile way flavor key -> InstalledFile (other way) flavor key
    Reaches change readers -> Reaches (back change) readers
  where
    other = \case
        Lost -> Gained
        Gained -> Lost
    back = \case
        WholeText way key -> WholeText (other way) key
        OneSection way place bytes -> OneSection (other way) place bytes
        Edited place before after -> Edited place after before
        Moved from to -> Moved to from
        SectionOrder key -> SectionOrder key
        TextOrder -> TextOrder

-- | Mostly inside, so both halves have a section. At an end one has none.
genCut :: Int -> Gen Int
genCut size =
    Gen.frequency
        [ (1, Gen.element [0, size])
        , (9, Gen.int (Range.constant (min 1 size) (max 1 size - 1)))
        ]

{- | One role reads a file of each list of sections, less the empty ones. A file
ends in one newline, as an editor leaves it.
-}
readByOne :: [(Text, [Section])] -> Lock
readByOne halves = lockOf files [("role/a", map fst files)] []
  where
    files = [(key, asFile half) | (key, half) <- halves, not (null half)]
    asFile = (<> "\n") . Text.dropWhileEnd (== '\n') . join

rendered :: Lock -> Lock -> Text
rendered old new = maybe "" render (nonEmpty (report old new))

base :: Lock
base = lockOf texts contexts []

texts :: [(Text, Text)]
texts =
    [ (common, "# Common\nc\n")
    , (engineering, "# Engineering\ne\n\n## Coding style\nsmall\n")
    , (researching, "# Researching\nr\n\n## Sources\ns\n")
    , (tests, "# Tests\nt\n")
    ]

contexts :: [(Text, [Text])]
contexts =
    [ ("lead/plain", [common, engineering])
    , ("role/engineer", [common, engineering])
    , ("role/refactorer", [common, engineering])
    , ("role/researcher", [common, researching])
    , ("role/skeptic", [common, engineering, researching])
    , ("skill/ship", [engineering])
    ]

common, engineering, researching, tests :: Text
common = "roles/shared/common.md"
engineering = "topics/engineering.md"
researching = "topics/researching.md"
tests = "topics/engineering/tests.md"

-- | Changes the value of one key.
edit :: Text -> (a -> a) -> [(Text, a)] -> [(Text, a)]
edit key change = map (\(at, value) -> (at, if at == key then change value else value))

golden :: String -> Text -> Spec
golden name output =
    it name $
        (defaultGolden name (Text.unpack output))
            { goldenFile = path
            , actualFile = Just (path <> ".actual")
            , failFirstTime = True
            }
  where
    path = "test/golden/report-" <> name <> ".txt"
