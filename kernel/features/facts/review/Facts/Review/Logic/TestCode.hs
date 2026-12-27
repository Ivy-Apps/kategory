{- | Whether a finding's location is test code, for any language.

What decides, first match winning:

1. The file's @review-test@ attribute: set is test code, unset is
   production, whatever the rules below say.
2. Lines that one Rust test span gather saw in the diff holds: test code.
3. The path, by each ecosystem's own test file convention.

A location outside the diff has no attribute or span gather read: 'noMarks'.
-}
module Facts.Review.Logic.TestCode (
    Code (..),
    TestMarks (..),
    noMarks,
    readMarks,
    codeIn,
    markedCode,
    HunkText (..),
    rustTestSpans,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isAlphaNum, isSpace)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Finding (
    Lines,
    Location (..),
    lineFrom,
    linesEnd,
    linesStart,
    locationPath,
    spanning,
 )
import Facts.Review.Logic.Noise (
    AttrState (..),
    Segments (..),
    overriding,
    segments,
 )
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (Path, pathText)

data Code = Test | Production
    deriving stock (Eq, Show)

{- | What gather read of one diff file that marks test code: its @review-test@
attribute, and the new-side lines its hunks show as Rust test modules.
-}
data TestMarks = TestMarks {testAttr :: AttrState, testSpans :: [Lines]}
    deriving stock (Eq, Show)

noMarks :: TestMarks
noMarks = TestMarks {testAttr = Unspecified, testSpans = []}

{- | The marks of a diff file: its @review-test@ attribute, and the test spans
its hunks show when it is a Rust file.
-}
readMarks :: AttrState -> Path -> [HunkText] -> TestMarks
readMarks attr path hunks =
    TestMarks
        { testAttr = attr
        , testSpans =
            if ".rs" `Text.isSuffixOf` pathText path
                then foldMap rustTestSpans hunks
                else []
        }

{- | Whether a location is test code, by the marks of its file among these
diff files'. A path outside the diff has none: its path alone decides.
-}
codeIn :: Map Path TestMarks -> Location -> Code
codeIn marks location =
    markedCode (Map.findWithDefault noMarks (locationPath location) marks) location

markedCode :: TestMarks -> Location -> Code
markedCode marks location =
    if overriding
        marks.testAttr
        (inSpan || testPath (segments (locationPath location)))
        then Test
        else Production
  where
    inSpan = case location of
        AtLines _ lines' -> any (`holds` lines') marks.testSpans
        InFile _ -> False
    holds span' lines' =
        linesStart span' <= linesStart lines' && linesEnd lines' <= linesEnd span'

{- | A test file by its ecosystem's convention: Go's @_test.go@, pytest's
discovery, Jest and Vitest, Cargo's @tests\/@, Gradle's test source sets,
RSpec and hspec-discover's @Spec.hs@. Exact segments and affixes only, so
@contest\/@, @testing\/@ or @attestation.rs@ stay production.
-}
testPath :: Segments -> Bool
testPath (Segments dirs name) =
    any (`elem` dirs) ["test", "tests", "__tests__", "__mocks__", "testdata"]
        || any testSourceSet (zip dirs (drop 1 dirs))
        || ("spec" `elem` dirs && ".rb" `Text.isSuffixOf` name)
        || testName name

-- | A Gradle source set of tests: @src\/commonTest@, @src\/jvmTest@, @src\/testFixtures@.
testSourceSet :: (Text, Text) -> Bool
testSourceSet = \case
    ("src", "testFixtures") -> True
    ("src", dir) -> any (not . Text.null) (Text.stripSuffix "Test" dir)
    _ -> False

testName :: Text -> Bool
testName name =
    any
        (`Text.isSuffixOf` name)
        ["_test.go", "_test.py", "_spec.rb", "_test.rb", "Spec.hs"]
        || ("test_" `Text.isPrefixOf` name && ".py" `Text.isSuffixOf` name)
        || name == "conftest.py"
        || jsTest (reverse (Text.splitOn "." name))
  where
    jsTest = \case
        ext : kind : _ : _ -> kind `elem` ["test", "spec"] && ext `elem` jsExtensions
        _ -> False
    jsExtensions = ["js", "jsx", "ts", "tsx", "mjs", "cjs", "mts", "cts"]

{- | One hunk of a unified diff: the new side's start line from its header,
the funcname text git prints after the header's closing @\@\@ @, and the
body lines, each with its @+@, @-@ or space prefix.
-}
data HunkText = HunkText {newStart :: Natural, funcname :: Text, body :: [Text]}
    deriving stock (Eq, Show)

{- | The new-side lines of a Rust hunk that sit in a test module. Only
context and added lines count: a deleted line never opens a span.

A span opens at a line that is exactly @#[cfg(test)]@, trimmed, when further
@#[@ lines lead to a @mod <name> {@ line, and closes at the first @}@ at the
module line's indent, or at the hunk's end.

A hunk whose funcname is a top-level @mod test {@ or @mod tests {@ may sit
deep inside that module, or after it: git names a hunk by the last funcname
line above it, so an edit to a production fn below a closed test module
carries the same funcname. Such a hunk spans from its start only when its
first non-blank line at indent 0 is a @}@, the module's own close, and the
span ends there. A hunk that shows no such @}@ gets no span from its funcname:
precision over recall.

@#[cfg(not(test))]@, @#[cfg(any(test, ...))]@ and @cfg_attr@ open none: they
build into production. Known gaps, all recall loss: Rust doctests, a test
module whose close the hunk does not show, a one-line
@#[cfg(test)] mod tests {@, nested test modules, @#![cfg(test)]@, loose
@#[test]@ functions, and a repo with a @diff=rust@ driver, whose funcname is
the enclosing @fn@. git reads the funcname from the old file, so a renamed
test module may still mark its hunk.
-}
rustTestSpans :: HunkText -> [Lines]
rustTestSpans hunk = mapMaybe toLines $
    case (testModHeader, break (topLevel . snd) newLines) of
        (True, (_, (close, text) : rest))
            | "}" `Text.isPrefixOf` text -> (hunk.newStart, close) : spansFrom rest
        _ -> spansFrom newLines
  where
    newLines = zip [hunk.newStart ..] (mapMaybe newSide hunk.body)
    testModHeader = modName hunk.funcname `elem` [Just "test", Just "tests"]
    topLevel text = indent text == 0 && not (Text.null (Text.strip text))
    toLines (from, to) = spanning <$> lineFrom from <*> lineFrom to

-- | A body line's text on the new side, without its prefix.
newSide :: Text -> Maybe Text
newSide line = case Text.uncons line of
    Just (' ', text) -> Just text
    Just ('+', text) -> Just text
    _ -> Nothing

-- | The spans that @#[cfg(test)]@ lines open among these numbered lines.
spansFrom :: [(Natural, Text)] -> [(Natural, Natural)]
spansFrom = \case
    [] -> []
    (n, text) : rest -> case span (Text.isPrefixOf "#[" . Text.strip . snd) rest of
        (_, (modAt, modLine) : inside)
            | Text.strip text == "#[cfg(test)]"
            , Just _ <- modName (Text.stripStart modLine) ->
                closing n modAt (indent modLine) inside
        _ -> spansFrom rest

{- | The span from a line to the first @}@ at this indent among the lines, or
to the last line; then the spans after it. The span already runs to @end@.
-}
closing ::
    Natural -> Natural -> Int -> [(Natural, Text)] -> [(Natural, Natural)]
closing from end' at = go end'
  where
    go end = \case
        [] -> [(from, end)]
        (n, text) : rest
            | indent text == at && "}" `Text.isPrefixOf` Text.stripStart text ->
                (from, n) : spansFrom rest
            | otherwise -> go n rest

indent :: Text -> Int
indent = Text.length . Text.takeWhile isSpace

-- | The module a line opens, @(pub(...) )?mod <name> {@, from its first column.
modName :: Text -> Maybe Text
modName line = do
    rest <- Text.stripPrefix "mod " (withoutVisibility (Text.stripEnd line))
    name <- Text.stripSuffix " {" rest
    guard (not (Text.null name) && Text.all (\c -> isAlphaNum c || c == '_') name)
    pure name
  where
    withoutVisibility text =
        fromMaybe text $
            Text.stripPrefix "pub " text
                <|> (Text.stripPrefix "pub(" text >>= Text.stripPrefix ") " . snd . Text.breakOn ")")
