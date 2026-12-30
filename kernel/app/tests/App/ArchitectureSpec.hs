-- | The laws on the kernel's modules and files that neither Cabal nor Deslop can hold.
module App.ArchitectureSpec (spec) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, guard)
import Data.ByteString.Char8 qualified as ByteString
import Data.Char (isSpace, isUpper, toLower)
import Data.List (isPrefixOf, isSuffixOf, nub, sort, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Shared.Testlib.Files (packageFiles)
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)

spec :: Spec
spec = describe "kernel architecture" $ do
    describe "features" $ do
        it "runs every feature's specs in a suite of its own and in unit-test" $ do
            found <- cabalStanzas
            tested <- filterM holdsSpecs (codeDirs found)
            let specs = sort (map ((<> "-tests") . folderName) tested)
                suites = filter ((== TestSuite) . (.kind)) found
                -- The suite @run-test@ runs the library @run-tests@.
                ofItsOwn suite = filter (== suite.name <> "s") suite.internalDeps
                together = filter ((== "unit-test") . (.name)) suites
            specs `shouldNotBe` []
            sort (foldMap ofItsOwn suites) `shouldBe` specs
            sort (foldMap (.internalDeps) together) `shouldBe` specs

    it
        "keeps Principal and Op out of every flow module's imports (law Principal-blind)"
        $ do
            kernel <- kernelModules
            flows <- named kernel flowModules
            environment <- named kernel environmentModules
            reached <-
                traverse (\name -> (name,) <$> closure kernel name) (Set.toList flows)
            [ (name, Set.toList (Set.intersection modules environment))
              | (name, modules) <- reached
              , not (Set.disjoint modules environment)
              ]
                `shouldBe` []

    -- Law Principal-blind: the kernel has no word for who started a run, in
    -- any file the package builds from, tests and golden files too. The word
    -- is spelled in two halves so this file does not hold it either.
    it "names no principal mode in any of its files" $ do
        dirs <- ("golden" :) . foldMap (.sourceDirs) <$> cabalStanzas
        -- A feature's dir holds its specs' dir, so a file is found twice. An
        -- @.actual@ is a spec's output, written while this one reads.
        files <-
            Set.toList
                . Set.fromList
                . (cabalFile :)
                . filter (not . isSuffixOf ".actual")
                . concat
                <$> traverse packageFiles (nub dirs)
        sources <- traverse (\file -> (file,) <$> ByteString.readFile file) files
        [ file
          | (file, source) <- sources
          , ("dele" <> "gated") `ByteString.isInfixOf` ByteString.map toLower source
          ]
            `shouldBe` []

    -- The store's rows are types of their own modules: the store only moves them.
    it "declares no row type in the store" $ do
        kernel <- kernelModules
        store <- named kernel ["Engine.Store.Effects.", "Engine.Store.Open"]
        sources <- traverse (fmap lines . readFile) (Map.restrictKeys kernel store)
        [ (name, declared)
          | (name, source) <- Map.toList sources
          , declared <- source
          , Just (row : _) <-
                [words <$> (stripPrefix "data " declared <|> stripPrefix "newtype " declared)]
          , "Row" `isSuffixOf` row
          ]
            `shouldBe` []

-- | The source dirs of the kernel's code: every library's but the test helpers' and the specs'.
codeDirs :: [Stanza] -> [FilePath]
codeDirs found =
    [ dir
    | library <- found
    , library.kind == Library
    , not (any (`isSuffixOf` library.name) ["testlib", "-tests"])
    , dir <- library.sourceDirs
    ]

-- | Whether a code dir has specs, in its @tests@ folder.
holdsSpecs :: FilePath -> IO Bool
holdsSpecs dir = any ((dir <> "/tests/") `isPrefixOf`) <$> packageFiles dir

-- | A code dir as the cabal file's names spell it: @facts-gaps@.
folderName :: FilePath -> String
folderName dir = map dash (fromMaybe dir (stripPrefix "features/" dir))
  where
    dash = \case
        '/' -> '-'
        c -> c

-- | Every module of the kernel's code by name, with its source file from the package root.
kernelModules :: IO (Map String FilePath)
kernelModules = Map.fromList . concat <$> (traverse modulesOf . codeDirs =<< cabalStanzas)

{- | The modules of a feature's dir with their files. Its lower-case folders,
such as @tests@ and @stored@, are source dirs of their own.
-}
modulesOf :: FilePath -> IO [(String, FilePath)]
modulesOf dir =
    mapMaybe (\file -> (,file) <$> moduleOf dir file)
        <$> packageFiles dir

-- | The cabal file; the suite runs from its folder, the package's root.
cabalFile :: FilePath
cabalFile = "kategory.cabal"

cabalStanzas :: IO [Stanza]
cabalStanzas = readFile cabalFile >>= either fail pure . stanzas

-- | One stanza of a cabal file: its header and what the laws read of it.
data Stanza = Stanza
    { kind :: StanzaKind
    , name :: String
    , sourceDirs :: [FilePath]
    , internalDeps :: [String]
    -- ^ the package's own libraries it lists, by library name
    }

-- | The stanzas kategory.cabal holds; the parser fails on any other.
data StanzaKind = Library | Executable | TestSuite | Common
    deriving stock (Eq)

{- | A cabal file's stanzas, in order. A stanza opens at an unindented line
with no colon; an unindented field, such as @name:@, holds none.
-}
stanzas :: String -> Either String [Stanza]
stanzas cabal =
    sequenceA
        [ stanza (unwords rest) body <$> stanzaKind header
        | (line, body) <- blocks (filter content (lines cabal))
        , ':' `notElem` line
        , header : rest <- [words line]
        ]
  where
    content line = not (all isSpace line || "--" `isPrefixOf` dropWhile isSpace line)

stanza :: String -> [String] -> StanzaKind -> Stanza
stanza name body kind =
    Stanza
        { kind
        , name
        , sourceDirs = field "hs-source-dirs"
        , internalDeps = mapMaybe (stripPrefix "kategory:") (field "build-depends")
        }
  where
    -- Each field starts at the body's least indent; its value runs on over
    -- the lines indented deeper.
    fields = blocks (map (drop (minimum (map (length . takeWhile isSpace) body))) body)
    field key =
        words . map (\c -> if c == ',' then ' ' else c) $
            unwords
                [ unwords (value : more)
                | (line, more) <- fields
                , (found, ':' : value) <- [break (== ':') line]
                , found == key
                ]

stanzaKind :: String -> Either String StanzaKind
stanzaKind = \case
    "library" -> Right Library
    "executable" -> Right Executable
    "test-suite" -> Right TestSuite
    "common" -> Right Common
    other -> Left ("a cabal stanza the laws do not read: " <> other)

-- | Each unindented line with the indented lines below it.
blocks :: [String] -> [(String, [String])]
blocks = \case
    [] -> []
    first : rest ->
        let (body, next) = span (" " `isPrefixOf`) rest
         in (first, body) : blocks next

-- | The kernel's modules that the entries match; it fails on an entry that matches none.
named :: Map String a -> [String] -> IO (Set String)
named kernel = fmap Set.unions . traverse found
  where
    found entry = case filter (matches entry) (Map.keys kernel) of
        [] -> fail ("no kernel module matches " <> entry)
        modules -> pure (Set.fromList modules)

-- | Whether an entry names a module: whole, or by its prefix when the entry ends in a dot.
matches :: String -> String -> Bool
matches entry
    | "." `isSuffixOf` entry = isPrefixOf entry
    | otherwise = (== entry)

-- | The modules a flow is built from; none may know who runs it.
flowModules :: [String]
flowModules =
    [ "Flows."
    , "Engine.Graph.Combinator"
    , "Engine.Graph.Flow"
    , "Engine.Graph.Graph"
    , "Engine.Graph.Path"
    , "Engine.Graph.Step"
    , "Engine.Graph.Ty"
    , "Shared.Stored.Fuel"
    ]

{- | The module that defines 'Engine.Run.Stored.Principal.Principal' and
'Engine.Run.Stored.Principal.Op', every module on who answers a run's questions,
and the run's joined event, which holds both.
-}
environmentModules :: [String]
environmentModules =
    [ "Engine.Run.Stored.Principal"
    , "Facts.Questions."
    , "Run.Event"
    ]

-- | A kernel module and every kernel module it imports, directly or not.
closure :: Map String FilePath -> String -> IO (Set String)
closure kernel = go Set.empty . pure
  where
    go seen = \case
        [] -> pure seen
        name : rest
            | Set.member name seen -> go seen rest
            | otherwise -> do
                imported <- filter (`Map.member` kernel) <$> importsOf kernel name
                go (Set.insert name seen) (imported <> rest)

-- | Every module a kernel module's source imports, found by its name alone.
importsOf :: Map String FilePath -> String -> IO [String]
importsOf kernel name = case Map.lookup name kernel of
    Just file -> mapMaybe imported . lines <$> readFile file
    Nothing -> fail ("no feature dir holds " <> name)
  where
    imported line = case words <$> stripPrefix "import " line of
        Just ("qualified" : target : _) -> Just target
        Just (target : _) -> Just target
        _ -> Nothing

-- | The module a source file under a source dir defines; none for a file not @.hs@ or in a lower-case folder.
moduleOf :: FilePath -> FilePath -> Maybe String
moduleOf dir file = do
    relative <- stripPrefix (dir <> "/") file
    stem <- reverse <$> stripPrefix "sh." (reverse relative)
    guard (any isUpper (take 1 stem))
    pure (map dot stem)
  where
    dot = \case
        '/' -> '.'
        c -> c
