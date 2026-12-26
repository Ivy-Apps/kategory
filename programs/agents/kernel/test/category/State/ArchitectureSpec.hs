-- | Checks on how the kernel's modules import each other, and the words its files use.
module State.ArchitectureSpec (spec) where

import Control.Applicative ((<|>))
import Data.ByteString.Char8 qualified as ByteString
import Data.Char (isSpace, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.List (isPrefixOf, isSuffixOf, sort, stripPrefix, uncons, unfoldr)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import State.Files (packageFiles)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "kernel architecture" $ do
    describe "features" $ do
        -- GHC builds the first copy it finds on hs-source-dirs and ignores the
        -- other, so a module in two feature dirs would build silently.
        it "puts every module in one feature dir only" $ do
            found <- scan
            let copies = Map.fromListWith (+) [(name, 1 :: Int) | (name, _) <- found]
            Map.keys (Map.filter (> 1) copies) `shouldBe` []

        -- Catches a feature dir the scan never finds a module in.
        it "gives every feature a module" $ do
            kernel <- kernelModules
            [feature | feature <- features, feature `notElem` Map.elems kernel]
                `shouldBe` []

        -- Cabal lets a library import only the libraries it lists, so these
        -- three hold the imports to 'allowed'. The scan reads only the feature
        -- dirs: a library no feature names would escape every rule here.
        it "names two libraries per feature, its code and its specs, and no other" $ do
            libraries <- featureStanzas
            sort (map (.name) libraries)
                `shouldBe` sort (map (uncurry libraryName) featureParts)

        it "builds every feature library from its own dir alone" $ do
            libraries <- featureLibraries
            [ (library.name, library.sourceDirs)
              | (library, (feature, part)) <- libraries
              , library.sourceDirs /= [sourceDir feature part]
              ]
                `shouldBe` []

        it "lets every feature library depend only on the libraries it may import" $ do
            libraries <- featureLibraries
            offenders
                [ (library.name, filter (not . mayDepend featurePart) (internalDeps library))
                | (library, featurePart) <- libraries
                ]
                `shouldBe` []

        -- Every feature's specs build on the shared helpers: one above
        -- effects would lift every feature's specs with it.
        it "lets the shared testlib depend on effects alone" $ do
            found <- cabalStanzas
            [ internalDeps library
              | library <- found
              , library.kind == Library
              , library.name == testlib
              ]
                `shouldBe` [["effects"]]

        it "runs every feature's specs in a suite of its own and in unit-test" $ do
            found <- cabalStanzas
            let suites = Map.fromList [(suite.name, suite) | suite <- found, suite.kind == TestSuite]
            ( [ feature
                | feature <- features
                , Map.notMember (featureDir feature <> "-test") suites
                ]
                , [ library
                  | feature <- features
                  , let library = libraryName feature Specs
                  , library `notElem` maybe [] internalDeps (Map.lookup "unit-test" suites)
                  ]
                )
                `shouldBe` ([], [])

    describe "the allowed feature dependencies" $ do
        it "let no feature depend on itself" $
            [feature | feature <- features, Set.member feature (allowed feature)]
                `shouldBe` []

        it "hold no cycle" $
            [ (a, b)
            | a <- features
            , b <- Set.toList (allowed a)
            , Set.member a (allowed b)
            ]
                `shouldBe` []

        it "are transitively closed" $
            [ (a, b, c)
            | a <- features
            , b <- Set.toList (allowed a)
            , c <- Set.toList (allowed b)
            , not (Set.member c (allowed a))
            ]
                `shouldBe` []

    it
        "keeps Principal and Op out of every flow module's imports (law Principal-blind)"
        $ do
            kernel <- kernelModules
            reached <- forEach flowModules $ closure kernel
            offenders (fmap (Set.toList . Set.intersection environment) <$> reached)
                `shouldBe` []

    -- The category and its steps never reach the flows, the run or the
    -- command line, nor the run its protocol: a module imports its own layer
    -- or one below.
    it "keeps every layer's imports at its own layer or below" $ do
        kernel <- kernelModules
        reached <- forEach (Map.keys kernel) $ closure kernel
        offenders
            [ (name, filter (`isIn` higher name) (Set.toList modules))
            | (name, modules) <- reached
            ]
            `shouldBe` []

    -- Law Principal-blind: the kernel has no word for who started a run, in
    -- any file the package builds from, tests and golden files too. The word
    -- is spelled in two halves so this file does not hold it either.
    it "names no principal mode in any of its files" $ do
        dirs <- nubOrd . foldMap (.sourceDirs) <$> cabalStanzas
        files <- (cabalFile :) . concat <$> traverse packageFiles dirs
        sources <- forEach files ByteString.readFile
        [ file
          | (file, source) <- sources
          , ("dele" <> "gated") `ByteString.isInfixOf` ByteString.map toLower source
          ]
            `shouldBe` []

    -- Read, decide in pure code, write: only the effects and "State.Cli.Shell" do
    -- IO or name an effect; the two mains, under @app@, only interpret. The
    -- upgrader runs no effectful shell: its IO is plain, in "Upgrader.Shell".
    it "keeps IO and effects out of every module but the effects' and the shell's" $ do
        kernel <- Map.filter (/= Upgrader) <$> kernelModules
        let decisions = filter (\name -> not (name == shell || isEffects name)) (Map.keys kernel)
        effects <- forEach decisions $ \name -> do
            modules <- Set.toList <$> closure kernel name
            foldMap (filter isEffect) <$> traverse (importsOf kernel) modules
        offenders effects `shouldBe` []

    -- The store's layers (#552): Domain (@State.*@) < Data (pure rows and
    -- their mapping) < @Effects.Store.*@ (IO, SQL only). The store speaks rows:
    -- it reaches no domain module and no Domain<->row mapping, declares no
    -- row type, and only it names SQLite.
    it "keeps every Data module out of the domain's imports" $ do
        kernel <- kernelModules
        let data_ = kernelData kernel
        found <-
            forEach (filter ("State." `isPrefixOf`) (Map.keys kernel)) $
                fmap (filter (`Set.member` data_)) . importsOf kernel
        offenders found `shouldBe` []

    it "keeps the domain and the payload mapping out of the store's reach" $ do
        kernel <- kernelModules
        reached <- forEach (filter isStore (Map.keys kernel)) $ closure kernel
        offenders
            [ (name, filter (`isIn` ["State.", "Data.Payload."]) (Set.toList modules))
            | (name, modules) <- reached
            ]
            `shouldBe` []

    it "declares no row type in the store" $ do
        kernel <- kernelModules
        sources <-
            traverse
                (\(name, feature) -> (name,) . lines <$> readFile (sourceOf feature name))
                (Map.toList (Map.filterWithKey (\name _ -> isStore name) kernel))
        [ (name, declared)
          | (name, source) <- sources
          , declared <- source
          , Just (row : _) <-
                [words <$> (stripPrefix "data " declared <|> stripPrefix "newtype " declared)]
          , "Row" `isSuffixOf` row
          ]
            `shouldBe` []

    it "names SQLite in the store's modules only" $ do
        kernel <- kernelModules
        found <-
            forEach (filter (not . isStore) (Map.keys kernel)) $
                fmap (filter ("Database." `isPrefixOf`)) . importsOf kernel
        offenders found `shouldBe` []

-- | Each item with what the action reads for it.
forEach :: [a] -> (a -> IO b) -> IO [(a, b)]
forEach items look = traverse (\item -> (item,) <$> look item) items

-- | The items that break a law, each with what breaks it.
offenders :: [(a, [b])] -> [(a, [b])]
offenders = filter (not . null . snd)

-- | Whether a module's name starts with one of the prefixes.
isIn :: String -> [String] -> Bool
isIn name = any (`isPrefixOf` name)

{- | The kernel's features, one library and source dir each. A feature imports
its own modules and those of the features 'allowed' names, never another.
'Upgrader' stands apart: it reads a repository, not a run, and shares nothing
with the state kernel's features.
-}
data Feature
    = Category
    | Flows
    | Review
    | Run
    | Protocol
    | Log
    | Effects
    | Cli
    | Upgrader
    deriving stock (Eq, Ord, Show, Enum, Bounded)

features :: [Feature]
features = [minBound .. maxBound]

-- | A feature's source dir, from the package root.
featureDir :: Feature -> FilePath
featureDir = \case
    Category -> "category"
    Flows -> "flows"
    Review -> "review"
    Run -> "run"
    Protocol -> "protocol"
    Log -> "log"
    Effects -> "effects"
    Cli -> "cli"
    Upgrader -> "upgrader"

{- | The features a feature's modules may import, besides its own: every
feature below it, so the table is transitively closed and the features
form a DAG.
-}
allowed :: Feature -> Set Feature
allowed =
    Set.fromList . \case
        Category -> []
        Flows -> [Category]
        Effects -> [Category, Flows]
        Review -> [Category, Flows]
        Run -> [Category, Flows, Review]
        Protocol -> [Category, Flows, Review, Run]
        Log -> [Category, Flows, Review, Run, Protocol, Effects]
        Cli -> [Category, Flows, Review, Run, Protocol, Log, Effects]
        Upgrader -> []

-- | A feature's two libraries: its code, and its specs with their fixtures.
data Part = Code | Specs
    deriving stock (Eq, Ord, Show, Enum, Bounded)

featureParts :: [(Feature, Part)]
featureParts = [(feature, part) | feature <- features, part <- [minBound .. maxBound]]

-- | A feature part's library name.
libraryName :: Feature -> Part -> String
libraryName feature = \case
    Code -> featureDir feature
    Specs -> featureDir feature <> "-testlib"

-- | A feature part's source dir, from the package root.
sourceDir :: Feature -> Part -> FilePath
sourceDir feature = \case
    Code -> featureDir feature
    Specs -> "test/" <> featureDir feature

-- | The feature part a library name names: the inverse of 'libraryName'.
featureNamed :: Map String (Feature, Part)
featureNamed =
    Map.fromList
        [(libraryName feature part, (feature, part)) | (feature, part) <- featureParts]

{- | Whether a feature part's library may list a library: code the code of a
feature 'allowed' names; specs the shared 'testlib' and either part of their
own feature or of one 'allowed' names, so no spec lifts a feature above it.
-}
mayDepend :: (Feature, Part) -> String -> Bool
mayDepend (feature, part) library = case (part, Map.lookup library featureNamed) of
    (Code, Just (other, Code)) -> Set.member other (allowed feature)
    (Code, Just (_, Specs)) -> False
    (Code, Nothing) -> False
    (Specs, Just (other, Code)) -> other == feature || Set.member other (allowed feature)
    (Specs, Just (other, Specs)) -> other == feature || Set.member other (allowed feature)
    (Specs, Nothing) -> library == testlib

-- | The helpers every feature's specs share, in no feature.
testlib :: String
testlib = "testlib"

-- | The package's own libraries a stanza lists, by library name.
internalDeps :: Stanza -> [String]
internalDeps component = mapMaybe (stripPrefix (packageName <> ":")) component.deps

-- | The package; the suite runs from its root, beside its cabal file.
packageName :: String
packageName = "kategory"

cabalFile :: FilePath
cabalFile = packageName <> ".cabal"

{- | Every library stanza but the shared test helpers': two per feature, as
the laws hold.
-}
featureStanzas :: IO [Stanza]
featureStanzas = filter feature <$> cabalStanzas
  where
    feature component = case component.kind of
        Library -> component.name /= testlib
        Executable -> False
        TestSuite -> False
        Common -> False

-- | The feature libraries whose name a feature part has, each with that part.
featureLibraries :: IO [(Stanza, (Feature, Part))]
featureLibraries =
    mapMaybe (\library -> (library,) <$> Map.lookup library.name featureNamed)
        <$> featureStanzas

cabalStanzas :: IO [Stanza]
cabalStanzas = readFile cabalFile >>= either fail pure . stanzas

{- | One stanza of a cabal file: its header and the fields the laws read,
@hs-source-dirs@, @build-depends@ and @import@.
-}
data Stanza = Stanza
    { kind :: StanzaKind
    , name :: String
    , sourceDirs :: [FilePath]
    , deps :: [String]
    -- ^ the package names of @build-depends@, without their bounds
    , imports :: [String]
    -- ^ the @common@ stanzas it imports, by name
    }

-- | The stanzas kategory.cabal holds; the parser fails on any other.
data StanzaKind = Library | Executable | TestSuite | Common
    deriving stock (Eq)

{- | A cabal file's stanzas, in order. A stanza opens at an unindented line
with no colon; an unindented field, such as @name:@, holds none. The laws read
a library's own @build-depends@ only, so the parser fails where a dependency
would escape them unread: the brace form @pkg:{a,b}@, an @if@ block in a
library or common stanza, and a library importing a common stanza that lists
one of the package's own libraries.
-}
stanzas :: String -> Either String [Stanza]
stanzas cabal = do
    parsed <-
        sequenceA
            [ stanza kind (unwords rest) body
            | (header, body) <- blocks (filter content (lines cabal))
            , ':' `notElem` header
            , kind : rest <- [words header]
            ]
    case hiddenDeps parsed of
        [] -> Right parsed
        hidden ->
            Left $
                "a library imports the package's libraries through a common stanza, unread: "
                    <> show hidden
  where
    content line = not (all isSpace line || "--" `isPrefixOf` dropWhile isSpace line)

{- | Each library that imports a common stanza listing one of the package's
own libraries, with that stanza.
-}
hiddenDeps :: [Stanza] -> [(String, String)]
hiddenDeps parsed =
    [ (library.name, common.name)
    | library <- parsed
    , library.kind == Library
    , common <- parsed
    , common.kind == Common
    , common.name `elem` library.imports
    , not (null (internalDeps common))
    ]

stanza :: String -> String -> [String] -> Either String Stanza
stanza header name body = do
    kind <- stanzaKind header
    unconditional kind
    deps <- packageNames (field "build-depends")
    pure
        Stanza
            { kind
            , name
            , sourceDirs = words (field "hs-source-dirs")
            , deps
            , imports = words (map (\c -> if c == ',' then ' ' else c) (field "import"))
            }
  where
    unconditional = \case
        Library -> noConditional
        Common -> noConditional
        Executable -> Right ()
        TestSuite -> Right ()
    noConditional
        | any (\line -> take 1 (words line) `elem` [["if"], ["elif"], ["else"]]) body =
            Left
                ("an if block in stanza " <> name <> ", whose build-depends the laws do not read")
        | otherwise = Right ()
    -- Each field starts at the body's least indent; its value runs on over
    -- the lines indented deeper.
    fields = blocks (map (drop leastIndent) body)
    leastIndent = minimum . map (length . takeWhile isSpace) $ body
    field key =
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

-- | The package names of a @build-depends@ value.
packageNames :: String -> Either String [String]
packageNames value
    | '{' `elem` value = Left ("build-depends in the brace form, unread: " <> value)
    | otherwise = Right . mapMaybe (listToMaybe . words) . commaSeparated $ value
  where
    commaSeparated = map Text.unpack . Text.splitOn "," . Text.pack

-- | Each unindented line with the indented lines below it.
blocks :: [String] -> [(String, [String])]
blocks = unfoldr (fmap block . uncons)
  where
    block (first, rest) =
        let (body, next) = span (" " `isPrefixOf`) rest
         in ((first, body), next)

-- | Every kernel library module with the feature whose dir holds it, duplicates kept.
scan :: IO [(String, Feature)]
scan = concat <$> traverse inFeature features
  where
    inFeature feature =
        map (,feature) . mapMaybe (moduleOf feature)
            <$> packageFiles (featureDir feature)

-- | The one definition of a kernel module: each library module and its feature.
kernelModules :: IO (Map String Feature)
kernelModules = Map.fromList <$> scan

{- | The kernel's own @Data.*@ modules: the prefix alone would take a
library's, such as @Data.Text@, for the kernel's.
-}
kernelData :: Map String Feature -> Set String
kernelData = Set.filter ("Data." `isPrefixOf`) . Map.keysSet

-- | The modules a flow is built from; none may know who runs it.
flowModules :: [String]
flowModules =
    [ "State.Category.Flow"
    , "State.Category.Fuel"
    , "State.Category.Graph"
    , "State.Category.Path"
    , "State.Category.Step"
    , "State.Category.Ty"
    , "State.Flow.Block"
    , "State.Flow.Combinator"
    , "State.Flow.Role.Engineer"
    , "State.Flow.Role.TenX"
    ]

{- | The kernel's layers, lowest first, each a set of module prefixes: the
category and its steps; the flows built from them, the roles that lead them
and the step table; the run's log and fold; the store's rows; the protocol a
run speaks to its agents; and the command line. Only kernel modules meet
these prefixes, so @Data.@ names the kernel's own.
-}
layers :: [[String]]
layers =
    [ ["State.Category.", "State.Step."]
    , ["State.Flow.", "State.Role", "State.Table"]
    , ["State.Run."]
    , ["Data."]
    , ["State.Protocol."]
    , ["State.Cli."]
    ]

-- | The prefixes of the layers above a module's own; none for a module in no layer.
higher :: String -> [String]
higher name = concat . drop 1 . dropWhile (not . isIn name) $ layers

-- | The modules that define or re-export 'State.Run.Ask.Principal' and 'State.Run.Ask.Op'.
environment :: Set String
environment = Set.fromList ["State.Run.Ask", "State.Run.Event"]

-- | A kernel module and every kernel module it imports, directly or not.
closure :: Map String Feature -> String -> IO (Set String)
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
importsOf :: Map String Feature -> String -> IO [String]
importsOf kernel name = case Map.lookup name kernel of
    Just feature -> imports feature name
    Nothing -> fail ("no feature dir holds " <> name)

-- | Every module a kernel module's source imports.
imports :: Feature -> String -> IO [String]
imports feature name = mapMaybe imported . lines <$> readFile (sourceOf feature name)
  where
    imported line = case words <$> stripPrefix "import " line of
        Just ("qualified" : target : _) -> Just target
        Just (target : _) -> Just target
        _ -> Nothing

-- | A module's source file; the suite runs from the package root.
sourceOf :: Feature -> String -> FilePath
sourceOf feature name = featureDir feature <> "/" <> map slash name <> ".hs"
  where
    slash = \case
        '.' -> '/'
        c -> c

-- | The store: the only modules that speak SQL.
isStore :: String -> Bool
isStore = isPrefixOf "Effects.Store."

-- | The effect shell, one module.
shell :: String
shell = "State.Cli.Shell"

-- | The effects, each with its IO interpreter.
isEffects :: String -> Bool
isEffects = isPrefixOf "Effects."

-- | A library module that runs effects: files, processes, the environment, exceptions, sockets and HTTP serving, effectful.
isEffect :: String -> Bool
isEffect name =
    isIn
        name
        [ "Effectful"
        , "System.IO"
        , "System.Timeout"
        , "System.Process"
        , "System.Directory"
        , "System.Environment"
        , "System.Exit"
        , "Control.Exception"
        , "GHC.IO"
        , "Data.Text.IO"
        , "Database."
        , "Network.Wai"
        , "Network.Socket"
        ]

-- | The module a source file under a feature's dir defines; none for a file not @.hs@.
moduleOf :: Feature -> FilePath -> Maybe String
moduleOf feature file = do
    relative <- stripPrefix (featureDir feature <> "/") file
    stem <- reverse <$> stripPrefix "sh." (reverse relative)
    pure (map dot stem)
  where
    dot = \case
        '/' -> '.'
        c -> c
