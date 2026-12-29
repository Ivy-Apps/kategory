-- | Checks on how the kernel's modules import each other, and the words its files use.
module App.ArchitectureSpec (spec) where

import Control.Applicative ((<|>))
import Control.Monad (filterM, guard)
import Data.ByteString.Char8 qualified as ByteString
import Data.Char (isSpace, isUpper, toLower)
import Data.Foldable (traverse_)
import Data.List (isPrefixOf, isSuffixOf, nub, sort, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Shared.Testlib.Files (packageFiles)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "kernel architecture" $ do
    describe "features" $ do
        -- GHC builds the first copy it finds on hs-source-dirs and ignores the
        -- other, so a module in two feature dirs would build silently.
        it "puts every module in one feature dir only" $ do
            found <- scan
            Map.keys
                (Map.filter (> 1) (Map.fromListWith (+) [(name, 1 :: Int) | (name, _) <- found]))
                `shouldBe` []

        -- Catches a feature dir the scan never finds a module in.
        it "gives every feature a module" $ do
            found <- traverse ((\dir -> (dir,) <$> modulesOf dir) . featureDir) libraries
            [dir | (dir, []) <- found] `shouldBe` []

        -- Cabal lets a library import only the libraries it lists, so these
        -- three hold the imports to 'allowed'. The scan reads only the feature
        -- dirs: a library no feature names would escape every rule here.
        it "names two libraries per feature, its code and its specs, and no other" $ do
            stanzas' <- featureStanzas
            helped <- filterM (holds "testlib") libraries
            tested <- filterM (holds "tests") libraries
            ( sort (map (.name) stanzas')
                , [featureDir library | library <- libraries, library `notElem` tested]
                )
                `shouldBe` ( sort . map libraryName $
                                map Code libraries <> map Testlib helped <> map Specs tested
                           , untested
                           )

        it "builds every feature library from its own dir alone" $ do
            found <- featureLibraries
            [ (library.name, library.sourceDirs)
              | (library, part) <- found
              , library.sourceDirs /= sourceDirsOf part
              ]
                `shouldBe` []

        it "lets every feature library depend only on the libraries it may import" $ do
            found <- featureLibraries
            sort
                [ (library.name, sort outside)
                | (library, part) <- found
                , let outside = filter (not . mayDepend part) (internalDeps library)
                , not (null outside)
                ]
                `shouldBe` liftedSpecs

        -- Every feature's specs build on the shared helpers: one above
        -- @shared@ would lift every feature's specs with it.
        it "lets the shared testlib depend on effects alone" $ do
            found <- cabalStanzas
            [ internalDeps library
              | library <- found
              , library.kind == Library
              , library.name == testlib
              ]
                `shouldBe` [["shared"]]

        it "runs every feature's specs in a suite of its own and in unit-test" $ do
            found <- cabalStanzas
            tested <- filterM (holds "tests") libraries
            let suites = Map.fromList [(suite.name, suite) | suite <- found, suite.kind == TestSuite]
            ( [ featureDir library
                | library <- tested
                , Map.notMember (folderName library <> "-test") suites
                ]
                , [ library
                  | library <- map (libraryName . Specs) tested
                  , library `notElem` maybe [] internalDeps (Map.lookup "unit-test" suites)
                  ]
                )
                `shouldBe` ([], [])

    describe "the allowed feature dependencies" $ do
        it "let no feature depend on itself" $
            [library | library <- libraries, Set.member library (allowed library)]
                `shouldBe` []

        it "hold no cycle" $
            [ (a, b)
            | a <- libraries
            , b <- Set.toList (allowed a)
            , Set.member a (allowed b)
            ]
                `shouldBe` []

        it "are transitively closed" $
            [ (a, b, c)
            | a <- libraries
            , b <- Set.toList (allowed a)
            , c <- Set.toList (allowed b)
            , not (Set.member c (allowed a))
            ]
                `shouldBe` []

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

    -- The category and its steps never reach the flows, the run or the
    -- command line, nor the run its protocol: a module reaches its own layer
    -- and those 'mayReach' lists. The upgrader's mains are of its layer.
    it "keeps every layer's imports at its own layer or below" $ do
        kernel <- kernelModules
        reached <-
            traverse
                (\(name, found) -> (name,found.layer,) . Set.toList <$> closure kernel name)
                (Map.toList kernel)
        mains <- traverse (\main -> (main,Upgrader,) <$> importsIn main) upgraderMains
        [ (name, upward)
          | (name, layer, modules) <- reached <> mains
          , let upward = inLayers (`notElem` layer : mayReach layer) kernel modules
          , not (null upward)
          ]
            `shouldBe` []

    -- Law Principal-blind: the kernel has no word for who started a run, in
    -- any file the package builds from, tests and golden files too. The word
    -- is spelled in two halves so this file does not hold it either.
    it "names no principal mode in any of its files" $ do
        dirs <- ("golden" :) . foldMap (.sourceDirs) <$> cabalStanzas
        -- A feature's dir holds its specs' dir, so a file is found twice.
        files <-
            Set.toList . Set.fromList . (cabalFile :) . concat
                <$> traverse packageFiles (nub dirs)
        sources <- traverse (\file -> (file,) <$> ByteString.readFile file) files
        [ file
          | (file, source) <- sources
          , ("dele" <> "gated") `ByteString.isInfixOf` ByteString.map toLower source
          ]
            `shouldBe` []

    -- Read, decide in pure code, write: only the effects, "App.Shell", its modules
    -- and the workflows that run effects do IO or name an effect; the mains, under
    -- @app/mains@, only interpret. Each such workflow is named, as the other
    -- workflows are pure; Deslop keeps raw IO out of them all. The
    -- upgrader and rules-check run no effectful shell: their IO is plain, in
    -- "App.Upgrader.Shell", "App.RulesCheck.Shell" and "App.Cli".
    it "keeps IO and effects out of every module but the effects' and the shell's" $ do
        kernel <- kernelModules
        shells <-
            named
                kernel
                [ "App.Shell"
                , "App.Shell."
                , "Processes.Chief.Workflows.AtWork"
                , "Processes.Chief.Workflows.ChiefArchive"
                , "Processes.Chief.Workflows.ChiefMerge"
                , "Processes.Chief.Workflows.ChiefStart"
                , "Processes.Chief.Workflows.CloseIssue"
                , "Processes.Chief.Workflows.Failing"
                , "Processes.Chief.Workflows.GitHub"
                , "Processes.Chief.Workflows.ReadNow"
                , "Processes.Chief.Workflows.Runs"
                , "Processes.Handbacks.Workflows.Verdicts"
                , "Processes.Hooks.Workflows.Slot"
                , "Processes.Hooks.Workflows.Telling"
                , "Processes.Poster.Workflows.Posting"
                ]
        -- Pure modules of a layer that may do IO.
        judges <-
            named
                kernel
                [ "App.RulesCheck.Alive"
                , "App.RulesCheck.Book"
                , "App.RulesCheck.Faults"
                , "App.RulesCheck.Samples"
                ]
        let decisions =
                Map.keys (Map.filter (not . doesIO . (.layer)) (Map.withoutKeys kernel shells))
                    <> Set.toList judges
        reached <-
            traverse (\name -> (name,) . Set.toList <$> closure kernel name) decisions
        effects <-
            traverse
                ( \(name, modules) ->
                    (name,) . foldMap (filter isEffect) <$> traverse (importsOf kernel) modules
                )
                reached
        effectful <-
            traverse
                (\name -> (name,) . filter ("Effectful" `isPrefixOf`) <$> importsOf kernel name)
                (inLayers (== Upgrader) kernel (Map.keys kernel))
        [found | found@(_, _ : _) <- effects <> effectful] `shouldBe` []

    -- The store's layers (#552): the domain < the rows and their mapping < the
    -- store (IO, SQL only). The store speaks rows: it reaches no domain module
    -- and no Domain<->row mapping, declares no row type, and only it names
    -- SQLite.
    it "keeps every Data module out of the domain's imports" $ do
        kernel <- kernelModules
        found <-
            traverse
                (\name -> (name,) . inLayers isData kernel <$> importsOf kernel name)
                (inLayers isDomain kernel (Map.keys kernel))
        [bad | bad@(_, _ : _) <- found] `shouldBe` []

    it "keeps the domain and the payload mapping out of the store's reach" $ do
        kernel <- kernelModules
        reached <-
            traverse
                (\name -> (name,) . Set.toList <$> closure kernel name)
                (inLayers (== Store) kernel (Map.keys kernel))
        [ (name, bad)
          | (name, modules) <- reached
          , let bad = inLayers (\layer -> isDomain layer || layer == Payload) kernel modules
          , not (null bad)
          ]
            `shouldBe` []

    it "declares no row type in the store" $ do
        kernel <- kernelModules
        sources <-
            traverse
                (fmap lines . readFile . (.file))
                (Map.filter ((== Store) . (.layer)) kernel)
        [ (name, declared)
          | (name, source) <- Map.toList sources
          , declared <- source
          , Just (row : _) <-
                [words <$> (stripPrefix "data " declared <|> stripPrefix "newtype " declared)]
          , "Row" `isSuffixOf` row
          ]
            `shouldBe` []

    it "names SQLite in the store's modules only" $ do
        kernel <- kernelModules
        found <-
            traverse
                (\name -> (name,) . filter ("Database." `isPrefixOf`) <$> importsOf kernel name)
                (inLayers (/= Store) kernel (Map.keys kernel))
        [bad | bad@(_, _ : _) <- found] `shouldBe` []

{- | The libraries of the kernel's code, one per feature. Each imports only
those named before it.
-}
data Library
    = Shared
    | Engine
    | Delivery
    | Feedback
    | Gaps
    | Notes
    | Planning
    | Questions
    | Requirements
    | ReviewFacts
    | Roadmap
    | Usage
    | Workgraph
    | Architect
    | Blocks
    | ChiefFlow
    | Engineer
    | ReviewFlow
    | Tenx
    | UpgraderFlow
    | Autonomous
    | ChiefStored
    | HandbacksStored
    | HandoverStored
    | HooksStored
    | RoadmapCommands
    | RoadmapStart
    | RoadmapWatch
    | Run
    | Handover
    | Handbacks
    | Hooks
    | StepRules
    | Chief
    | Poster
    | App
    deriving stock (Eq, Ord, Show, Enum, Bounded)

libraries :: [Library]
libraries = [minBound .. maxBound]

-- | The source dir a library builds from, from the package root: its feature's.
featureDir :: Library -> FilePath
featureDir = \case
    Shared -> "shared"
    Engine -> "engine"
    Delivery -> "features/facts/delivery"
    Feedback -> "features/facts/feedback"
    Gaps -> "features/facts/gaps"
    Notes -> "features/facts/notes"
    Planning -> "features/facts/planning"
    Questions -> "features/facts/questions"
    Requirements -> "features/facts/requirements"
    ReviewFacts -> "features/facts/review"
    Roadmap -> "features/facts/roadmap"
    Usage -> "features/facts/usage"
    Workgraph -> "features/facts/workgraph"
    Architect -> "features/flows/architect"
    Blocks -> "features/flows/blocks"
    ChiefFlow -> "features/flows/chief"
    Engineer -> "features/flows/engineer"
    ReviewFlow -> "features/flows/review"
    Tenx -> "features/flows/tenx"
    UpgraderFlow -> "features/flows/upgrader"
    Autonomous -> "features/processes/autonomous"
    ChiefStored -> "features/processes/chief/stored"
    HandbacksStored -> "features/processes/handbacks/stored"
    HandoverStored -> "features/processes/handover/stored"
    HooksStored -> "features/processes/hooks/stored"
    RoadmapCommands -> "features/processes/roadmap-commands"
    RoadmapStart -> "features/processes/roadmap-start"
    RoadmapWatch -> "features/processes/roadmap-watch"
    Run -> "run"
    Handover -> "features/processes/handover"
    Handbacks -> "features/processes/handbacks"
    Hooks -> "features/processes/hooks"
    StepRules -> "features/processes/steps"
    Chief -> "features/processes/chief"
    Poster -> "features/processes/poster"
    App -> "app"

{- | The libraries a library may import: every one below it, so the table is
transitively closed and the libraries form a DAG.
-}
allowed :: Library -> Set Library
allowed =
    Set.fromList . \case
        Shared -> []
        Engine -> [Shared]
        Delivery -> core
        Feedback -> core
        Gaps -> core
        Notes -> core
        Planning -> core
        Questions -> core
        Requirements -> core
        ReviewFacts -> core
        Roadmap -> core
        Usage -> core
        Workgraph -> core
        Blocks -> inBlocks
        ChiefFlow -> inFlow
        Engineer -> inFlow
        ReviewFlow -> inFlow
        UpgraderFlow -> inFlow
        Architect -> Engineer : inFlow
        Tenx -> Engineer : inFlow
        Autonomous -> core
        ChiefStored -> Questions : core
        HandbacksStored -> core
        HandoverStored -> core
        HooksStored -> HandbacksStored : HandoverStored : ReviewFacts : core
        RoadmapCommands -> Roadmap : core
        RoadmapStart -> Roadmap : core
        RoadmapWatch -> Roadmap : core
        Run -> before Run
        Handover -> before Handover
        Handbacks -> before Handover
        Hooks -> before Hooks
        StepRules -> before StepRules
        Chief -> before Chief
        Poster -> before Handover
        App -> before App
  where
    before library = takeWhile (/= library) libraries
    core = [Shared, Engine]
    inBlocks = [Delivery, Planning, ReviewFacts, Workgraph] <> core
    inFlow = Blocks : inBlocks

{- | The features with no specs of their own. Specs of other features cover
them: a flow's and a step's those of @engine@ and @run@, a stored type's those
of its process or of @run@.
-}
untested :: [FilePath]
untested =
    [ "features/facts/feedback"
    , "features/flows/architect"
    , "features/flows/chief"
    , "features/flows/review"
    , "features/processes/chief/stored"
    , "features/processes/handbacks/stored"
    , "features/processes/handover/stored"
    , "features/processes/hooks/stored"
    ]

{- | The test libraries that build on code above their feature, each with what
lifts it. The specs came to the feature they test from a layer that lay above
all they use. A row only goes: write no new one.
-}
liftedSpecs :: [(String, [String])]
liftedSpecs =
    [ -- Whole flows and logged runs drive the graph, the plan and the store.

        ( "engine-tests"
        ,
            [ "app"
            , "facts-delivery"
            , "facts-feedback"
            , "facts-gaps"
            , "facts-gaps-testlib"
            , "facts-notes"
            , "facts-notes-testlib"
            , "facts-planning"
            , "facts-questions"
            , "facts-review"
            , "facts-review-testlib"
            , "facts-workgraph"
            , "facts-workgraph-testlib"
            , "flows-architect"
            , "flows-blocks"
            , "flows-blocks-testlib"
            , "flows-engineer"
            , "flows-tenx"
            , "run"
            , "run-testlib"
            ]
        )
    , -- Gaps are read off a folded run.
      ("facts-gaps-tests", ["run", "run-testlib"])
    , -- A stopgap is read off a folded run.
      ("facts-notes-tests", ["run", "run-testlib"])
    , -- The blocks are tried in the engineer's flow and the step table.
      ("flows-blocks-tests", ["flows-engineer", "run"])
    , -- The flow is held against the registry's engineer.
      ("flows-tenx-tests", ["run"])
    , -- Logged runs are stored and projected by the app.
      ("run-testlib", ["app"])
    , -- A run is read back through the store, and led through the app's advice.
      ("run-tests", ["app"])
    ]

-- | What a library of the package holds: code, a feature's test helpers or its specs.
data Part = Code Library | Testlib Library | Specs Library

-- | A part's library name.
libraryName :: Part -> String
libraryName = \case
    Code library -> folderName library
    Testlib library -> folderName library <> "-testlib"
    Specs library -> folderName library <> "-tests"

-- | A feature's dir as the cabal file's names spell it: @facts-gaps@.
folderName :: Library -> String
folderName library = map dash (fromMaybe dir (stripPrefix "features/" dir))
  where
    dir = featureDir library
    dash = \case
        '/' -> '-'
        c -> c

-- | A part's source dirs, from the package root.
sourceDirsOf :: Part -> [FilePath]
sourceDirsOf = \case
    Code library -> [featureDir library]
    Testlib library -> [featureDir library <> "/testlib"]
    Specs library -> [featureDir library <> "/tests"]

-- | Whether a feature's dir has files in a folder of its own, such as @tests@.
holds :: FilePath -> Library -> IO Bool
holds folder library =
    any ((dir <> "/" <> folder <> "/") `isPrefixOf`)
        <$> packageFiles dir
  where
    dir = featureDir library

-- | The part a library name names: the inverse of 'libraryName'.
partNamed :: Map String Part
partNamed =
    Map.fromList
        [ (libraryName part, part)
        | library <- libraries
        , part <- [Code library, Testlib library, Specs library]
        ]

{- | Whether a part's library may list a library: code the code 'allowed'
names; helpers and specs the shared 'testlib', and the code and the helpers of
their own library or of one 'allowed' names, so no spec lifts a feature above
it. Nothing lists a spec.
-}
mayDepend :: Part -> String -> Bool
mayDepend part library = case (part, Map.lookup library partNamed) of
    (_, Just (Specs _)) -> False
    (Code own, Just (Code other)) -> Set.member other (allowed own)
    (Code _, Just (Testlib _)) -> False
    (Code _, Nothing) -> False
    (Testlib own, other) -> testsMay own other
    (Specs own, other) -> testsMay own other
  where
    testsMay own = \case
        Just (Code other) -> own == other || Set.member other (allowed own)
        Just (Testlib other) -> own == other || Set.member other (allowed own)
        Just (Specs _) -> False
        Nothing -> library == testlib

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

{- | Every library stanza but the shared test helpers': the features' code, helpers
and specs.
-}
featureStanzas :: IO [Stanza]
featureStanzas = filter feature <$> cabalStanzas
  where
    feature component = case component.kind of
        Library -> component.name /= testlib
        Executable -> False
        TestSuite -> False
        Common -> False

-- | The libraries whose name a part has, each with that part.
featureLibraries :: IO [(Stanza, Part)]
featureLibraries =
    mapMaybe (\library -> (library,) <$> Map.lookup library.name partNamed)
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
    case [ (library.name, common.name)
         | library <- parsed
         , library.kind == Library
         , common <- parsed
         , common.kind == Common
         , common.name `elem` library.imports
         , not (null (internalDeps common))
         ] of
        [] -> Right parsed
        hidden ->
            Left
                ( "a library imports the package's libraries through a common stanza, unread: "
                    <> show hidden
                )
  where
    content line = not (all isSpace line || "--" `isPrefixOf` dropWhile isSpace line)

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
    fields = blocks (map (drop (minimum (map (length . takeWhile isSpace) body))) body)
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
    | otherwise = Right (mapMaybe (listToMaybe . words) (commaSeparated value))
  where
    commaSeparated text = case break (== ',') text of
        (item, _ : rest) -> item : commaSeparated rest
        (item, []) -> [item]

-- | Each unindented line with the indented lines below it.
blocks :: [String] -> [(String, [String])]
blocks = \case
    [] -> []
    first : rest ->
        let (body, next) = span (" " `isPrefixOf`) rest
         in (first, body) : blocks next

-- | Every kernel library module with its source file, duplicates kept.
scan :: IO [(String, FilePath)]
scan = concat <$> traverse (modulesOf . featureDir) libraries

{- | The modules of a feature's dir with their files. Its lower-case folders,
such as @tests@ and @stored@, are source dirs of their own.
-}
modulesOf :: FilePath -> IO [(String, FilePath)]
modulesOf dir =
    mapMaybe (\file -> (,file) <$> moduleOf dir file)
        <$> packageFiles dir

-- | A kernel module: its source file, from the package root, and its layer.
data Module = Module {file :: FilePath, layer :: Layer}

{- | The one definition of a kernel module: each library module, by name. It
fails on a module that is not in one list of 'inLayer', and on an entry there
that matches none, so no module slips past the laws that read the layers.
-}
kernelModules :: IO (Map String Module)
kernelModules = do
    files <- Map.fromList <$> scan
    traverse_ (named files . inLayer) layers
    Map.traverseWithKey place files
  where
    place name file = case filter (any (`matches` name) . inLayer) layers of
        [layer] -> pure Module {file, layer}
        found -> fail (name <> " must be in one list of inLayer, but is in " <> show found)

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

{- | The modules that define or re-export 'Engine.Run.Stored.Principal.Principal'
and 'Engine.Run.Stored.Principal.Op', and every module on who answers a run's
questions.
-}
environmentModules :: [String]
environmentModules =
    [ "Engine.Run.Stored.Principal"
    , "Facts.Questions."
    , "Run.Event"
    ]

{- | What a module was before the kernel was split by feature: its old library,
cut where a law cuts finer. 'mayReach' holds the walls between them.
-}
data Layer
    = -- | how saved values are spelled: neither domain nor data, so the store may reach it
      Words
    | -- | the category, and the words every module but the store's may use
      Core
    | -- | the steps, and small stored types a flow or a run names
      Steps
    | -- | the flows built from the steps, the roles that lead them and the step table
      FlowTerms
    | -- | a run's id
      RunId
    | -- | the review
      Review
    | -- | the run's log and fold
      RunLog
    | -- | the store's rows
      Rows
    | -- | what maps the domain to rows
      Payload
    | -- | the only modules that speak SQL
      Store
    | -- | what a command asks of the store
      StoreQuery
    | -- | the log, over the store
      LogEffect
    | -- | what a run speaks to its agents
      Protocol
    | -- | the effects every command shares, each with its real code in @Impl@
      Effects
    | -- | the effects that speak the words of the commands, and the workflows that name an effect
      CommandEffects
    | -- | the command line
      Commands
    | -- | the commands of the upgrader and rules-check, which read a repository: they may reach flow terms, and reach no run
      Upgrader
    deriving stock (Eq, Show, Enum, Bounded)

layers :: [Layer]
layers = [minBound .. maxBound]

{- | The other layers a layer's modules may reach. It holds every wall that stood
between the libraries the kernel had before it was split by feature. The
libraries of now join many of those, so Cabal holds only some, and a row of
Deslop's baseline lets its module through.
-}
mayReach :: Layer -> [Layer]
mayReach = \case
    Words -> []
    Core -> [Words]
    Steps -> [Words, Core]
    FlowTerms -> [Words, Core, Steps]
    RunId -> [Words, Core, Steps, FlowTerms]
    Review -> flows
    RunLog -> Review : flows
    Rows -> Payload : run
    Payload -> Rows : run
    Store -> Rows : Payload : Effects : run
    StoreQuery -> Protocol : run
    LogEffect -> [Rows, Payload, Store, StoreQuery, Protocol, Effects] <> run
    Protocol -> run
    Effects -> flows
    CommandEffects -> allButUpgrader
    Commands -> allButUpgrader
    Upgrader -> [Words, Core, Steps, FlowTerms]
  where
    flows = [Words, Core, Steps, FlowTerms, RunId]
    run = Review : RunLog : flows
    allButUpgrader = filter (/= Upgrader) layers

{- | The mains of the 'Upgrader' layer's commands. Their library holds the whole
kernel, so Cabal keeps none of it from them.
-}
upgraderMains :: [FilePath]
upgraderMains =
    [ "app/mains/adr-check/Main.hs"
    , "app/mains/rules-check/Main.hs"
    , "app/mains/upgrader-detect/Main.hs"
    , "app/mains/upgrader-scrub/Main.hs"
    ]

-- | The names whose layer passes.
inLayers :: (Layer -> Bool) -> Map String Module -> [String] -> [String]
inLayers passes kernel = filter (any (passes . (.layer)) . (`Map.lookup` kernel))

isDomain :: Layer -> Bool
isDomain = \case
    Words -> False
    Core -> True
    Steps -> True
    FlowTerms -> True
    RunId -> True
    Review -> True
    RunLog -> True
    Rows -> False
    Payload -> False
    Store -> False
    StoreQuery -> True
    LogEffect -> False
    Protocol -> True
    Effects -> False
    CommandEffects -> False
    Commands -> True
    Upgrader -> False

isData :: Layer -> Bool
isData = \case
    Words -> False
    Core -> False
    Steps -> False
    FlowTerms -> False
    RunId -> False
    Review -> False
    RunLog -> False
    Rows -> True
    Payload -> True
    Store -> False
    StoreQuery -> False
    LogEffect -> False
    Protocol -> False
    Effects -> False
    CommandEffects -> False
    Commands -> False
    Upgrader -> False

-- | The layers that may do IO.
doesIO :: Layer -> Bool
doesIO = \case
    Words -> False
    Core -> False
    Steps -> False
    FlowTerms -> False
    RunId -> False
    Review -> False
    RunLog -> False
    Rows -> False
    Payload -> False
    Store -> True
    StoreQuery -> False
    LogEffect -> True
    Protocol -> False
    Effects -> True
    CommandEffects -> True
    Commands -> False
    Upgrader -> True

-- | A layer's modules, as 'matches' reads them.
inLayer :: Layer -> [String]
inLayer = \case
    Words -> ["Shared.Stored.Words"]
    Core ->
        [ "Engine.Graph.Compact"
        , "Engine.Graph.Effect"
        , "Engine.Graph.Flow"
        , "Engine.Graph.Graph"
        , "Engine.Graph.Meter"
        , "Engine.Graph.Path"
        , "Engine.Graph.Step"
        , "Engine.Graph.Ty"
        , "Engine.Store.Path"
        , "Shared.Console"
        , "Shared.FixLine"
        , "Shared.Json"
        , "Shared.Layout"
        , "Shared.List"
        , "Shared.Repaired"
        , "Shared.ShellCommand"
        , "Shared.Show"
        , "Shared.Stored.FlowName"
        , "Shared.Stored.Fuel"
        ]
    Steps ->
        [ "Engine.Graph.Stored."
        , "Facts.Delivery.Api"
        , "Facts.Delivery.Data.Derived.Readiness"
        , "Facts.Delivery.Data.Stored.Step.Ship"
        , "Facts.Delivery.Logic.Evolve"
        , "Facts.Planning."
        , "Facts.Requirements.Data.Stored.Requirement"
        , "Facts.Review.Data.Stored.BodyKind"
        , "Facts.Review.Data.Stored.Reviewer"
        , "Facts.Review.Data.Stored.Step."
        , "Facts.Review.Data.Stored.Tier"
        , "Facts.Workgraph.Data.Stored.Step."
        , "Facts.Workgraph.Data.Stored.TaskState"
        , "Run.Catalog"
        , "Shared.Github.GraphQl"
        , "Shared.Stored.Artifact"
        , "Shared.Stored.LineCounts"
        , "Shared.Stored.Login"
        , "Shared.Stored.MergedTree"
        , "Shared.Stored.PrSource"
        , "Shared.Stored.RequirementId"
        , "Shared.Stored.StepArtifact"
        , "Shared.Stored.Problem"
        ]
    FlowTerms ->
        [ "Engine.Graph.Combinator"
        , "Engine.Run.Rung"
        , "Facts.Review.Logic.Roles"
        , "Flows."
        , "Run.Role"
        , "Run.Table"
        ]
    RunId ->
        [ "Shared.Stored.Field"
        , "Shared.Stored.Id"
        ]
    Review ->
        [ "Engine.Run.Stored.Concern"
        , "Facts.Review.Data.Derived.PostPlan"
        , "Facts.Review.Data.Derived.ReviewLog"
        , "Facts.Review.Data.Derived.ReviewView"
        , "Facts.Review.Data.Derived.Verification"
        , "Facts.Review.Data.Stored.Cause"
        , "Facts.Review.Data.Stored.Conversation"
        , "Facts.Review.Data.Stored.Finding"
        , "Facts.Review.Data.Stored.Raise"
        , "Facts.Review.Data.Stored.Repair"
        , "Facts.Review.Data.Stored.Shard"
        , "Facts.Review.Data.Stored.Slot"
        , "Facts.Review.Data.Stored.Source"
        , "Facts.Review.Data.Stored.Verification"
        , "Facts.Review.Logic.Adr"
        , "Facts.Review.Logic.Cause"
        , "Facts.Review.Logic.Clamp"
        , "Facts.Review.Logic.Conversation"
        , "Facts.Review.Logic.DiffLines"
        , "Facts.Review.Logic.Fence"
        , "Facts.Review.Logic.Fingerprint"
        , "Facts.Review.Logic.Gather"
        , "Facts.Review.Logic.Handback"
        , "Facts.Review.Logic.Log"
        , "Facts.Review.Logic.Noise"
        , "Facts.Review.Logic.Place"
        , "Facts.Review.Logic.Post"
        , "Facts.Review.Logic.Seed"
        , "Facts.Review.Logic.Skip"
        , "Facts.Review.Logic.TestCode"
        , "Facts.Review.Logic.Verification"
        , "Facts.Review.View.Decision"
        , "Facts.Review.View.FixLines"
        , "Facts.Review.View.Github"
        , "Facts.Review.View.Packet"
        , "Facts.Review.View.PostPlan"
        , "Facts.Review.View.Render"
        , "Shared.Stored.FilePath"
        , "Shared.Stored.GitTree"
        , "Shared.Stored.Quote"
        ]
    RunLog ->
        [ "App.ReviewReport"
        , "Engine.Plan.Work"
        , "Engine.Run.Codec"
        , "Engine.Run.Deadline"
        , "Engine.Run.Stored.Child"
        , "Engine.Run.Stored.Event"
        , "Engine.Run.Stored.Principal"
        , "Engine.Run.Stored.Span"
        , "Engine.Run.Stored.Weight"
        , "Facts.Feedback.Api"
        , "Facts.Feedback.Data.Stored.Codec"
        , "Facts.Feedback.Data.Stored.Event"
        , "Facts.Feedback.Data.Stored.Feedback"
        , "Facts.Feedback.View.Command"
        , "Facts.Gaps.Api"
        , "Facts.Gaps.Data.Derived."
        , "Facts.Gaps.Data.Stored.Codec"
        , "Facts.Gaps.Data.Stored.Event"
        , "Facts.Gaps.Data.Stored.Gap"
        , "Facts.Gaps.Logic."
        , "Facts.Gaps.View.Command"
        , "Facts.Gaps.View.FixLines"
        , "Facts.Gaps.View.Lines"
        , "Facts.Gaps.View.Refusal"
        , "Facts.Notes.Api"
        , "Facts.Notes.Data.Derived.State"
        , "Facts.Notes.Data.Stored.Codec"
        , "Facts.Notes.Data.Stored.Event"
        , "Facts.Notes.Data.Stored.Instruction"
        , "Facts.Notes.Data.Stored.Stopgap"
        , "Facts.Notes.Logic."
        , "Facts.Notes.View.Command"
        , "Facts.Notes.View.Lines"
        , "Facts.Notes.View.Refusal"
        , "Facts.Questions.Api"
        , "Facts.Questions.Data.Derived."
        , "Facts.Questions.Data.Stored.Asking"
        , "Facts.Questions.Data.Stored.Codec"
        , "Facts.Questions.Data.Stored.Decider"
        , "Facts.Questions.Data.Stored.Event"
        , "Facts.Questions.Data.Stored.Need"
        , "Facts.Questions.Data.Stored.Question"
        , "Facts.Questions.Logic."
        , "Facts.Questions.View.Asked"
        , "Facts.Questions.View.Command"
        , "Facts.Questions.View.Lines"
        , "Facts.Questions.View.Proof"
        , "Facts.Questions.View.Refusal"
        , "Facts.Requirements.Api"
        , "Facts.Requirements.Data.Derived.Judged"
        , "Facts.Requirements.Data.Derived.State"
        , "Facts.Requirements.Data.Stored.Codec"
        , "Facts.Requirements.Data.Stored.Event"
        , "Facts.Requirements.Logic."
        , "Facts.Requirements.View.Command"
        , "Facts.Requirements.View.Lines"
        , "Facts.Requirements.View.Refusal"
        , "Facts.Review.Api"
        , "Facts.Review.Data.Derived.Work"
        , "Facts.Review.Data.Stored.Codec"
        , "Facts.Review.Data.Stored.Event"
        , "Facts.Review.Data.Stored.ReviewerMove"
        , "Facts.Review.Logic.Decide"
        , "Facts.Review.Logic.Evolve"
        , "Facts.Review.Logic.Verifiers"
        , "Facts.Review.View.Brief"
        , "Facts.Review.View.Command"
        , "Facts.Review.View.Plan"
        , "Facts.Review.View.Refusal"
        , "Facts.Review.View.Workers"
        , "Facts.Roadmap.Api"
        , "Facts.Roadmap.Data."
        , "Facts.Roadmap.Logic."
        , "Facts.Roadmap.View."
        , "Facts.Workgraph.Api"
        , "Facts.Workgraph.Data.Derived."
        , "Facts.Workgraph.Data.Stored.Codec"
        , "Facts.Workgraph.Data.Stored.EpicMove"
        , "Facts.Workgraph.Data.Stored.Event"
        , "Facts.Workgraph.Data.Stored.Slice"
        , "Facts.Workgraph.Logic."
        , "Facts.Workgraph.View.Brief"
        , "Facts.Workgraph.View.Command"
        , "Facts.Workgraph.View.FixLines"
        , "Facts.Workgraph.View.Lines"
        , "Facts.Workgraph.View.Refusal"
        , "Facts.Workgraph.View.Slices"
        , "Facts.Workgraph.View.Tasks"
        , "Processes.Chief.Data.Stored.Codec"
        , "Processes.Chief.Data.Stored.Event"
        , "Processes.Handbacks.Data.Stored.Codec"
        , "Processes.Handbacks.Data.Stored.Refusal"
        , "Processes.Handover.Data.Stored.Codec"
        , "Processes.Handover.Data.Stored.Handover"
        , "Processes.Handover.Data.Stored.SelfResume"
        , "Processes.Hooks.Data.Stored.Codec"
        , "Processes.Hooks.Data.Stored.Observation"
        , "Run.Claim"
        , "Run.Commands"
        , "Run.Edits"
        , "Run.Event"
        , "Run.Fold"
        , "Run.Job"
        , "Run.Lifecycle"
        , "Run.Place"
        , "Run.Revisions"
        , "Run.Stall"
        , "Run.State"
        , "Run.Strictness"
        , "Run.Wake"
        , "Shared.ArgumentText"
        , "Shared.Arguments"
        , "Shared.Stored.Codec"
        , "Shared.Stored.HttpStatus"
        , "Shared.Stored.IJson"
        , "Shared.Stored.ItemId"
        , "Shared.Stored.PlanFile"
        , "Shared.Stored.QId"
        , "Shared.Stored.Reply"
        , "Shared.Stored.RunLabel"
        , "Shared.Stored.Text"
        , "Shared.Stored.Tier"
        , "Shared.Stored.Trigger"
        ]
    Rows ->
        [ "App.Projections"
        , "App.Store.Context"
        , "App.Store.Runs"
        , "App.Store.Spans"
        , "App.Views"
        , "Engine.Store.Blob"
        , "Engine.Store.Column"
        , "Engine.Store.EventRow"
        , "Engine.Store.Projection"
        , "Engine.Store.Batch"
        , "Engine.Store.Refused"
        , "Engine.Store.Report"
        , "Engine.Store.RunRow"
        , "Engine.Store.Table"
        , "Engine.Store.Tsv"
        , "Facts.Feedback.View.Table"
        , "Facts.Gaps.View.Report"
        , "Facts.Gaps.View.Table"
        , "Facts.Questions.View.Table"
        , "Facts.Review.View.Table"
        , "Facts.Usage.View.Row"
        , "Facts.Workgraph.View.Table"
        ]
    Payload ->
        [ "Engine.Store.BlobCodec"
        , "Engine.Store.Upcast"
        , "Run.Codec"
        ]
    Store ->
        [ "Engine.Store.Effects."
        , "Engine.Store.Open"
        ]
    StoreQuery -> ["Engine.Store.Query"]
    LogEffect ->
        [ "App.Reports"
        , "App.Store.Log"
        ]
    Protocol ->
        [ "App.Next"
        , "App.Ready"
        , "App.Record"
        , "App.Recorded"
        , "Facts.Usage.Api"
        , "Facts.Usage.Data.Stored.Codec"
        , "Facts.Usage.Data.Stored.Usage"
        , "Processes.Autonomous."
        , "Processes.Chief.Data.Derived.LiveSessions"
        , "Processes.Chief.Logic."
        , "Processes.Chief.View.Acts"
        , "Processes.Chief.View.ChiefAdmin"
        , "Processes.Chief.View.ChiefArchive"
        , "Processes.Chief.View.ChiefStart"
        , "Processes.Chief.View.CloseIssue"
        , "Processes.Chief.View.GitRefusal"
        , "Processes.Chief.View.LaterWords"
        , "Processes.Chief.View.NotChief"
        , "Processes.Chief.View.Pull."
        , "Processes.Chief.View.StartRefusal"
        , "Processes.Handbacks.Api"
        , "Processes.Handbacks.Data.Derived."
        , "Processes.Handbacks.Logic."
        , "Processes.Handbacks.View."
        , "Processes.Handover.Api"
        , "Processes.Handover.Data.Derived."
        , "Processes.Handover.Logic."
        , "Processes.Handover.View."
        , "Processes.Hooks.Api"
        , "Processes.Hooks.Data.Derived."
        , "Processes.Hooks.Logic."
        , "Processes.Hooks.View."
        , "Processes.RoadmapCommands."
        , "Processes.RoadmapWatch."
        , "Processes.Steps."
        , "Run.Caller"
        , "Shared.Github.PrView"
        , "Shared.Github.PullRequest"
        ]
    Effects ->
        [ "Shared.Backoff"
        , "Shared.Effects.Clock"
        , "Shared.Effects.Console"
        , "Shared.Effects.Environment"
        , "Shared.Effects.FileSystem"
        , "Shared.Effects.Impl.Clock"
        , "Shared.Effects.Impl.Console"
        , "Shared.Effects.Impl.Environment"
        , "Shared.Effects.Impl.FileSystem"
        , "Shared.Effects.Impl.Random"
        , "Shared.Effects.Random"
        ]
    CommandEffects ->
        [ "Facts.Review.Effects.Ctx"
        , "Facts.Review.Effects.Impl.Ctx"
        , "Facts.Roadmap.Workflows."
        , "Processes.Chief.Effects.Impl.Sessions"
        , "Processes.Chief.Effects.Sessions"
        , "Processes.Hooks.Effects.Impl.Listener"
        , "Processes.Hooks.Effects.Listener"
        , "Shared.Effects.Git"
        , "Shared.Effects.Github"
        , "Shared.Effects.Impl.Git"
        , "Shared.Effects.Impl.Github"
        ]
    Commands ->
        [ "App.Command"
        , "App.Render"
        , "App.Render.Mermaid"
        , "App.Resume"
        , "App.Route"
        , "App.Shell"
        , "App.Shell."
        , "App.Show"
        , "Processes.Chief.Api"
        , "Processes.Chief.View.Command"
        , "Processes.Chief.View.Command.Answer"
        , "Processes.Chief.View.Inbox"
        , "Processes.Chief.View.MergeText"
        , "Processes.Chief.View.Open"
        , "Processes.Chief.View.PullState"
        , "Processes.Chief.View.RenderActs"
        , "Processes.Chief.View.Waiting"
        , "Processes.Chief.Workflows."
        , "Processes.Handbacks.Workflows."
        , "Processes.Hooks.Workflows."
        , "Processes.Poster."
        , "Processes.RoadmapStart."
        , "Shared.Github.Answer"
        , "Shared.Github.Rest"
        ]
    Upgrader ->
        [ "App.Cli"
        , "App.RulesCheck."
        , "App.Upgrader.Shell"
        , "App.Upgrader.Tools"
        ]

-- | A kernel module and every kernel module it imports, directly or not.
closure :: Map String Module -> String -> IO (Set String)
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
importsOf :: Map String Module -> String -> IO [String]
importsOf kernel name = case Map.lookup name kernel of
    Just found -> importsIn found.file
    Nothing -> fail ("no feature dir holds " <> name)

-- | Every module a source file imports, found by its name alone.
importsIn :: FilePath -> IO [String]
importsIn file = mapMaybe imported . lines <$> readFile file
  where
    imported line = case words <$> stripPrefix "import " line of
        Just ("qualified" : target : _) -> Just target
        Just (target : _) -> Just target
        _ -> Nothing

-- | A library module that runs effects: files, processes, the environment, exceptions, sockets and HTTP serving, effectful.
isEffect :: String -> Bool
isEffect name =
    any
        (`isPrefixOf` name)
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
