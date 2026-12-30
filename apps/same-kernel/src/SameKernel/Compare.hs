{-# LANGUAGE DerivingVia #-}

-- | Runs each case with both kernels.
module SameKernel.Compare (Found (..), compareKernels) where

import Control.Applicative ((<|>))
import Control.Concurrent (
    MVar,
    newMVar,
    newQSem,
    signalQSem,
    waitQSem,
    withMVar,
 )
import Control.Concurrent.Async (mapConcurrently)
import Control.Exception (
    SomeAsyncException (..),
    SomeException (..),
    bracket_,
    catch,
    displayException,
    evaluate,
    fromException,
    throwIO,
 )
import Control.Monad (unless)
import Data.Aeson (FromJSON, Object, (.:))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (find, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Sum (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.IO qualified as Text
import Data.Time (NominalDiffTime, UTCTime)
import Data.Typeable (typeOf)
import Foreign.Ptr (castPtr)
import GHC.Fingerprint (fingerprintData)
import GHC.Generics (Generic, Generically (..))
import SameKernel.Arguments (Arguments (..))
import SameKernel.Command
import SameKernel.Fixture (Fixture (..), Tools, makeFixture)
import SameKernel.Hook (Place (..), hooks)
import SameKernel.Moment
import SameKernel.Sandbox
import SameKernel.Store
import SameKernel.Verdict
import System.Directory (createDirectory, removeFile)
import System.FilePath ((</>))
import System.IO qualified as IO
import System.IO.Temp (withSystemTempDirectory)

data Found = Found
    { compared :: [Compared]
    , refused :: [Text]
    -- ^ The moments the base kernel has no state for.
    , lacking :: Set Text
    -- ^ The kinds of event whose payload lacks a word of its command.
    , uncovered :: Set Text
    -- ^ The kinds of event no moment has: mostly those no command writes.
    , unfolded :: Sum Int
    -- ^ The runs the base kernel has no state for. No case looks at them.
    }
    deriving stock (Generic)
    deriving (Semigroup, Monoid) via Generically Found

{- | Compares on the store at this path, with a time limit for one command.
Every copy goes to the temporary folder: 'inPrivateMemory' makes that memory.
Throws a 'Trouble', and nothing else but an asynchronous exception.
-}
compareKernels ::
    Tools -> NominalDiffTime -> FilePath -> Arguments -> IO Found
compareKernels tools limit store arguments =
    during "the comparison" . withSystemTempDirectory "same-kernel" $ \folder -> do
        createDirectory (folder </> "fixture")
        fixture <- makeFixture tools (folder </> "fixture")
        let bench = Bench {fixture, arguments, limit}
            stale = folder </> "stale.db"
            whole = folder </> "whole.db"
        say "copy"
        during "the copy of the store" (copyStore store stale)
        say "refold"
        refold <- refoldCase "refold" stale
        refolded <- compareRefold bench refold whole
        removeFile stale
        context <- contextOf bench whole refold.clock
        found <-
            fourAtATime $
                [ onlyCompared <$> compareCases bench [(first', NoRewrite)]
                | first' <- context.firstSteps
                ]
                    <> [ compareMoment bench context moment
                       | moment <- moments (`Map.member` context.payloads) context.events
                       , all (Text.isPrefixOf (casePrefix (momentName moment))) arguments.only
                       ]
        let all' = mconcat (context.coverage : onlyCompared refolded : found)
        pure all' {compared = sortOn (.name) all'.compared}

data Bench = Bench
    { fixture :: Fixture
    , arguments :: Arguments
    , limit :: NominalDiffTime
    -- ^ For one command.
    }

-- | The kind of event a case is to write again.
data Writing = NoRewrite | Rewrite Text

-- | What every moment shares.
data Context = Context
    { whole :: FilePath
    , events :: [Event]
    -- ^ Of the runs the base kernel has a state for.
    , payloads :: Map Text Object
    -- ^ Of the newest event of each kind a command writes.
    , coverage :: Found
    -- ^ What the log holds that no case looks at.
    , plain :: Set Text
    , reports :: [Text]
    , families :: [Text]
    , firstSteps :: [Case]
    , building :: MVar ()
    }

onlyCompared :: [Compared] -> Found
onlyCompared compared = mempty {compared}

-- | The base kernel's own store is the one every moment is cut from.
compareRefold :: Bench -> Case -> FilePath -> IO [Compared]
compareRefold bench refold whole = do
    old <- answer bench bench.arguments.old refold $ \ran -> do
        unless (ran.exit == 0) . throwIO $
            Trouble
                refold.name
                "the base kernel refuses the store"
                (decodeUtf8Lenient ran.stderr)
        keepStore ran whole
        look ran
    if wanted bench.arguments.only refold
        then do
            new <- answer bench bench.arguments.new refold look
            pure
                [Compared {name = refold.name, effect = NoWrite, differs = differing old new}]
        else pure []
  where
    look ran =
        (<>)
            <$> streams bench.arguments.only ran
            <*> shapeStreams (see bench.arguments.only) (storeIn ran.home)

-- | Asks the base kernel what it knows. Help it words anew is no verdict.
contextOf :: Bench -> FilePath -> UTCTime -> IO Context
contextOf bench whole clock = during "the base kernel's help" $ do
    plain <- known noArguments ["record", "--help"]
    reports <- known reportNames ["report", "--help"]
    families <- known familiesIn ["roles"]
    flows <- known flowsIn ["init", "--help"]
    logged <- loggedEvents whole
    folded <- foldedRuns whole
    let events = filter ((`Set.member` folded) . (.run)) logged
        recording =
            Recording
                { run = RunId ""
                , headCommit = headOf bench.fixture
                , plain = Set.fromList plain
                }
        hasCommand kind = rerun recording kind mempty /= NoCommand
        newest = [event | JustBefore event <- moments hasCommand events]
    payloads <-
        Map.fromList
            <$> traverse (\event -> (event.kind,) <$> storedData whole event) newest
    building <- newMVar ()
    pure
        Context
            { whole
            , events
            , payloads
            , coverage =
                mempty
                    { lacking =
                        Map.keysSet
                            (Map.filterWithKey (\kind -> (== LacksWord) . rerun recording kind) payloads)
                    , uncovered =
                        Set.fromList (map (.kind) logged) Set.\\ Map.keysSet payloads
                    , unfolded =
                        Sum (Set.size (Set.fromList (map (.run) logged) Set.\\ folded))
                    }
            , plain = Set.fromList plain
            , reports
            , families
            , -- Its one path is the notes folder it makes: no stub.
              firstSteps =
                [ (caseOf "empty home" EmptyHome clock (firstStep flow)) {stubs = []}
                | flow <- flows
                ]
            , building
            }
  where
    known :: (Foldable t) => (Text -> t Text) -> [String] -> IO [Text]
    known parse words' = do
        let name = "state " <> Text.unwords (map Text.pack words')
            help = caseOf "help" EmptyHome clock (name, Command ("state" :| words') "")
        text <-
            answer
                bench
                bench.arguments.old
                help
                (pure . decodeUtf8Lenient . (.stdout))
        maybe
            (throwIO (Trouble name "its output has no list this tool knows" text))
            (pure . toList)
            $ nonEmpty (toList (parse text))

compareMoment :: Bench -> Context -> Moment -> IO Found
compareMoment bench context moment =
    during name . withSystemTempDirectory "same-kernel" $ \folder -> do
        say name
        started <- startAt withOld context.whole (folder </> "cut.db") moment
        case started of
            Left Refused -> pure mempty {refused = [name]}
            Left (Unanswered why) -> throwIO (noAnswer name why)
            Right at -> do
                parts <- partsOf context.whole context.events (momentEvent moment).run
                {- One moment at a time, to its last character: about one run in
                fifty that built hooks on several threads at once hung or died
                of <<loop>>, on GHC 9.10.3 at -O0 too. The likely cause is a bug
                in GHC's threaded runtime: two threads that first use one string
                literal at the same time can both wait for good. Other literals
                stay exposed, so this lock does not rule a hang out.
                Review it once we build with a GHC that has the fix: 9.12.5,
                9.14.2, or 9.10.4 once it is out.
                https://gitlab.haskell.org/ghc/ghc/-/issues/27272
                https://github.com/Ivy-Apps/kategory/issues/373
                -}
                commands <- withMVar context.building $ \() -> do
                    let built = commandsAt (headOf bench.fixture) context at parts moment
                    built <$ evaluate (length (show (map fst built)))
                onlyCompared
                    <$> compareCases
                        bench
                        [ (caseOf name (StoreFile at.stored) at.clock command, writing)
                        | (command, writing) <- commands
                        ]
  where
    name = momentName moment
    withOld = withRan bench.limit bench.fixture bench.arguments.old

commandsAt :: Text -> Context -> Cut -> [Named] -> Moment -> [(Named, Writing)]
commandsAt headCommit context at parts moment =
    noWrites (reads' <> hooks place event.run role said) <> special
  where
    noWrites = map (,NoRewrite)
    event = momentEvent moment
    reads' = SameKernel.Command.reads event.run context.reports
    place =
        Place
            { session = at.stored.session
            , worktree = at.stored.worktree
            , clock = at.clock
            }
    role = maybe "implementer" (.role) at.openSpan
    ready = "READY " <> headCommit <> "\nx"
    (said, special) = case moment of
        WholeRun _ _ -> (ready, noWrites (briefs context.families <> parts))
        JustBefore _ ->
            ( fromMaybe ready (field "handback" =<< Map.lookup event.kind context.payloads)
            , noWrites (briefs (nubOrd ["engineer", role]))
                <> [ (("write", command), Rewrite event.kind)
                   | command <- again event.kind
                   ]
                <> noWrites
                    [ ("other " <> kind, command)
                    | Just (kind, _) <- [after event.kind]
                    , kind /= event.kind
                    , command <- again kind
                    ]
            )
    after kind = Map.lookupGT kind context.payloads <|> Map.lookupMin context.payloads
    again kind =
        [ command
        | Just payload <- [Map.lookup kind context.payloads]
        , Rerun command <- [rerun recording kind payload]
        ]
    recording = Recording {run = event.run, headCommit, plain = context.plain}

-- | The briefs and reports that name a thing of the run, for those it has.
partsOf :: FilePath -> [Event] -> RunId -> IO [Named]
partsOf whole events run =
    concat
        <$> sequenceA
            [ named "slice_added" "slice" (pure . partBrief "slice" "implementer")
            , named "reviewer_planted" "reviewer" (pure . partBrief "reviewer" "reviewer")
            , named "spawning" "task" (pure . partBrief "task" "engineer")
            , named "started" "review_pr" reviewReports
            ]
  where
    named kind key use =
        foldMap (maybe [] use . field key)
            <$> traverse (storedData whole) (find (first' kind) events)
    first' kind event = event.run == run && event.kind == kind

field :: (FromJSON a) => Key -> Object -> Maybe a
field key = parseMaybe (.: key)

headOf :: Fixture -> Text
headOf fixture = Text.pack fixture.headCommit

-- | What the names of a group's cases start with.
casePrefix :: Text -> Text
casePrefix group = group <> " / "

caseOf :: Text -> Start -> UTCTime -> Named -> Case
caseOf group start clock (name, command) =
    Case
        { name = casePrefix group <> name
        , start
        , clock
        , argv = command.argv
        , stdin = command.stdin
        , stubs = case start of
            EmptyHome -> []
            StoreFile stored -> stubsOf stored.worktree command
        }

compareCases :: Bench -> [(Case, Writing)] -> IO [Compared]
compareCases bench cases =
    traverse
        (uncurry (compareCase bench))
        (filter (wanted bench.arguments.only . fst) cases)

compareCase :: Bench -> Case -> Writing -> IO Compared
compareCase bench this writing = during this.name $ do
    (effect, old) <- answer bench bench.arguments.old this $ \ran ->
        (,) <$> effectOf ran <*> look ran
    new <- answer bench bench.arguments.new this look
    pure Compared {name = this.name, effect, differs = differing old new}
  where
    look = streams bench.arguments.only
    effectOf ran = case writing of
        NoRewrite -> pure NoWrite
        Rewrite kind -> do
            before <- case this.start of
                EmptyHome -> pure 0
                StoreFile stored -> logged kind stored.database
            after <- logged kind (storeIn ran.home)
            pure (if after > before then Wrote else WroteNothing)
    logged kind = fmap (length . filter ((== kind) . (.kind))) . loggedEvents

-- | Whether to run a case, given the one asked for, if any.
wanted :: Maybe Text -> Case -> Bool
wanted only this = all (== this.name) only

-- | What a command left, as 'see' keeps it.
streams :: Maybe Text -> Ran -> IO Streams
streams only ran = do
    tables <- tableStreams (see only) (storeIn ran.home)
    bound <- bindingsLeft ran.home
    rest <-
        traverse (see only) . Map.fromList $
            [ ("exit", Char8.pack (show ran.exit))
            , ("stdout", ran.stdout)
            , ("stderr", ran.stderr)
            , ("bindings", Char8.unlines (map (Char8.pack . show) (Map.toList bound)))
            ]
    pure (rest <> Map.mapKeys ("table " <>) tables)

{- | A digest unless one case is asked for, to show its content: the refold
leaves a whole store.
-}
see :: Maybe Text -> ByteString -> IO Seen
see only bytes = case only of
    Just _ -> pure (Content bytes)
    Nothing ->
        fmap Digest . unsafeUseAsCStringLen bytes $ \(start, size) ->
            fingerprintData (castPtr start) size

answer :: Bench -> Kernel -> Case -> (Ran -> IO a) -> IO a
answer bench kernel this use =
    either (throwIO . noAnswer this.name) pure
        =<< withRan bench.limit bench.fixture kernel this use

noAnswer :: Text -> NoAnswer -> Trouble
noAnswer name = \case
    TimedOut -> Trouble name "a kernel gives no answer in time" ""
    NotStarted stderr ->
        Trouble name "the sandbox did not start" (decodeUtf8Lenient stderr)

-- | Names the place of a failure, the innermost one, and keeps its text apart.
during :: Text -> IO a -> IO a
during name act =
    act `catch` \failure@(SomeException inner) ->
        case (fromException failure, fromException failure) of
            (Just (SomeAsyncException _), _) -> throwIO failure
            (_, Just trouble) -> throwIO (trouble :: Trouble)
            _ ->
                throwIO
                    (Trouble name (Text.show (typeOf inner)) (Text.pack (displayException inner)))

-- | A failure cancels the rest.
fourAtATime :: [IO a] -> IO [a]
fourAtATime jobs = do
    places <- newQSem 4
    mapConcurrently (bracket_ (waitQSem places) (signalQSem places)) jobs

say :: Text -> IO ()
say line = Text.hPutStr IO.stderr (line <> "\n")
