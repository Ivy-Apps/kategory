{-# LANGUAGE DerivingVia #-}

-- | Runs each case with both kernels.
module SameKernel.Compare (Found (..), Asked (..), compareKernels) where

import Control.Applicative ((<|>))
import Control.Concurrent (MVar, newMVar, withMVar)
import Control.Concurrent.Async (replicateConcurrently)
import Control.Exception (
    SomeAsyncException (..),
    SomeException (..),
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
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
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
import System.IO.Temp (withTempDirectory)

data Found = Found
    { compared :: [Compared]
    , refused :: [Text]
    -- ^ The moments the base kernel has no state for.
    , lacking :: Set Text
    -- ^ The kinds of event whose payload lacks a word of its command.
    , uncovered :: Set Text
    -- ^ The kinds of event no moment has: mostly those no command writes.
    }
    deriving stock (Generic)
    deriving (Semigroup, Monoid) via Generically Found

data Asked = Asked
    { arguments :: Arguments
    , store :: FilePath
    , limit :: NominalDiffTime
    -- ^ For one command.
    , memory :: FilePath
    -- ^ The folder for every copy.
    }

-- | Throws a 'Trouble', and nothing else but an asynchronous exception.
compareKernels :: Tools -> Asked -> IO Found
compareKernels tools asked =
    during "the comparison" . withTempDirectory asked.memory "same-kernel" $ \folder -> do
        createDirectory (folder </> "fixture")
        fixture <- makeFixture tools (folder </> "fixture")
        let bench = Bench {fixture, asked, folder}
            stale = folder </> "stale.db"
            whole = folder </> "whole.db"
        say "copy"
        during "the copy of the store" (copyStore asked.store stale)
        say "refold"
        refold <- refoldCase "refold" stale
        refolded <- compareRefold bench refold whole
        removeFile stale
        context <- contextOf bench whole refold.clock
        found <-
            fourAtATime $
                [ onlyCompared <$> compareCases bench [(first', NoWriteOf)]
                | first' <- context.firstSteps
                ]
                    <> [ compareMoment bench context moment
                       | moment <- moments (`Map.member` context.payloads) context.events
                       , maybe True (Text.isPrefixOf (momentName moment <> " / ")) asked.arguments.only
                       ]
        let all' = mconcat (onlyCompared refolded : found)
        pure
            all'
                { compared = sortOn (.name) all'.compared
                , lacking = context.lacking
                , uncovered =
                    Set.fromList (map (.kind) context.events)
                        Set.\\ Map.keysSet context.payloads
                }

data Bench = Bench {fixture :: Fixture, asked :: Asked, folder :: FilePath}

-- | What a case is to write again.
data Writing = NoWriteOf | WriteOf Text

-- | What every moment shares.
data Context = Context
    { whole :: FilePath
    , events :: [Event]
    , payloads :: Map Text Object
    -- ^ Of the newest event of each kind a command writes.
    , lacking :: Set Text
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
    old <- answer bench bench.asked.arguments.old refold $ \ran -> do
        unless (ran.exit == 0) . throwIO $
            Trouble
                refold.name
                "the base kernel refuses the store"
                (decodeUtf8Lenient ran.stderr)
        keepStore ran whole
        look ran
    if wanted bench refold
        then do
            new <- answer bench bench.asked.arguments.new refold look
            pure
                [Compared {name = refold.name, effect = NoWrite, differs = differing old new}]
        else pure []
  where
    look ran =
        (<>)
            <$> streams bench ran
            <*> shapeStreams (see bench) (storeIn ran.home)

-- | Asks the base kernel what it knows. Help it words anew is no verdict.
contextOf :: Bench -> FilePath -> UTCTime -> IO Context
contextOf bench whole clock = during "the base kernel's help" $ do
    plain <- known noArguments ["record", "--help"]
    reports <- known reportNames ["report", "--help"]
    families <- known familiesIn ["roles"]
    flows <- known flowsIn ["init", "--help"]
    events <- loggedEvents whole
    let recording = recordingOf bench (Set.fromList plain) (RunId "")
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
            , lacking =
                Map.keysSet
                    (Map.filterWithKey (\kind -> (== LacksWord) . rerun recording kind) payloads)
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
                bench.asked.arguments.old
                help
                (pure . decodeUtf8Lenient . (.stdout))
        maybe
            (throwIO (Trouble name "its output has no list this tool knows" text))
            (pure . toList)
            $ nonEmpty (toList (parse text))

compareMoment :: Bench -> Context -> Moment -> IO Found
compareMoment bench context moment =
    during name . withTempDirectory bench.folder "moment" $ \folder -> do
        say name
        started <- startAt withOld context.whole (folder </> "cut.db") moment
        case started of
            Left Refused -> pure mempty {refused = [name]}
            Left (Unanswered why) -> throwIO (noAnswer name why)
            Right at -> do
                parts <- partsOf context (momentEvent moment).run
                {- One moment at a time, to its last character: about one run in
                fifty that built hooks on several threads at once hung or died
                of <<loop>>, on GHC 9.10.3 at -O0 too. The cause is not known.
                -}
                commands <- withMVar context.building $ \() -> do
                    let built = commandsAt bench context at parts moment
                    built <$ evaluate (length (show (map fst built)))
                onlyCompared
                    <$> compareCases
                        bench
                        [ (caseOf name (StoreFile at.stored) at.clock command, writing)
                        | (command, writing) <- commands
                        ]
  where
    name = momentName moment
    withOld = withRan bench.asked.limit bench.fixture bench.asked.arguments.old

commandsAt :: Bench -> Context -> Cut -> [Named] -> Moment -> [(Named, Writing)]
commandsAt bench context at parts moment =
    map (,NoWriteOf) (reads' <> hooks place run role said) <> special
  where
    event = momentEvent moment
    RunId run = event.run
    reads' = SameKernel.Command.reads run context.reports
    place =
        Place
            { session = at.stored.session
            , worktree = at.stored.worktree
            , clock = at.clock
            }
    role = maybe "implementer" (.role) at.openSpan
    ready = "READY " <> Text.pack bench.fixture.headCommit <> "\nx"
    (said, special) = case moment of
        WholeRun _ _ -> (ready, map (,NoWriteOf) (briefs context.families <> parts))
        JustBefore _ ->
            ( fromMaybe ready (field "handback" =<< Map.lookup event.kind context.payloads)
            , map (,NoWriteOf) (briefs (nubOrd ["engineer", role]))
                <> [(("write", command), WriteOf event.kind) | command <- again event.kind]
                <> [ (("other " <> kind, command), NoWriteOf)
                   | Just (kind, _) <- [after event.kind]
                   , kind /= event.kind
                   , command <- again kind
                   ]
            )
    after kind = Map.lookupGT kind context.payloads <|> Map.lookupMin context.payloads
    again kind =
        [ command
        | Just payload <- [Map.lookup kind context.payloads]
        , Rerun command <-
            [rerun (recordingOf bench context.plain event.run) kind payload]
        ]

-- | The briefs and reports that name a thing of the run, for those it has.
partsOf :: Context -> RunId -> IO [Named]
partsOf context run =
    concat
        <$> sequenceA
            [ named "slice_added" "slice" (pure . partBrief . SlicePart)
            , named "reviewer_planted" "reviewer" (pure . partBrief . ReviewerPart)
            , named "spawning" "task" (pure . partBrief . TaskPart)
            , named "started" "review_pr" reviewReports
            ]
  where
    named kind key use =
        foldMap (maybe [] use . field key) . toList
            <$> traverse (storedData context.whole) (find (first' kind) context.events)
    first' kind event = event.run == run && event.kind == kind

field :: (FromJSON a) => Key -> Object -> Maybe a
field key = parseMaybe (.: key)

recordingOf :: Bench -> Set Text -> RunId -> Recording
recordingOf bench plain (RunId run) =
    Recording {run, headCommit = Text.pack bench.fixture.headCommit, plain}

caseOf :: Text -> Start -> UTCTime -> Named -> Case
caseOf group start clock (name, command) =
    Case
        { name = group <> " / " <> name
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
    traverse (uncurry (compareCase bench)) (filter (wanted bench . fst) cases)

compareCase :: Bench -> Case -> Writing -> IO Compared
compareCase bench this writing = during this.name $ do
    (effect, old) <- answer bench bench.asked.arguments.old this $ \ran ->
        (,) <$> effectOf ran <*> streams bench ran
    new <- answer bench bench.asked.arguments.new this (streams bench)
    pure Compared {name = this.name, effect, differs = differing old new}
  where
    effectOf ran = case (writing, this.start) of
        (WriteOf kind, StoreFile stored) -> do
            before <- logged kind stored.database
            after <- logged kind (storeIn ran.home)
            pure (if after > before then Wrote else WroteNothing)
        (WriteOf _, EmptyHome) -> pure WroteNothing
        (NoWriteOf, _) -> pure NoWrite
    logged kind = fmap (length . filter ((== kind) . (.kind))) . loggedEvents

wanted :: Bench -> Case -> Bool
wanted bench this = maybe True (== this.name) bench.asked.arguments.only

streams :: Bench -> Ran -> IO Streams
streams bench ran = do
    tables <- tableStreams (see bench) (storeIn ran.home)
    bound <- bindingsLeft ran.home
    rest <-
        traverse (see bench) . Map.fromList $
            [ ("exit", Char8.pack (show ran.exit))
            , ("stdout", ran.stdout)
            , ("stderr", ran.stderr)
            , ("bindings", Char8.unlines (map (Char8.pack . show) (Map.toList bound)))
            ]
    pure (rest <> Map.mapKeys ("table " <>) tables)

-- | A digest unless the content is asked for: the refold leaves a whole store.
see :: Bench -> ByteString -> IO Seen
see bench bytes = case bench.asked.arguments.only of
    Just _ -> pure (Content bytes)
    Nothing ->
        fmap Digest . unsafeUseAsCStringLen bytes $ \(start, size) ->
            fingerprintData (castPtr start) size

answer :: Bench -> Kernel -> Case -> (Ran -> IO a) -> IO a
answer bench kernel this use =
    either (throwIO . noAnswer this.name) pure
        =<< withRan bench.asked.limit bench.fixture kernel this use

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
    queue <- newIORef jobs
    let worker =
            atomicModifyIORef' queue next >>= \case
                Nothing -> pure []
                Just job -> (:) <$> job <*> worker
    concat <$> replicateConcurrently 4 worker
  where
    next = \case
        [] -> ([], Nothing)
        job : rest -> (rest, Just job)

say :: Text -> IO ()
say line = Text.hPutStr IO.stderr (line <> "\n")
