{- | The pages of a run its caller took over: page 1 as it takes the run, each
later one before the next step, and the acts that wait until every page is out.
-}
module App.Shell.Takeover (
    nextStep,
    afterPages,
    firstPage,
    Move (..),
    taken,
    pageOut,
    everyPageRead,
) where

import App.ChiefHold (pageFirst)
import App.Command (NextFormat (..))
import App.Effects.Log (Log, eventsOnly)
import App.Effects.Log qualified as Log
import App.Next (Advice)
import App.Resume qualified as Resume
import App.Shell.Artifacts (keptFiles)
import App.Shell.ChiefLog (chiefRunHere)
import App.Shell.Commit (
    Loaded (..),
    Stamp (..),
    keptLines,
    loggedAll,
    loggedOnRun,
    now,
 )
import App.Shell.Here (nextAt)
import App.Shell.OnRun (
    Ran (..),
    holds,
    loadedThen,
    onLog,
    onLogAt,
    onRun,
    orNoRun,
 )
import App.Shell.PlanOf (untaken)
import App.Shell.Program (Shell)
import App.Shell.Reading (resumeInput, stepHere)
import App.Shell.Replay (worktreeOf)
import Control.Monad ((<=<))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Foldable (traverse_)
import Data.List (genericLength)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Engine.Run.Stored.Event (EngineEvent (WorktreeMoved), Start (..))
import Numeric.Natural (Natural)
import Processes.Handover.Api (Handout (..), LogPoint (..))
import Processes.Handover.Api qualified as Handover
import Processes.Hooks.Api (restartAtBind)
import Run.Commands (resumeInit)
import Run.Event (Envelope, Source (..))
import Run.Event qualified as Event (Event (..))
import Run.Place (heldBy)
import Run.State (RunState (..))
import Run.Table (Steps)
import Shared.Artifact (Blob (..))
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Clock (Clock)
import Shared.Effects.Console (StdoutKind (..))
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Git (Git)
import Shared.Stored.Artifact (
    AbsPath,
    FileArtifact (..),
    FileRef (..),
    absPathText,
 )
import Shared.Stored.Id (RunId, SessionId, runIdText)
import Shared.Stored.StepArtifact (Repo)
import System.FilePath (equalFilePath, takeDirectory)

{- | @state next@: records what is due, then prints the next step's advice,
as 'shown' leaves it, or the ready list. While the caller has pages of its
takeover due, the advice waits and the next page goes out instead
('afterPages'); the ready list, which a program reads, never waits.
-}
nextStep ::
    (Shell es) =>
    Steps -> (Advice -> Advice) -> NextFormat -> Eff es (Either Failure Text)
nextStep steps shown format = case format of
    NextLines -> afterPages (stepHere steps shown format)
    ReadyList -> stepHere steps shown format

{- | The command, once the caller has every page of the run it took over: until
then the next page. A session that must take the run over first is refused
('untaken').
-}
afterPages ::
    (Shell es) => Eff es (Either Failure Text) -> Eff es (Either Failure Text)
afterPages command =
    onRun (\stamp run -> ([], dueOrRefused stamp run)) >>= \case
        NoRun -> command
        Ran (Left failure) -> pure (Left failure)
        Ran (Right page) -> fromMaybe command page
  where
    dueOrRefused stamp run = maybe (Right (pageOf stamp run)) Left (untaken stamp run)
    pageOf stamp run = uncurry (laterPage run.state.run) <$> pageDueHere stamp run

-- | The page of the run's takeover this session has due, after the shell line that prints it.
pageDueHere :: Stamp -> Loaded -> Maybe (Text, Handover.PageDue)
pageDueHere stamp run =
    (nextAt (worktreeOf run.state.start run.logged),)
        <$> Handover.due stamp.session (keptLines run)

{- | A due page printed over this command, then logged. On a pipe it is refused
once, as an agent may see a part of it; the call after that prints it.
-}
laterPage ::
    (Shell es) => RunId -> Text -> Handover.PageDue -> Eff es (Either Failure Text)
laterPage run command owed =
    Console.stdoutKind >>= \kind -> case (kind, owed.refused) of
        (Fifo, False) ->
            (*> Left (pipedPage run command)) <$> handedOut run owed PageRefused
        (Fifo, True) -> printing
        (NotFifo, _) -> printing
  where
    printing = runExceptT $ do
        cut <- ExceptT (takeoverAt run owed)
        let page = Handover.pageNumbered owed.number cut
        lift (Console.out (Handover.nextText command page))
        "" <$ ExceptT (handedOut run owed (Handover.handoutOf page))

{- | The run logged as taken over by the caller, whoever it is, with the restart of the agents
its last lead lost ('restartAtBind'), then page 1 of its packet printed with
init's lines and logged ('pageOut'). A caller of no known session may be the one that led
before, its agents alive, so its restart is left to its bind ('sessionBound'),
which looks past this takeover to the last one that names its session.
On a pipe the page is not logged, so @state next@ prints it again.
-}
firstPage ::
    (Shell es) => Steps -> Loaded -> Eff es (Either Failure Text)
firstPage steps =
    runExceptT
        . (ExceptT . pageOut <=< ExceptT . taken steps (\_ _ -> Handover.Anew) Nothing)

-- | A run's move to the worktree its taker is in, and that one's GitHub repo.
data Move = Move {to :: AbsPath, repo :: Maybe Repo}

{- | The run taken over as this says, its move logged in the same append, so
every page names the new worktree. With a move it is refused, nothing logged,
where another live run came to that worktree. The run after it, and the page due.
-}
taken ::
    (Shell es) =>
    Steps ->
    (Maybe SessionId -> [Envelope] -> Handover.Taking) ->
    Maybe Move ->
    Loaded ->
    Eff es (Either Failure (Loaded, Maybe Handover.PageDue))
taken steps takes move found = case move of
    Nothing -> onLog (logging []) run
    Just (Move to repo) ->
        orNoRun
            <$> onLogAt
                to
                ( \held -> case heldBy run held of
                    Just other -> \_ _ -> ([], Left (cameFirst other))
                    Nothing -> logging [Event.OfEngine (WorktreeMoved to repo)]
                )
                run
  where
    run = found.state.run
    cameFirst other =
        Failure
            BadInput
            ("run " <> runIdText run)
            (holds other)
            (pure (resumeInit run <> " takes it over where it is"))
    logging moved stamp loaded =
        let taking = takes stamp.session (keptLines loaded)
            events = case taking of
                Handover.Anew ->
                    maybeToList (restart stamp.session loaded) <> [Event.HandedOut TakenOver]
                Handover.Again _ -> []
         in fmap (owedOf taking . snd)
                <$> loggedAll stamp loaded (map (Cli,) (moved <> events))
    owedOf taking after = case taking of
        Handover.Anew -> (after, Just (dueFrom after))
        Handover.Again page -> (after, page)
    restart caller loaded =
        caller *> restartAtBind steps caller (keptLines loaded) loaded.state
    dueFrom after =
        Handover.PageDue
            { Handover.takenAt = after.rows
            , Handover.number = 1
            , Handover.refused = False
            }

{- | The files the notes dir lost put back, then the page due printed and
logged, or only the next step where the taker has every page.
-}
pageOut ::
    (Shell es) => (Loaded, Maybe Handover.PageDue) -> Eff es (Either Failure Text)
pageOut (loaded, page) = runExceptT $ do
    files <- lift (restored loaded)
    case page of
        Nothing -> pure (Handover.readText around files)
        Just owed -> do
            cut <- ExceptT (takeoverAt run owed)
            let printed = Handover.pageNumbered owed.number cut
            lift (Console.out (Handover.initText around files printed))
            lift Console.stdoutKind >>= \case
                Fifo -> pure ""
                NotFifo -> "" <$ ExceptT (handedOut run owed (Handover.handoutOf printed))
  where
    run = loaded.state.run
    -- Where the run is now: a retry may have moved it since the pages were cut.
    around = Handover.Around run (nextAt (worktreeOf loaded.state.start loaded.logged))

{- | A takeover's pages, from the log up to its @taken_over@ line, so each call
cuts the same ones. After a retry that moved the run, those still due name the
worktree it left: cut from the new one, they could end elsewhere and lose a line.
-}
takeoverAt ::
    (Shell es) =>
    RunId ->
    Handover.PageDue ->
    Eff es (Either Failure (NonEmpty Handover.Page))
takeoverAt run owed = fmap (cutFrom . snd) <$> resumeInput run (Just (LogPoint owed.takenAt))
  where
    cutFrom input =
        let at = worktreeOf input.state.start input.logged
            around = Handover.Around run (nextAt at)
         in Handover.takeoverPages around (Resume.takeoverSections input)

{- | What became of a due page, logged after it was printed, so a call cut off
repeats a page and never loses one. Nothing is logged once another call moved
the count on.
-}
handedOut ::
    (Shell es) => RunId -> Handover.PageDue -> Handout -> Eff es (Either Failure ())
handedOut run owed handout = onLog logging run
  where
    logging stamp loaded
        | Handover.due stamp.session (keptLines loaded) == Just owed =
            loggedOnRun stamp loaded (Event.HandedOut handout)
        | otherwise = ([], Right ())

-- | A page of a takeover asked for on a pipe, the first time.
pipedPage :: RunId -> Text -> Failure
pipedPage run command =
    Failure
        BadInput
        ( "run "
            <> runIdText run
            <> " has a page of its handover due, and nothing was printed"
        )
        "stdout is piped or captured, which can cut the page: run the command alone, with no pipe. A second piped call prints the page and counts it as read"
        (pure command)

{- | The files the run registered under its notes dir, of a kind that keeps
its bytes, each written from its newest snapshot where the notes dir lacks
it: a file there wins, as it may be newer. How many it restored.
-}
restored :: (Shell es) => Loaded -> Eff es Natural
restored loaded = do
    FileSystem.createDirectory notes
    genericLength . filter id <$> traverse restore files
  where
    notes = loaded.state.start.notes
    files =
        filter
            (equalFilePath notes . takeDirectory . absPathText . (.ref.path))
            (keptFiles loaded.logged)
    restore file =
        Log.blob file.ref.sha256 >>= \case
            Nothing -> pure False
            Just (Blob bytes) -> FileSystem.writeNew (absPathText file.ref.path) bytes

{- | Refused while this session has a page of chief's run due. A session that
leads no fleet run, or whose log cannot be read, is let through: the act itself
then says why it is refused. The log is read without the lock, which a disk
that takes no write would refuse: an act goes on when it cannot be logged.
-}
everyPageRead ::
    (Clock :> es, Environment :> es, Git :> es, Log :> es) =>
    Eff es (Either Failure ())
everyPageRead = chiefRunHere >>= either (const . pure $ Right ()) noneDueIn
  where
    noneDueIn run = do
        stamp <- now
        orNoRun . snd . loadedThen run (noneDue stamp) <$> Log.readUntil run Nothing
    noneDue stamp run =
        ( eventsOnly []
        , traverse_ (Left . uncurry (pageFirst run.state.run)) (pageDueHere stamp run)
        )
