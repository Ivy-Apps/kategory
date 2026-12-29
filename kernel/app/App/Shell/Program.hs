-- | The effects a command of @state@ runs over, their IO interpreters, and what it answers or fails with.
module App.Shell.Program (
    Shell,
    runArgvIO,
    storeDurability,
    Told (..),
    saying,
    toldOut,
    exitOf,
    usageOut,
    telling,
    answering,
    Answer (..),
    answerText,
    mapSaid,
    hookError,
    refusalAware,
    outageAware,
    orStop,
) where

import App.Command (argvText, failureText)
import App.Store.Log (Log, runLogIO)
import App.Store.Log qualified as Log
import Control.Exception (IOException)
import Control.Monad ((<=<))
import Data.Functor (($>), (<&>))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import Effectful (Eff, IOE, runEff, (:>))
import Effectful.Error.Static (
    Error,
    catchError,
    runErrorNoCallStack,
    throwError,
 )
import Effectful.Exception (try)
import Engine.Store.Effects.Impl.Connection (Durability (..), OnStale (Refresh))
import Engine.Store.Effects.Impl.Migration (applicationId)
import Engine.Store.Open (Foreign (..), OpenRefusal (..))
import Facts.Review.Effects.Ctx (Ctx)
import Facts.Review.Effects.Impl.Ctx (runCtxIO)
import Options.Applicative qualified as Optparse
import Processes.Chief.Effects.Impl.Sessions (runSessionsIO)
import Processes.Chief.Effects.Sessions (Sessions)
import Processes.Hooks.Api (HookName (..), aboutKnown, hookName)
import Processes.Hooks.Effects.Impl.Listener (runListenerIO)
import Processes.Hooks.Effects.Listener (Listener)
import Processes.Hooks.Effects.Listener qualified as Listener
import Shared.Console (Exit (..), Failure (..), Usage (..), optparseText)
import Shared.Effects.Clock (Clock)
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment)
import Shared.Effects.FileSystem (RoFileSystem, WrFileSystem)
import Shared.Effects.Git (Git)
import Shared.Effects.Github (Gh)
import Shared.Effects.Impl.Clock (runClockIO)
import Shared.Effects.Impl.Console (runConsoleIO, useUtf8)
import Shared.Effects.Impl.Environment (runEnvironmentIO)
import Shared.Effects.Impl.FileSystem (keepDescriptors, runFileSystemIO)
import Shared.Effects.Impl.Git (runGitIO)
import Shared.Effects.Impl.Github (runGhIO)
import Shared.Effects.Impl.Random (runRandomIO)
import Shared.Effects.Random (Random)
import Shared.Stored.Id (RunId)
import Shared.Stored.Words (tshow)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)
import System.Posix.Env.ByteString qualified as Posix

{- | Every effect the shell runs on. A run store it cannot open is an
'OpenRefusal' it tells as a failure.
-}
type Shell es =
    ( Clock :> es
    , Console :> es
    , Ctx :> es
    , Environment :> es
    , Error OpenRefusal :> es
    , Gh :> es
    , Git :> es
    , Listener :> es
    , Log :> es
    , Random :> es
    , RoFileSystem :> es
    , Sessions :> es
    , WrFileSystem :> es
    )

{- | One process of @state@ or @state-hook@, its program run on its argv:
UTF-8 whatever the locale, and argv decoded before any read or write.
Pipes to git and gh and file Text IO take the locale encoding, paths and
a child's arguments the file system's; stdin is read as bytes.
-}
runArgvIO :: (forall es. (Shell es) => [Text] -> Eff es ExitCode) -> IO ()
runArgvIO program = do
    useUtf8
    keepDescriptors
    argv <- argvText <$> Posix.getArgs
    exitWith =<< case argv of
        Left failure -> TextIO.hPutStr stderr (failureText "argv" failure) $> exitOf failure.exit
        Right decoded ->
            let (durability, rest) = storeDurability decoded
             in runShellIO durability (program rest)

-- | A shell program against the real world: the process, its files, git, ctx and GitHub.
runShellIO ::
    Durability ->
    Eff
        '[ Random
         , Log
         , Error OpenRefusal
         , Listener
         , Git
         , Gh
         , Sessions
         , Ctx
         , WrFileSystem
         , RoFileSystem
         , Environment
         , Console
         , Clock
         , IOE
         ]
        a ->
    IO a
runShellIO durability =
    either told pure
        <=< runEff
            . runClockIO
            . runConsoleIO
            . runEnvironmentIO
            . runFileSystemIO
            . runCtxIO
            . runSessionsIO
            . runGhIO
            . runGitIO
            . runListenerIO (Log.appendedIO durability) Listener.idleAfter
            . runErrorNoCallStack
            . runLogIO Refresh durability
            . runRandomIO
  where
    -- 'main' and 'hook' tell each refusal themselves: one past them is a bug.
    told refusal = ioError (userError ("an untold store refusal: " <> show refusal))

{- | The run store's durability and the rest of argv: 'Unsynced' when argv
opens with the hidden @--store-durability unsynced@, which only the test
suite passes, for its throwaway stores; 'Full' otherwise.
-}
storeDurability :: [Text] -> (Durability, [Text])
storeDurability = \case
    "--store-durability" : "unsynced" : argv -> (Unsynced, argv)
    argv -> (Full, argv)

{- | What a command ends with: text for stdout, or a wake check's own
outcomes ("Run.Wake"), which are no failures.
-}
data Told
    = Said Text
    | -- | Wake the lead, exit 2: what to tell it, on stderr, as its hook hands it back.
      Woken Text
    | {- | No live run to arm a sleeper for or to check, no child ended since
      the arm, a wake that failed, or a relay await out of time, exit 1:
      why, on stderr.
      -}
      Unwatched Text
    | {- | A review run's report, on stdout, while the run has not finished,
      exit 3: why, on stderr. A gate tells it from an error, exit 1.
      -}
      Unfinished Text Text
    | {- | Answers relayed, some of them not recorded: those that were, on
      stdout, and why each other was not, on stderr. Or rows, some of which
      say what could not be read.
      -}
      Partly Exit Text Text

-- | A command's text, said.
saying :: (Functor f) => f (Either Failure Text) -> f (Either Failure Told)
saying = fmap (fmap Said)

-- | Print what a command ended with, to its own streams, and its exit code.
toldOut :: (Console :> es) => Told -> Eff es ExitCode
toldOut = \case
    Said out -> Console.out out $> ExitSuccess
    Woken reminder -> Console.err reminder $> ExitFailure 2
    Unwatched why -> Console.err why $> ExitFailure 1
    Unfinished out why -> Console.out out *> Console.err why $> ExitFailure 3
    Partly exit out why -> Console.out out *> Console.err why $> exitOf exit

-- | A failure's exit code.
exitOf :: Exit -> ExitCode
exitOf = \case
    BadInput -> ExitFailure 2
    Outage -> ExitFailure 1
    NotStored -> ExitFailure 3
    NotAnArtifact -> ExitFailure 4

-- | Help asked for goes to stdout, exit 0; a usage error to stderr, exit 2.
usageOut :: (Console :> es) => String -> Usage -> Eff es ExitCode
usageOut program (Usage failure) = case Optparse.renderFailure failure program of
    (text, ExitSuccess) -> Console.out (optparseText text) $> ExitSuccess
    (text, ExitFailure _) -> Console.err (optparseText text) $> ExitFailure 2

-- | What an act says; a disk or git error is its text too, naming the run when one is known.
telling :: HookName -> Maybe RunId -> Eff es Text -> Eff es Text
telling name run act = try act <&> either (aboutKnown run . hookError name) id

-- | 'telling' for a want, whose run may deny the call.
answering :: HookName -> Maybe RunId -> Eff es Answer -> Eff es Answer
answering name run act = try act <&> either (Says . aboutKnown run . hookError name) id

{- | What a run answers a want: context to tell, or a deny of the call with
the worker's why ('handbackVerdict') and the context the lead gets once no
call is left to deny.
-}
data Answer
    = Says Text
    | Denies Text Text

{- | An answer as the lead's context, where no call is left to deny: a stashed
hand-back replayed, whose worker is already gone.
-}
answerText :: Answer -> Text
answerText = \case
    Says said -> said
    Denies _ told -> told

-- | An answer with its context changed; a deny's why stays as it is.
mapSaid :: (Text -> Text) -> Answer -> Answer
mapSaid f = \case
    Says said -> Says (f said)
    Denies why told -> Denies why (f told)

-- | A disk or git error a hook tells as context: it never fails the agent.
hookError :: HookName -> IOException -> Text
hookError name e = "state hook " <> hookName name <> ": " <> tshow e

{- | A store that is not this kernel's, or a newer kernel's, or with other
projections than a refusing open allows, is bad input: the user moves,
upgrades or restarts.
-}
refusalAware ::
    (Error OpenRefusal :> es) =>
    Eff es (Either Failure a) -> Eff es (Either Failure a)
refusalAware act = catchError act (\_ refusal -> pure (Left (refused refusal)))
  where
    refused = \case
        NotAStateStore path found ->
            Failure
                BadInput
                (Text.pack path)
                ( "not a state store ("
                    <> ( case found of
                            ApplicationId app -> "application_id " <> tshow app
                            NotSQLite -> "not an SQLite database"
                       )
                    <> ", expected application_id "
                    <> tshow applicationId
                    <> ")"
                )
                (pure "move the file aside: state makes a fresh store in its place")
        NewerSchema path found known ->
            Failure
                BadInput
                (Text.pack path)
                ( "schema version "
                    <> tshow found
                    <> ", newer than this state ("
                    <> tshow known
                    <> ")"
                )
                (pure "upgrade state")
        StaleProjections path ->
            Failure
                BadInput
                (Text.pack path)
                "projections differ from this state's, and this open rebuilds none"
                (pure "restart the process with the state now installed: its open rebuilds them")

-- | A disk or process error is the outage exit, never a crash.
outageAware :: Eff es (Either Failure a) -> Eff es (Either Failure a)
outageAware act = either (Left . outage) id <$> try act
  where
    outage (e :: IOException) =
        Failure
            Outage
            "a disk or git failure"
            (tshow e)
            (pure "retry once the disk and git work")

-- | The value, or the failure ends the steps it is in.
orStop :: (Error e :> es, Show e) => Either e a -> Eff es a
orStop = either throwError pure
