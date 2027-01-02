-- | The person's words to a run's lead, saved in the run's log.
module App.Shell.Messages (messagesSaved) where

import App.Command (failureText)
import App.Effects.Log qualified as Log
import App.Shell.Commit (Loaded (..), Plan (..), Stamp (..), record)
import App.Shell.HookStart (boundOrHere)
import App.Shell.OnRun (onLog)
import App.Shell.Program (Shell)
import Data.Either (rights)
import Data.Foldable (toList, traverse_)
import Data.Functor (void)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Effectful (Eff)
import Facts.Notes.Api (Message (..), MessageId (..), NoteEvent (UserMessage))
import Processes.Hooks.Api (
    Call (..),
    elsewhere,
    messageSource,
    savedFile,
    unsaved,
 )
import Processes.Hooks.Workflows.Slot (callerBinding, writeWhole)
import Run.Event (Event (OfNote))
import Run.State (goalOf)
import Shared.Console (Failure)
import Shared.Effects.Console qualified as Console
import Shared.Stored.Id (RunId, SessionId)
import Shared.Stored.StepArtifact (nonBlankText)

{- | What the person said to the lead that its run lacks, logged there, in any
state: a run that stopped too. The newest message is then marked ('savedFile'),
also when no run is led, so no hook starts @state@ for it again. A failure is
told on stderr alone and leaves the mark, so the next hook saves again.
-}
messagesSaved :: (Shell es) => Call -> NonEmpty Message -> Eff es ()
messagesSaved call messages = do
    (slot, bound) <- callerBinding call
    found <- boundOrHere call bound
    saved <-
        maybe
            (pure (Right ()))
            (uncurry (savedIn messages))
            ((,) <$> call.session <*> found)
    case saved of
        Right () -> traverse_ (\at -> writeWhole (savedFile at) (newest <> "\n")) slot
        Left failure -> Console.err (failureText "hook messages" failure)
  where
    MessageId newestId = (NonEmpty.last messages).id
    newest = nonBlankText newestId

{- | Another run of the session that does not read is left out: a message said
there may be logged here too, never lost.
-}
savedIn ::
    (Shell es) =>
    NonEmpty Message -> SessionId -> RunId -> Eff es (Either Failure ())
savedIn messages session run = do
    logs <-
        traverse (`Log.readUntil` Nothing) . filter (/= run) =<< Log.ofSession session
    let others = elsewhere session (mapMaybe (nonEmpty . (.events)) (rights logs))
        lacking loaded =
            unsaved
                session
                others
                (snd <$> goalOf loaded.state)
                loaded.logged
                (toList messages)
    void
        <$> onLog
            ( \stamp loaded ->
                let new = lacking loaded
                 in record
                        (Stamp stamp.ts stamp.head (Just session))
                        loaded
                        (map (messageSource run . (.id)) new)
                        (Right (Plan (map (OfNote . UserMessage) new) (\_ _ -> mempty)))
            )
            run
