-- | Whether the relay runs in a pane of a host.
module Processes.Relay.Logic.Inside (
    Inside (..),
    Doubt (..),
    placeOf,
    connectFailure,
    inside,
    insideExit,
) where

import Control.Monad ((>=>))
import Foreign.C.Error (Errno (..), eCONNREFUSED, eNOENT)
import Foreign.C.Types (CInt)
import Processes.Relay.Data.Derived.Answer (
    Answer (..),
    ErrorCode (..),
    Reply (..),
    Report,
    Silence (..),
 )
import Processes.Relay.Data.Derived.Environment (
    RawEnvironment,
    filled,
    utf8Text,
 )
import Processes.Relay.Data.Derived.Host (
    PaneId (..),
    Place (..),
    Variables (..),
 )
import Processes.Relay.Data.Derived.Process (Pid, Process (..))
import Shared.Stored.StepArtifact (parseNonBlank)
import System.Exit (ExitCode (..))

data Inside host
    = Inside host
    | Outside
    | Unknown Doubt
    deriving stock (Eq, Show)

data Doubt
    = NoClearAnswer Report
    | -- | An error that says nothing of the pane.
      RefusedWith ErrorCode
    | -- | The system tells nothing of the relay's own process.
      NoProcessFacts
    deriving stock (Eq, Show)

-- | Nothing when a variable is missing or empty: this is no pane of the host.
placeOf :: Variables -> RawEnvironment -> Maybe Place
placeOf variables environment =
    Place
        <$> filled environment variables.socket
        <*> (PaneId <$> (paneText =<< filled environment variables.pane))
  where
    paneText = utf8Text >=> parseNonBlank

{- | Reads the error number of a failed @connect@. Only a missing socket and a
refusal prove that no host runs. A host that hangs with a full queue gives
EAGAIN on Linux.
-}
connectFailure :: Maybe CInt -> Reply
connectFailure number
    | fmap Errno number `elem` [Just eNOENT, Just eCONNREFUSED] = NobodyListens
    | otherwise = NoReply NotReached

{- | Given the relay's 'Processes.Relay.Logic.Process.ancestors', and the host
its variables name with the answer for the pane's root process. Leaked
variables name a pane whose root is not above the relay.
-}
inside :: [Process] -> Maybe (host, Answer Pid) -> Inside host
inside above = \case
    Nothing -> Outside
    Just (_, Gone) -> Outside
    Just (_, Refused PaneNotFound) -> Outside
    Just (_, Refused code) -> Unknown (RefusedWith code)
    Just (_, Unclear report) -> Unknown (NoClearAnswer report)
    Just (host, Clear root)
        | null above -> Unknown NoProcessFacts
        | any ((== root) . (.pid)) above -> Inside host
        | otherwise -> Outside

-- | As @grep@ does: 0 yes, 1 no, 2 not known.
insideExit :: Inside host -> ExitCode
insideExit = \case
    Inside _ -> ExitSuccess
    Outside -> ExitFailure 1
    Unknown _ -> ExitFailure 2
