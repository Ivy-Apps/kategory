-- | The poster: a review's posting plan, posted to its pull request.
module App.Shell.Poster (
    poster,
) where

import App.Shell.Program (usageOut)
import Data.Functor (($>))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Effectful (Eff, (:>))
import Facts.Review.Api (PostPlan (..), decodePostPlan)
import Processes.Poster.Api (
    PostArgs (..),
    PosterCommand (..),
    capPlan,
    parsePoster,
 )
import Processes.Poster.Api qualified as Ledger
import Processes.Poster.Workflows.Posting (listPosted, posting)
import Processes.Poster.Workflows.Step qualified as Step
import Shared.Effects.Clock (Clock)
import Shared.Effects.Console (Console)
import Shared.Effects.Console qualified as Console
import Shared.Effects.Environment (Environment, lookupEnv)
import Shared.Effects.FileSystem (RoFileSystem)
import Shared.Effects.FileSystem qualified as FileSystem
import Shared.Effects.Github (Gh)
import Shared.Effects.Random (Random)
import Shared.Stored.StepArtifact qualified as Artifact
import System.Exit (ExitCode (..))

{- | @poster post@ and @poster posted@, on the pull request of the
repository @GH_REPO@ names. Exit 0 done; 1 gave up, or GitHub did not
answer: a rerun resumes; 2 bad usage, repository or plan, before any call.

A rerun posts only what the markers on the pull request do not show. That
holds for one poster at a time: the workflow's per-PR post concurrency
group keeps a second from seeing the same part missing and posting it too.
-}
poster ::
    ( Clock :> es
    , Console :> es
    , Environment :> es
    , Gh :> es
    , Random :> es
    , RoFileSystem :> es
    ) =>
    [Text] ->
    Eff es ExitCode
poster argv = case parsePoster argv of
    Left said -> usageOut "poster" said
    Right command -> do
        named <- lookupEnv "GH_REPO"
        case Artifact.parseRepo . Text.pack =<< named of
            Nothing -> refused "GH_REPO must name the repository as OWNER/REPO"
            -- A REST call hands back gh's error rather than throwing an outage.
            Just repo -> case command of
                Post args -> postReport repo args
                AskPosted number sha -> askPosted repo number sha
  where
    refused why = Console.err ("poster: " <> why <> "\n") $> ExitFailure 2
    failed why = Console.err ("poster: " <> why <> "\n") $> ExitFailure 1
    postReport repo args =
        FileSystem.readText args.report >>= \case
            Nothing -> refused ("no plan at " <> Text.pack args.report)
            Just raw -> case decodePostPlan (encodeUtf8 raw) of
                Left why -> refused ("the plan at " <> Text.pack args.report <> ": " <> Text.pack why)
                Right plan ->
                    posting repo args.pr plan.headSha (Step.post args.deadline (capPlan plan)) >>= \case
                        Right () -> pure ExitSuccess
                        Left why -> failed why
    askPosted repo number sha =
        listPosted repo number >>= \case
            Right observed ->
                Console.out (if Ledger.posted sha observed then "true\n" else "false\n")
                    $> ExitSuccess
            Left why -> failed why
