-- | The step's actions, run on GitHub.
module Processes.Poster.Workflows.Posting (
    posting,
    listPosted,
) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Functor ((<&>))
import Data.Text (Text)
import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Processes.Poster.Logic.Ledger (PrNumber)
import Processes.Poster.Logic.Ledger qualified as Ledger
import Processes.Poster.View.Command (stoppedText)
import Processes.Poster.Workflows.GitHub (
    Listing (..),
    commentsPath,
    decodePosted,
    request,
    reviewsPath,
 )
import Processes.Poster.Workflows.Step qualified as Step
import Shared.Backoff (fractionOf)
import Shared.Effects.Clock (Clock)
import Shared.Effects.Clock qualified as Clock
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Effects.Random (Random, randomBytes)
import Shared.Github.Rest (ApiPath (..), ListResult (..))
import Shared.Stored.StepArtifact qualified as Artifact

{- | Run the step's actions on GitHub until all is posted, or why not. Each
continuation gets the time its action ended; a write's, fresh randomness.
-}
posting ::
    (Clock :> es, Gh :> es, Random :> es) =>
    Artifact.Repo ->
    PrNumber ->
    Artifact.Sha ->
    Step.Action ->
    Eff es (Either Text ())
posting repo number sha = \case
    Step.List continue -> do
        listing <- listPosted repo number
        at <- Clock.now
        share <- fractionOf <$> randomBytes 8
        again (continue at share listing)
    Step.Write write continue -> do
        let (path, payload) = request repo number sha write
        result <- Gh.restPost path payload
        at <- Clock.now
        share <- fractionOf <$> randomBytes 8
        again (continue at share result)
    Step.Sleep wait continue -> Clock.sleep wait *> Clock.now >>= again . continue
    Step.Done -> pure (Right ())
    Step.GaveUp why -> pure (Left (stoppedText why))
  where
    again = posting repo number sha

{- | The pull request's reviews and review comments, or why GitHub did not
list them: a list that failed or timed out, or one that is no list of posts.
-}
listPosted ::
    (Gh :> es) => Artifact.Repo -> PrNumber -> Eff es (Either Text Ledger.Observed)
listPosted repo number = runExceptT $ do
    reviews <- listed ReviewList (reviewsPath repo number)
    Ledger.Observed reviews <$> listed CommentList (commentsPath repo number)
  where
    listed listing path@(ApiPath shown) =
        ExceptT $
            Gh.restList path <&> \case
                ListTimeout -> Left ("gh api " <> shown <> ": no list in time")
                ListFailed why -> Left why
                Listed pages ->
                    Bifunctor.first
                        (\why -> "gh api " <> shown <> ": not a list of posts: " <> Text.pack why)
                        (decodePosted listing pages)
