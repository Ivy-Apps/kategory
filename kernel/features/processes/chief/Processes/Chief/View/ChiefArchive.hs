{- | The JSON of an archive: GitHub's reply about a PR the session holds, and the
one object the wrapper reads once the gate passes.
-}
module Processes.Chief.View.ChiefArchive (
    parsePrState,
    passJson,
    archiveRefused,
) where

import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Semigroup (sconcat)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (Harness (..))
import Processes.Chief.Logic.ChiefArchive (
    Pass (..),
    PrState (..),
    atWorkText,
 )
import Processes.Chief.Logic.ChiefArchive qualified as ChiefArchive
import Shared.Console (Exit (..), Failure (..))
import Shared.Github.PullRequest qualified as Github (
    PrState (..),
    parsePrState,
 )
import Shared.Show (jsonText)
import Shared.Stored.Artifact (pathText)
import Shared.Stored.Codec (named)
import Shared.Stored.Id (sessionText)
import Shared.Stored.StepArtifact (parseSha)

-- | 'Processes.Chief.Logic.ChiefArchive.prStateQuery''s reply. One that shows no PR is unknown, never closed.
parsePrState :: Value -> PrState
parsePrState =
    either (PrUnknown . ("its reply shows no PR: " <>) . Text.pack) id
        . parseEither shown
  where
    shown = withObject "reply" $ \o -> do
        pr <- o .: "data" >>= (.: "repository") >>= (.: "pullRequest")
        pr .: "state" >>= named "PR state" Github.parsePrState >>= \case
            Github.OpenPr -> pure PrOpen
            Github.ClosedPr -> pure PrClosed
            Github.MergedPr ->
                pr .: "headRefOid"
                    >>= maybe (fail "its head is no sha") (pure . PrMergedAt) . parseSha

{- | The one JSON object the wrapper reads, every key always there:
@refuse_if_live@ refuses only while the session lives, as a dead one works on
nothing.
-}
passJson :: Pass -> Text
passJson pass =
    jsonText
        ( object
            [ "session" .= sessionText pass.session
            , "harness" .= ((\(Harness name) -> name) <$> pass.harness)
            , "transcript" .= (pathText <$> pass.transcript)
            , "unfinished" .= pass.unfinished
            , "refuse_if_live"
                .= (atWorkText pass.releasable <$> NonEmpty.nonEmpty pass.working)
            ]
        )

-- | Every reason chief may not end the session, the first one's as the failure's own.
archiveRefused :: NonEmpty ChiefArchive.Refusal -> Failure
archiveRefused refusals =
    Showing
        { exit = BadInput
        , what = first'.what
        , why = first'.why
        , shown =
            foldMap (\more -> "also " <> more.what <> " - " <> more.why <> "\n") others
        , fixes = ChiefArchive.fixLines (sconcat ((.fixes) <$> said))
        }
  where
    said@(first' :| others) = ChiefArchive.worded <$> refusals
