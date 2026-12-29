-- | A verifier's verdicts, checked against the reviewed code.
module Processes.Handbacks.Workflows.Verdicts (
    verdictsChecked,
    checkVerdicts,
    VerdictsUnread (..),
) where

import Control.Monad qualified as Monad
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Exception (Exception, throwIO, try)
import Facts.Review.Api (
    Quoted (..),
    Ruling (..),
    VerdictBlock (..),
    foundVerdict,
    quoteRefusalIn,
    rulingOf,
 )
import Facts.Review.Api qualified as Finding
import Facts.Review.Api qualified as ReviewLog
import Facts.Review.Api qualified as Verification
import Processes.Handbacks.Data.Derived.Attempt qualified as Attempt (
    Checked (..),
 )
import Processes.Handbacks.Logic.Attempt qualified as Attempt
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Stored.StepArtifact (Sha)
import Shared.Stored.StepArtifact qualified as Event (Branch (..))

{- | Each verifier's verdict, by its finding, passed or refused: refused when
triage did not keep the finding or a Proven Major or Blocker has no reach
('Verification.verdictRefusal'), else when its evidence's quote is not on
its line. The file is read at the reviewed head, or, when the logged diff
deleted it, at the merge base of the head and the diff's base: refused when
that base is unknown or shares no history with the head. The head is
fetched first, as only a verdict with evidence needs it; a fetch that fails
throws 'VerdictsUnread', and any other git failure throws as 'Git.fileAt'
does. Run before the lock; the append must take only a verdict this passed.
-}
checkVerdicts ::
    (Git :> es) =>
    Sha ->
    Maybe Event.Branch ->
    [ReviewLog.DiffFile] ->
    Map Finding.FindingId Finding.Decision ->
    [(Finding.FindingId, Verification.Verification)] ->
    Eff
        es
        [(Finding.FindingId, Either Verification.VerifyRefusal Verification.Verification)]
checkVerdicts head' base files decisions verdicts = do
    Monad.unless (null [() | (_, ToQuote _ _) <- ruled]) $
        Git.fetchCommit head' Git.ShaOnOrigin >>= either (throwIO . VerdictsUnread) pure
    traverse
        ( \(findingId, ruling) ->
            (findingId,) <$> case ruling of
                Ruled result -> pure result
                ToQuote evidence verdict ->
                    maybe (Right verdict) Left . quoteRefusalIn evidence <$> quotedIn evidence
        )
        ruled
  where
    ruled =
        [ (findingId, rulingOf (Map.lookup findingId decisions) verdict)
        | (findingId, verdict) <- verdicts
        ]
    deleted = [file.path | file <- files, file.change == ReviewLog.Deleted]
    quotedIn evidence
        | evidence.path `elem` deleted =
            maybe (pure Nothing) (Git.mergeBase head') base
                >>= maybe (pure NoBaseCommit) (fmap ReadAt . (`Git.fileAt` evidence.path))
        | otherwise = ReadAt <$> Git.fileAt head' evidence.path

-- | Why the verdicts' check read nothing: the head did not fetch.
newtype VerdictsUnread = VerdictsUnread Text
    deriving stock (Show)

instance Exception VerdictsUnread

{- | A verifier's hand-back on a group of these findings, its verdicts
checked as 'checkVerdicts' checks them, against the decisions on the
group's findings alone: a verdict on any other is refused as not kept.
A head that does not fetch, or a
review that logged none, checks nothing ('Attempt.Unread'): the attempt fails.
-}
verdictsChecked ::
    (Git :> es) =>
    ReviewLog.ReviewLog ->
    NonEmpty Finding.FindingId ->
    Text ->
    Eff es Attempt.Checked
verdictsChecked review findings message = case ReviewLog.diffOf review of
    Just ReviewLog.Diff {base, headSha = Just head', files} ->
        either (\(VerdictsUnread why) -> Attempt.Unread why) Attempt.Checked
            <$> try
                ( checkVerdicts
                    head'
                    base
                    files
                    ( Map.restrictKeys
                        (ReviewLog.triagedDecisions review)
                        (Set.fromList (toList findings))
                    )
                    (Map.toList (foundVerdict <$> (Attempt.verdictsOf findings message).verdicts))
                )
    _ -> pure (Attempt.Unread "the review logged no reviewed head")
