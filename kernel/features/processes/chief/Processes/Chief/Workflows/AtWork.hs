-- | Which sessions are at work, or take messages now.
module Processes.Chief.Workflows.AtWork (
    ownersAtWork,
    leadReach,
) where

import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (listToMaybe, mapMaybe)
import Effectful (Eff, (:>))
import GHC.Records (HasField)
import Processes.Chief.Effects.Sessions (
    SessionState (..),
    Sessions,
    sessionReach,
    sessionState,
 )
import Processes.Chief.Effects.Sessions qualified as Reach (Reach (..))
import Processes.Chief.Logic.DeadRuns qualified as DeadRuns
import Processes.Chief.Logic.Lineage (Lineage (..))
import Processes.Chief.Logic.Pull (
    Approvable (branch),
    Gated (..),
    Hold (..),
    OwnerAtWork (..),
 )
import Processes.Chief.Logic.Pull.Reads qualified as Reads
import Processes.Chief.Logic.Waiting (Lead (..))
import Processes.Chief.Workflows.Runs (Runs (..), membersOf, unreadRootsOf)
import Shared.Stored.StepArtifact (Branch (..), prAddress)
import Shared.Stored.StepArtifact qualified as Artifact

-- | Who may be at work on each approved PR. Its sessions are asked for only when nothing else holds it up.
ownersAtWork ::
    (HasField "url" pr Artifact.Url, Sessions :> es) =>
    Runs ->
    [((owner, pr), Maybe Reads.Stands)] ->
    Eff es [(Artifact.Url, OwnerAtWork)]
ownersAtWork runs pulls =
    sequenceA
        [ (pr.url,)
            <$> maybe
                (ownerAtWork <$> sessionsNow approvable.branch pr.url)
                (pure . OnHold)
                (Reads.holdInLogs (membersOf runs) pr.url)
        | ((_, pr), Just stands) <- pulls
        , NeedsOwner approvable <- [stands.gated]
        ]
  where
    -- Nothing for a run no session took over.
    sessionsNow ::
        (Sessions :> es) => Branch -> Artifact.Url -> Eff es [Maybe SessionState]
    sessionsNow branch url =
        traverse (traverse sessionState) $
            map (fmap (.session)) (Reads.leadsOf (membersOf runs) url)
                <> map
                    Just
                    ( foldMap
                        (Reads.unloggedOn runs.launched (unreadRootsOf runs) branch)
                        (prAddress url)
                    )

{- | Whether one of the sessions that may work on a PR is at work: only
one idle or proven dead is not. A run no session took over tells nothing.
-}
ownerAtWork :: [Maybe SessionState] -> OwnerAtWork
ownerAtWork =
    maybe NobodyAtWork OnHold
        . listToMaybe
        . mapMaybe (maybe (Just SessionUnreadable) holdOf)
  where
    holdOf = \case
        Idle -> Nothing
        Dead -> Nothing
        AtWork _ -> Just SomeoneAtWork
        CannotTell _ -> Just SessionUnreadable

-- | Where the session that leads the run takes messages just now: the first of 'leadsToTell' not gone.
leadReach :: (Sessions :> es) => Lineage -> Eff es Reach.Reach
leadReach root = case nonEmpty (DeadRuns.leadsToTell root.logged) of
    Nothing -> pure (Reach.Unreached "no session took it over yet")
    Just toTry -> foldr1 orElse <$> traverse sessionReach toTry
  where
    orElse first' next' = case first' of
        Reach.Gone -> next'
        Reach.ReachedAt _ -> first'
        Reach.Unreached _ -> first'
