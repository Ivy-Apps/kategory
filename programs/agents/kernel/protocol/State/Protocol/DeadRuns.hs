{- | The user's root runs whose session is gone while the run was not closed.
Every doubt counts a run as not dead.
-}
module State.Protocol.DeadRuns (
    DeadRuns (..),
    deadRuns,
    grace,
) where

import Data.List (isPrefixOf, partition)
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, nominalDay)
import State.Artifact (AbsPath, absPathText)
import State.FlowName (LedFlow (Fleet))
import State.Protocol.ChiefArchive (Target (..))
import State.Protocol.Lineage (
    Lineage (..),
    Member (Read),
    endedSessions,
    everyRun,
 )
import State.Protocol.LiveSessions (LiveSession (..), LiveSessions (..))
import State.Protocol.Waiting (Lead (..), leadOf, treeActivity, usersRoots)
import State.Run.Event (Start (..))
import State.Run.Fold (RunState (..))
import State.Run.Fold qualified as Fold
import State.Step.Artifact (RunFlow (Leads))
import System.FilePath (splitDirectories)

data DeadRuns = DeadRuns
    { closable :: [Target]
    -- ^ Quiet for 'grace'.
    , young :: [Target]
    -- ^ Quiet for less.
    }

-- | How long a dead run stays open, as its user may still come back to it.
grace :: NominalDiffTime
grace = nominalDay

{- | The dead runs among these roots, in their order. A child run this kernel
cannot read has no say in how quiet its root is: its agent ran in the root's
session, which is gone.
-}
deadRuns :: UTCTime -> LiveSessions -> [Member] -> DeadRuns
deadRuns now live members = DeadRuns {closable, young}
  where
    (closable, young) =
        partition
            ((>= grace) . diffUTCTime now . treeActivity . (.named))
            [ Target root lead.session
            | root <- usersRoots members
            , root.state.start.flow /= Leads Fleet
            , Just lead <- [leadOf root.logged]
            , isGone live lead
            , not (Fold.over root.state && lead.session `Set.member` ended)
            ]
    -- Over every run: a session's one end may be in the log of another run it led.
    ended = endedSessions [run.logged | Read root <- members, run <- everyRun root]

-- | Whether these sessions prove that this one does not run.
isGone :: LiveSessions -> Lead -> Bool
isGone live lead =
    maybe False (`isBelow` live.root) lead.transcript
        && lead.session `notElem` map (.id) live.sessions

{- | By their names alone: a path that reaches the directory through a symlink
is not below it here.
-}
isBelow :: AbsPath -> AbsPath -> Bool
isBelow path dir =
    ".." `notElem` parts && splitDirectories (absPathText dir) `isPrefixOf` parts
  where
    parts = splitDirectories (absPathText path)
