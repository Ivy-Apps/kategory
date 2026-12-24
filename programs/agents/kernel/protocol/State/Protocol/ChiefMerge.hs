{- | Whether @state chief merge@ may merge a pull request, decided from what
@state chief watch@ reads: only 'Approved' may be, and a head that changed
since the approval only once chief judged that change.
-}
module State.Protocol.ChiefMerge (
    -- * May it be merged
    Judged (..),
    Verdict (..),
    Mergeable (..),
    Refused (..),
    verdict,

    -- * What changed since the approval
    changedFrom,
    underConflicts,
    worktreesOf,
    changeFile,
    judgedNote,

    -- * What the merge did
    Landed (..),
    landed,
) where

import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Artifact (AbsPath)
import State.MergedTree (Merged (..), TreeId)
import State.Protocol.Lineage (Lineage (..), Member (..), everyRun)
import State.Protocol.Pull (Approval (..), PullState (..), Said)
import State.Protocol.Snapshot (Found (..))
import State.Run.Event (AgentLaunch (..), Envelope (..), launches, placeOf)
import State.Run.Fold (RunState (..))
import State.Show (tshow)
import State.Step.Artifact (
    NonBlank,
    PrAddress (..),
    Repo,
    Sha,
    Url,
    nonBlankText,
    repoKey,
    repoText,
    shaText,
    urlText,
 )

-- | Chief read the change since the approval, up to this head, and why it may land.
data Judged = Judged {head :: Sha, why :: NonBlank}
    deriving stock (Eq, Show)

data Verdict
    = AlreadyMerged Sha
    | MayMerge Mergeable
    | Refuse Refused
    deriving stock (Eq, Show)

data Mergeable = Mergeable
    { approved :: Sha
    , head :: Sha
    , words :: [Said]
    -- ^ The approver's, at the approval or later.
    }
    deriving stock (Eq, Show)

data Refused
    = NotShown
    | NotApproved PullState
    | -- | The head is this one now, not the one judged.
      JudgedOther Sha
    deriving stock (Eq, Show)

verdict :: Maybe Judged -> Found -> Verdict
verdict judged = \case
    NotFound -> Refuse NotShown
    Found _ (Merged _ head') -> AlreadyMerged head'
    Found _ (Approved approval head' words')
        | any ((/= head') . (.head)) judged -> Refuse (JudgedOther head')
        | otherwise -> MayMerge (Mergeable approval.commit head' words')
    Found _ state -> Refuse (NotApproved state)

{- | The tree to read the change to the head's tree from. Nothing: the head is
what was approved, with main taken in at most.
-}
changedFrom :: Merged -> TreeId -> Maybe TreeId
changedFrom merged headTree = case merged of
    Clean tree
        | tree == headTree -> Nothing
        | otherwise -> Just tree
    Conflicted tree _ -> Just tree

{- | What chief reads of the change, a diff from the merge's tree: under every
conflict git reported, since the diff misses one the head settled as that tree
holds it.
-}
underConflicts :: Merged -> Text -> Text
underConflicts merged diff = case merged of
    Clean _ -> diff
    Conflicted _ report ->
        "in conflict with main, settled by the head:\n" <> report <> "\n" <> diff

-- | Where the runs and the agents they launched worked on this repository, still there or not.
worktreesOf :: Repo -> [Member] -> [AbsPath]
worktreesOf repo members =
    nub
        [ worktree
        | Read root <- members
        , run <- everyRun root
        , (worktree, Just of') <-
            placeOf run.state.start run.logged
                : [ (launch.worktree, Just launch.repo)
                  | launch <- launches (foldMap (pure . (.event)) run.logged)
                  ]
        , repoKey of' == repoKey repo
        ]

-- | The name of the file that holds the change: another change, another name.
changeFile :: PrAddress -> Mergeable -> FilePath
changeFile pr mergeable =
    Text.unpack $
        Text.intercalate
            "-"
            [ Text.replace "/" "-" (repoText pr.repo)
            , tshow pr.number
            , shaText mergeable.approved
            , shaText mergeable.head
            ]
            <> ".patch"

-- | The note that chief judged the change, logged before the merge.
judgedNote :: Url -> Mergeable -> NonBlank -> Text
judgedNote url mergeable why =
    Text.unwords
        [ urlText url
        , "approved at " <> shaText mergeable.approved
        , "judged at " <> shaText mergeable.head <> ":"
        , nonBlankText why
        ]

data Landed = Landed | LandedOther Sha | NotLanded
    deriving stock (Eq, Show)

-- | What a read after the merge of this head tells: gh's own word proves nothing.
landed :: Sha -> Found -> Landed
landed head' = \case
    Found _ (Merged _ merged)
        | merged == head' -> Landed
        | otherwise -> LandedOther merged
    Found _ _ -> NotLanded
    NotFound -> NotLanded
