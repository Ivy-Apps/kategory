{- | Whether @state chief merge@ may merge a pull request, decided from what
@state chief watch@ reads: only 'Approved' may be, and a head that changed
since the approval only once chief judged that change. Where 'GitHubDecides', a
'Ready' one may be too, on the user's word, which the kernel cannot check.
-}
module Processes.Chief.Logic.ChiefMerge (
    -- * May it be merged
    Judged (..),
    Verdict (..),
    Mergeable (..),
    Commits (..),
    Refused (..),
    verdict,
    verdictOnceLogged,
    Going (..),
    going,

    -- * What changed since the approval
    changedFrom,
    underConflicts,
    worktreesOf,
    changeFile,
    judgedNote,

    -- * What the merge did
    Landed (..),
    landed,
    Change (..),
) where

import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Event (AgentLaunch (..))
import Processes.Chief.Logic.Lineage (Lineage (..), Member (..), everyRun)
import Processes.Chief.Logic.Pull (
    Approval (..),
    Approver (..),
    PullState (..),
    Said,
 )
import Processes.Chief.Logic.Snapshot (Found (..))
import Run.Event (Envelope (..), launches, placeOf)
import Run.State (RunState (..))
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.MergedTree (Merged (..), TreeId)
import Shared.Stored.StepArtifact (
    NonBlank,
    PrAddress (..),
    Repo,
    Sha,
    nonBlankText,
    prUrl,
    repoKey,
    repoText,
    shaText,
    urlText,
 )
import Shared.Stored.Words (tshow)

-- | Chief read the change since the approval, up to this head, and why it may land.
data Judged = Judged {head :: Sha, why :: NonBlank}
    deriving stock (Eq, Show)

data Verdict
    = AlreadyMerged Sha
    | MayMerge Mergeable
    | Refuse Refused
    deriving stock (Eq, Show)

data Mergeable = ReadyToMerge
    { commits :: Commits
    , words :: [Said]
    -- ^ The approver's, at the approval or later.
    }
    deriving stock (Eq, Show)

-- | The commit approved, and the head there is now: one and the same where 'GitHubDecides'.
data Commits = Commits {approved :: Sha, head :: Sha}
    deriving stock (Eq, Show)

data Refused
    = NotShown
    | NotApproved PullState
    | -- | A run logged it as merged, and GitHub reads otherwise.
      OnlyLogged PullState
    | -- | The head is this one now, not the one judged.
      JudgedOther Sha
    deriving stock (Eq, Show)

verdict :: Maybe Judged -> Approver -> Found -> Verdict
verdict judged named = \case
    NotFound -> Refuse NotShown
    Found head' state -> case standing named head' state of
        Done -> AlreadyMerged head'
        Lacking -> Refuse (NotApproved state)
        Passing approved words'
            | any ((/= head') . (.head)) judged -> Refuse (JudgedOther head')
            | otherwise -> MayMerge (ReadyToMerge (Commits approved head') words')

{- | The verdict on a PR a run logged as merged: only GitHub's word makes it so,
and nobody merges what a run says is done.
-}
verdictOnceLogged :: Approver -> Found -> Verdict
verdictOnceLogged named = \case
    NotFound -> Refuse NotShown
    Found head' state -> case standing named head' state of
        Done -> AlreadyMerged head'
        Lacking -> Refuse (OnlyLogged state)
        Passing _ _ -> Refuse (OnlyLogged state)

-- | What a state is to a merge: one that may go on has the commit that passed.
data Standing = Done | Passing Sha [Said] | Lacking

standing :: Approver -> Sha -> PullState -> Standing
standing named head' = \case
    Merged _ -> Done
    Approved approval words' -> Passing approval.commit words'
    Closed -> Lacking
    OtherBase _ -> Lacking
    Draft -> Lacking
    Conflicting -> Lacking
    Red _ -> Lacking
    ChangesRequested _ -> Lacking
    Commented _ -> Lacking
    ChecksRunning -> Lacking
    CheckMissing _ -> Lacking
    Ready -> case named of
        GitHubDecides -> Passing head' []
        NoApprover _ -> Lacking
        Approver _ -> Lacking
    Blocked _ -> Lacking
    Held _ -> Lacking

-- | How to go on with a PR that may be merged, by what changed since its approval.
data Going change
    = MergeNow
    | -- | Chief judged the change, for this reason: note it, then merge.
      NoteThenMerge NonBlank
    | -- | Nothing is merged until chief judged this change.
      AskJudged change
    deriving stock (Eq, Show)

going :: Maybe Judged -> Maybe change -> Going change
going judged = \case
    Nothing -> MergeNow
    Just change -> maybe (AskJudged change) (NoteThenMerge . (.why)) judged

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
changeFile :: PrAddress -> Commits -> FilePath
changeFile pr commits =
    Text.unpack $
        Text.intercalate
            "-"
            [ Text.replace "/" "-" (repoText pr.repo)
            , tshow pr.number
            , shaText commits.approved
            , shaText commits.head
            ]
            <> ".patch"

-- | The note that chief judged the change, logged before the merge.
judgedNote :: PrAddress -> Commits -> NonBlank -> Text
judgedNote pr commits why =
    Text.unwords
        [ urlText (prUrl pr)
        , "approved at " <> shaText commits.approved
        , "judged at " <> shaText commits.head <> ":"
        , nonBlankText why
        ]

data Landed
    = Landed
    | LandedOther Sha
    | -- | It stands so now and may not be merged: the same call would be refused.
      NotLanded PullState
    | -- | Nothing read tells why: it may be merged still, or no longer shown.
      Unexplained
    deriving stock (Eq, Show)

-- | What a read after the merge of this head tells: gh's own word proves nothing.
landed :: Approver -> Sha -> Found -> Landed
landed named head' = \case
    NotFound -> Unexplained
    Found now state -> case standing named now state of
        Done
            | now == head' -> Landed
            | otherwise -> LandedOther now
        Passing _ _ -> Unexplained
        Lacking -> NotLanded state

-- | What changed since the approval beyond main taken in, whole and per file.
data Change = Change {patch :: Text, stat :: Text}
