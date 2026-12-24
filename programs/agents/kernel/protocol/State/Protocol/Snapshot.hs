{- | What a chief acts on, as data: what waits on the user, where each PR
handed over stands, and what stands in every PR's way. And when a watch prints
a line of it. No row reads the clock, so none comes or leaves by time alone.
-}
module State.Protocol.Snapshot (
    -- * The snapshot
    Snapshot (..),
    PullRow (..),
    PullRead (..),
    Found (..),
    snapshot,
    wentOnSince,

    -- * The watch
    Watch,
    watchFrom,
    seenBy,
    Attempt (..),
    Step (..),
    watchStep,
    watchLengthText,
) where

import Data.List (nub)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)
import Numeric.Natural (Natural)
import State.FlowName (LedFlow (..))
import State.Protocol.Lineage (
    Lineage (..),
    Member (..),
    endedFor,
    lastMoved,
 )
import State.Protocol.Pull (Approver, PullState (..))
import State.Protocol.Waiting (
    Lead (..),
    OpenQuestion,
    OverRun,
    Root,
    leadOf,
    openQuestions,
    overRuns,
    rootOf,
    usersRoots,
 )
import State.Run.Event (SessionId, Start (..))
import State.Run.Fold qualified as Fold
import State.Show (tshow)
import State.Step.Artifact (Repo, RunFlow (..), Sha, Url)

-- * The snapshot

data Snapshot = Snapshot
    { approver :: Approver
    , questions :: [OpenQuestion]
    , over :: [OverRun]
    , pulls :: [PullRow]
    , redMains :: [Repo]
    , notFound :: [Url]
    -- ^ The PRs handed over that GitHub does not show this account, each once.
    }
    deriving stock (Eq, Show)

data PullRow = PullRow
    { state :: PullState
    , root :: Root
    , session :: Maybe SessionId
    -- ^ The one that leads the root run.
    , url :: Url
    , head :: Sha
    }
    deriving stock (Eq, Show)

-- | A PR of 'State.Protocol.Waiting.readyPrs', its root, and what GitHub said of it.
data PullRead = PullRead {owner :: Lineage, url :: Url, found :: Found}
    deriving stock (Show)

data Found
    = NotFound
    | -- | Its head, and where it stands.
      Found Sha PullState
    deriving stock (Eq, Show)

{- | The snapshot for the chief whose run started then, from every root run, the
approver as 'State.Protocol.Pull.independentOf' left it, and one whole read
of GitHub: the repositories whose default branch is red, and the PRs.
-}
snapshot :: UTCTime -> Approver -> [Member] -> [Repo] -> [PullRead] -> Snapshot
snapshot chiefStarted approver members redMains reads' =
    Snapshot
        { approver
        , questions = concatMap openQuestions (usersRoots members)
        , over = overRuns members
        , pulls =
            [ PullRow
                { state
                , root = rootOf pull.owner
                , session = (.session) <$> leadOf pull.owner.logged
                , url = pull.url
                , head = head'
                }
            | pull <- reads'
            , Found head' state <- [pull.found]
            , hasRow (isNews chiefStarted (ended pull.owner) pull.owner) state
            ]
        , redMains
        , notFound = nub [pull.url | pull <- reads', NotFound <- [pull.found]]
        }
  where
    ended = endedFor [root | Read root <- members]

-- | Whether a PR in this state asks for anyone, a merged one if its merge is news.
hasRow :: (UTCTime -> Bool) -> PullState -> Bool
hasRow news = \case
    Merged at -> news at
    Closed -> False
    OtherBase -> False
    Draft -> False
    ChecksRunning -> False
    Conflicting -> True
    Red _ -> True
    ChangesRequested _ -> True
    Commented _ -> True
    CheckMissing _ -> True
    Ready -> True
    Blocked _ -> True
    Held _ -> True
    Approved {} -> True

{- | Whether a merge at this time came since the chief started and its owner's
log does not show yet that it was told: one over has its session, which this
says ended or not, archived, and one that goes on moves after it. But a 10x moves for
its sibling tasks too, so while it goes on only its own word tells: once it logs
the merge it holds no ready PR any more, and never gets here.

Known gap: any other owner that goes on, as an architect, counts as told once it
moves for another reason.
-}
isNews :: UTCTime -> (SessionId -> Bool) -> Lineage -> UTCTime -> Bool
isNews chiefStarted ended owner mergedAt = mergedAt >= chiefStarted && not told
  where
    told
        | Fold.over owner.state =
            any (ended . (.session)) (leadOf owner.logged)
        | otherwise = wentOnSince owner mergedAt

-- | Whether an owner that goes on shows in its log that it knows of the merge at this time.
wentOnSince :: Lineage -> UTCTime -> Bool
wentOnSince owner mergedAt = case owner.state.start.flow of
    Leads TenX -> False
    Leads Engineer -> moved
    Leads Architect -> moved
    Leads Upgrader -> moved
    Leads Fleet -> moved
    Reviews _ _ -> moved
  where
    moved = lastMoved owner.logged > mergedAt

-- * The watch

-- | A watch between two reads. All it does with a line is compare it, so a line's hash will do.
data Watch line = Watch
    { known :: Maybe (Set line)
    {- ^ What the chief has seen, less each line that has left since: one that
    comes back is news. 'Nothing' for a chief that has seen no snapshot.
    -}
    , ends :: UTCTime
    , candidates :: Set line
    -- ^ The new lines the last read found.
    , failures :: Natural
    -- ^ In a row.
    }
    deriving stock (Eq, Show)

-- | The watch that starts now, for a chief that has seen this.
watchFrom :: UTCTime -> Maybe (Set line) -> Watch line
watchFrom now known =
    Watch
        { known
        , ends = addUTCTime watchLength now
        , candidates = Set.empty
        , failures = 0
        }

-- | What the chief has seen that has not left since: what its next watch starts from.
seenBy :: Watch line -> Set line
seenBy watch = fromMaybe Set.empty watch.known

-- | How one read of the logs and GitHub went.
data Attempt line
    = Got (Set line)
    | ReadFailed
    | -- | GitHub answers no more until then.
      LimitedUntil UTCTime
    deriving stock (Eq, Show)

-- | The last set of each end is what the chief has seen then ('seenBy').
data Step line
    = -- | Sleep this long, then read again.
      ReadAgain NominalDiffTime (Watch line)
    | -- | Print these lines of the read, and end.
      Print (Set line) (Set line)
    | TimeIsUp (Set line)
    | -- | Too many failures in a row.
      GiveUp (Set line)
    deriving stock (Eq, Show)

{- | What a watch does after a read that ended now. A new line is printed once a
second read in a row finds it, so a check that registers late wakes nobody.
Each line waits for its own second read: others that keep changing do not hold
it up, and one not confirmed yet stays unseen, for the next watch to print.
With no snapshot seen yet, the first read is printed whole.
-}
watchStep ::
    (Ord line) => UTCTime -> Watch line -> Attempt line -> Step line
watchStep now watch = \case
    Got found -> case watch.known of
        Nothing -> Print found found
        Just seen
            | not (Set.null confirmed) -> Print confirmed (known <> confirmed)
            | Set.null new -> again pollGap standing
            | otherwise -> again confirmGap standing {candidates = new}
          where
            known = Set.intersection seen found
            new = Set.difference found known
            confirmed = Set.intersection new watch.candidates
            standing = calm {known = Just known}
    ReadFailed
        | failures >= failuresToGiveUp -> GiveUp (seenBy watch)
        | otherwise ->
            again (min longestGap (pollGap * 2 ^ watch.failures)) calm {failures}
    -- At least a poll's wait: a reset just past must not make the watch spin.
    LimitedUntil reset ->
        again (max pollGap (diffUTCTime reset now)) watch {candidates = Set.empty}
  where
    calm = watch {candidates = Set.empty, failures = 0}
    failures = watch.failures + 1
    again gap next
        | now >= watch.ends = TimeIsUp (seenBy next)
        | otherwise = ReadAgain (min gap (diffUTCTime watch.ends now)) next

-- | Under the two hours a harness lets a command run.
watchLength :: NominalDiffTime
watchLength = 110 * 60

-- | It in whole minutes, @110 minutes@.
watchLengthText :: Text
watchLengthText = tshow (round (watchLength / 60) :: Int) <> " minutes"

pollGap, confirmGap, longestGap :: NominalDiffTime
pollGap = 60
confirmGap = 15
longestGap = 5 * 60

failuresToGiveUp :: Natural
failuresToGiveUp = 5
