{- | Where a pull request stands, from facts GitHub gave: the one function
@chief watch@ prints and @chief merge@ obeys. Only 'Approved' may be merged.
Whatever is unknown falls short of it, but for one gap: words in a review
GitHub cut from its reply are not seen ("Processes.Chief.Logic.Pull.Query").
-}
module Processes.Chief.Logic.Pull (
    -- * The facts
    RepoFacts (..),
    Required (..),
    PullFacts (..),
    Stage (..),
    Elsewhere (..),
    OpenFacts (..),
    Mergeability (..),
    Block (..),
    Opinion (..),
    ReviewVerdict (..),
    Said (..),
    lastTouched,

    -- * Checks
    Reported (..),
    Source (..),
    Outcome (..),
    Check (..),
    gating,
    mainRed,
    awaitedSince,

    -- * The approver
    Approver (..),
    WhyNoApprover (..),
    parseApprover,
    independentOf,
    mergeGoOf,

    -- * The state
    PullState (..),
    Approval (..),
    Gated (..),
    Approvable (branch),
    gates,
    gatesBehindConflict,
    OwnerAtWork (..),
    Hold (..),
    settle,

    -- * The sighting
    seenAs,
) where

import Control.Applicative (asum, (<|>))
import Control.Arrow ((&&&))
import Control.Monad (guard, mfilter)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Facts.Roadmap.Api qualified as Roadmap
import Numeric.Natural (Natural)
import Processes.RoadmapCommands.Api (MergeGo (..))
import Shared.Stored.Login (Login (..))
import Shared.Stored.StepArtifact (Branch, Sha)

-- * The facts

data RepoFacts = RepoFacts
    { viewer :: Login
    -- ^ The account that asks: the agents'.
    , defaultBranch :: Branch
    , required :: [Required]
    -- ^ The checks the default branch requires.
    , mainHead :: Sha
    , mainChecks :: [Reported]
    -- ^ The checks of the default branch's head.
    }
    deriving stock (Eq, Show)

-- | A required check: from this app alone when it names one.
data Required = Required {name :: Text, app :: Maybe Natural}
    deriving stock (Eq, Show)

data PullFacts = PullFacts {head :: Sha, stage :: Stage}
    deriving stock (Eq, Show)

-- | How far the PR is, with the facts that count there.
data Stage
    = MergedAt UTCTime
    | ClosedUnmerged
    | -- | Its base is not the default branch, and how far it is there.
      BasedOn Branch Elsewhere
    | InDraft
    | UpForMerge OpenFacts
    deriving stock (Eq, Show)

-- | How far a PR on another base is.
data Elsewhere
    = OpenThere
    | DraftThere
    | -- | Merged into that base, or closed.
      OverThere
    deriving stock (Bounded, Enum, Eq, Show)

data OpenFacts = OpenFacts
    { branch :: Branch
    -- ^ Its head branch.
    , mergeability :: Mergeability
    , checks :: [Reported]
    , opinions :: [Opinion]
    -- ^ The newest of each account with write access.
    , said :: [Said]
    , saidSince :: Maybe UTCTime
    -- ^ GitHub left out comments last touched up to this time. Nothing: it gave them all.
    , pushes :: [(Login, UTCTime)]
    -- ^ Who pushed the head, and when a check suite first saw it.
    , otherSuites :: [UTCTime]
    -- ^ When each check suite of the head that names no pusher first saw it.
    , committed :: Maybe UTCTime
    -- ^ When the head was committed.
    , baseChanged :: Maybe UTCTime
    }
    deriving stock (Eq, Show)

-- | GitHub's own word on whether it merges the PR.
data Mergeability = Mergeable | Conflicted | Barred Block
    deriving stock (Eq, Show)

-- | Why GitHub refuses a merge that has no conflict.
data Block
    = BehindMain
    | -- | A rule of the repository, as a required check or review. GitHub does not say which.
      ByRule
    deriving stock (Bounded, Enum, Eq, Show)

data Opinion = Opinion
    { author :: Maybe Login
    , verdict :: ReviewVerdict
    , at :: UTCTime
    , commit :: Maybe Sha
    }
    deriving stock (Eq, Show)

data ReviewVerdict = Approves | WantsChanges
    deriving stock (Eq, Show)

-- | One comment, or one review with words. An account since deleted has no login.
data Said = Said
    { author :: Maybe Login
    , at :: UTCTime
    , edited :: Maybe UTCTime
    , texts :: [Text]
    }
    deriving stock (Eq, Show)

-- * Checks

-- | One run of a check.
data Reported = Reported
    { name :: Text
    , source :: Source
    , started :: Maybe UTCTime
    , outcome :: Outcome
    }
    deriving stock (Eq, Show)

-- | With the name, what makes two runs one check run again.
data Source
    = CheckRun {app :: Maybe Natural, workflow :: Maybe Text, event :: Maybe Text}
    | CommitStatus
    deriving stock (Eq, Ord, Show)

-- | From the best to the worst.
data Outcome = Passed | Unfinished | Cancelled | Failed
    deriving stock (Bounded, Enum, Eq, Ord, Show)

data Check = Missing | Outcome Outcome
    deriving stock (Eq, Show)

-- | The checks that decide: the required ones, or with none required every reported one.
gating :: [Required] -> [Reported] -> [(Text, Check)]
gating required reported = case required of
    [] -> [(name, Outcome outcome) | ((name, _), outcome) <- latestOf reported]
    _ -> requiredChecks required reported

-- | Each required check, with the worst outcome of all that match it.
requiredChecks :: [Required] -> [Reported] -> [(Text, Check)]
requiredChecks required reported =
    [(check.name, worst (matching check)) | check <- required]
  where
    worst = maybe Missing (Outcome . maximum) . NonEmpty.nonEmpty
    matching check =
        [ outcome
        | ((name, source), outcome) <- latestOf reported
        , name == check.name
        , from check.app source
        ]
    from wanted source = case (wanted, source) of
        (Nothing, _) -> True
        (Just _, CheckRun app _ _) -> app == wanted
        (Just _, CommitStatus) -> False

-- | What each check says now, by its name and source.
latestOf :: [Reported] -> [((Text, Source), Outcome)]
latestOf reported =
    Map.toList (latestOutcome <$> Map.fromListWith (<>) (map keyed reported))
  where
    keyed run = ((run.name, run.source), NonEmpty.singleton run)

{- | What the runs of one check say: the newest start, as @gh pr checks@ picks
it, the worst of equals, but unfinished while any of them is.
-}
latestOutcome :: NonEmpty Reported -> Outcome
latestOutcome runs
    | Unfinished `elem` fmap (.outcome) runs = Unfinished
    | otherwise = snd . maximum . fmap ((.started) &&& (.outcome)) $ runs

-- | Whether a check of the default branch failed. One pending or cancelled is not red.
mainRed :: RepoFacts -> Bool
mainRed repo = Outcome Failed `elem` map snd (gating repo.required repo.mainChecks)

{- | Since when the PR waits for the checks that decide: the oldest wait of
those unfinished, each from its own start, so one run again waits anew. One
that never started waits since the push. A missing one waits for all that run,
as in 'gates'.
-}
awaitedSince :: [Required] -> OpenFacts -> Maybe UTCTime
awaitedSince required open =
    minimum <$> NonEmpty.nonEmpty (catMaybes waits)
  where
    waits = case filter awaited open.checks of
        [] -> [pushedAt open]
        runs -> [max run.started (pushedAt open) | run <- runs]
    awaited run = run.outcome == Unfinished && (oneMissing || decides run)
    oneMissing = Missing `elem` map snd (gating required open.checks)
    decides run = Outcome Unfinished `elem` map snd (gating required [run])

{- | When the head was pushed, as near as GitHub tells: when its first check
suite saw it, else when it was committed.
-}
pushedAt :: OpenFacts -> Maybe UTCTime
pushedAt open =
    (minimum <$> NonEmpty.nonEmpty (map snd open.pushes <> open.otherSuites))
        <|> open.committed

-- * The approver

-- | Whose approval a merge needs.
data Approver
    = {- | No approver is set up here, as where the agents use the user's own account,
      which cannot approve its own PR. No PR is ever 'Approved' then.
      -}
      GitHubDecides
    | -- | One is meant to be, and none can be told: nothing merges.
      NoApprover WhyNoApprover
    | -- | The one account whose approval counts.
      Approver Login
    deriving stock (Eq, Show)

data WhyNoApprover
    = NotNamed
    | -- | What is written is not one login.
      NotOneLogin
    | -- | The agents' own account: they would approve themselves.
      IsTheAgent
    deriving stock (Bounded, Enum, Eq, Show)

{- | The approver a file names, from its text: 'Nothing' for no file. GitHub's
logins are letters, digits and hyphens, and an underscore in a managed one.
-}
parseApprover :: Maybe Text -> Approver
parseApprover text = case Text.words <$> text of
    Nothing -> GitHubDecides
    Just [] -> NoApprover NotNamed
    Just [login] | Text.all inLogin login -> Approver (Login login)
    Just _ -> NoApprover NotOneLogin
  where
    inLogin c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ['-', '_']

-- | The approver, unless it is this account, the agents'.
independentOf :: Login -> Approver -> Approver
independentOf viewer = \case
    GitHubDecides -> GitHubDecides
    NoApprover why -> NoApprover why
    Approver login
        | login == viewer -> NoApprover IsTheAgent
        | otherwise -> Approver login

-- | Who gives a ready PR of the roadmap its go, by whose approval a merge needs.
mergeGoOf :: Approver -> MergeGo
mergeGoOf = \case
    GitHubDecides -> ByUsersWord
    NoApprover _ -> ByApprover
    Approver _ -> ByApprover

-- * The state

data PullState
    = Merged UTCTime
    | Closed
    | OtherBase Elsewhere
    | Draft
    | Conflicting
    | Red (NonEmpty Text)
    | -- | With when the approver last wrote: more words are another state.
      ChangesRequested UTCTime
    | -- | With when the approver last wrote, or up to when GitHub left words out.
      Commented UTCTime
    | ChecksRunning
    | CheckMissing (NonEmpty Text)
    | Ready
    | -- | Approved, and GitHub refuses the merge for a reason no required check tells.
      Blocked Block
    | Held Hold
    | -- | With what the approver wrote at the approval or later.
      Approved Approval [Said]
    deriving stock (Eq, Show)

data Approval = Approval {commit :: Sha, at :: UTCTime}
    deriving stock (Eq, Show)

{- | A state, or a PR that lacks only the word of who works on it: 'Approved'
is out of reach until 'settle' is told.
-}
data Gated = Settled PullState | NeedsOwner Approvable
    deriving stock (Eq, Show)

-- | An approved PR, with its head branch, which tells who may be at work on it.
data Approvable = Approvable {branch :: Branch, approval :: Approval, words :: [Said]}
    deriving stock (Eq, Show)

-- | How far a PR is. Only one up for merge has gates to pass.
gates :: Approver -> RepoFacts -> PullFacts -> Gated
gates named repo pull = case pull.stage of
    MergedAt at -> Settled (Merged at)
    ClosedUnmerged -> Settled Closed
    BasedOn _ there -> Settled (OtherBase there)
    InDraft -> Settled Draft
    UpForMerge open -> openGates repo.viewer repo.required approver open
  where
    approver = case independentOf repo.viewer named of
        GitHubDecides -> Nothing
        NoApprover _ -> Nothing
        Approver login -> Just login

{- | 'gates' with a conflict taken off the PR: 'gates' names one state alone, so
the conflict hides there whatever else keeps the PR from its merge.
-}
gatesBehindConflict :: Approver -> RepoFacts -> PullFacts -> Gated
gatesBehindConflict named repo pull = gates named repo $ case pull.stage of
    MergedAt _ -> pull
    ClosedUnmerged -> pull
    BasedOn _ _ -> pull
    InDraft -> pull
    UpForMerge open ->
        pull {stage = UpForMerge open {mergeability = conflictOff repo.required open}}

{- | GitHub's word on the merge, but for a conflict. Of a PR in conflict it says
nothing more, so there the required checks tell: it bars a merge until they passed.
-}
conflictOff :: [Required] -> OpenFacts -> Mergeability
conflictOff required open = case open.mergeability of
    Mergeable -> Mergeable
    Barred block -> Barred block
    Conflicted
        | all ((== Outcome Passed) . snd) (requiredChecks required open.checks) ->
            Mergeable
        | otherwise -> Barred ByRule

{- | An approved PR may be merged exactly when GitHub merges it, so a check it
does not require holds nothing up. Else, the first gate that does not hold.
-}
openGates :: Login -> [Required] -> Maybe Login -> OpenFacts -> Gated
openGates viewer required approver open =
    case (open.mergeability, countedApproval approver open) of
        (Conflicted, _) -> Settled Conflicting
        (_, Just _) | Just wrote <- lateWords -> Settled (Commented wrote)
        (Mergeable, Just approval) ->
            NeedsOwner (Approvable open.branch approval (wordsSince approval.at))
        (Barred block, Just _) ->
            firstOf (requiredChecks required open.checks) [] (Blocked block)
        (_, Nothing) ->
            firstOf
                (gating required open.checks)
                [ ChangesRequested <$> unansweredChanges viewer approver open
                , Commented <$> lateWords
                ]
                Ready
  where
    lateWords = unansweredWords viewer approver open
    wordsSince at = filter ((>= at) . lastTouched) (wordsOf approver open)
    firstOf checks asked end =
        Settled . fromMaybe end . asum $
            [Red <$> namesOf (`elem` [Outcome Failed, Outcome Cancelled])]
                <> asked
                <> [ChecksRunning <$ guard running, CheckMissing <$> namesOf (== Missing)]
      where
        namesOf bad = NonEmpty.nonEmpty (nubOrd [name | (name, check) <- checks, bad check])
        -- A required check may only report once others end, so a missing one waits for them.
        running =
            Outcome Unfinished `elem` map snd checks
                || Missing `elem` map snd checks
                    && Unfinished `elem` map (.outcome) open.checks

-- | The approver's approval, unless it names no commit or the base changed since.
countedApproval :: Maybe Login -> OpenFacts -> Maybe Approval
countedApproval approver open = do
    opinion <- opinionOf Approves approver open
    commit <- opinion.commit
    guard (all (opinion.at >) open.baseChanged)
    pure (Approval commit opinion.at)

-- | When the approver last wrote, while the changes they want wait for an answer.
unansweredChanges :: Login -> Maybe Login -> OpenFacts -> Maybe UTCTime
unansweredChanges viewer approver open = do
    wanted <- (.at) <$> opinionOf WantsChanges approver open
    guard (unanswered viewer open wanted)
    pure (maximum (wanted :| map lastTouched (wordsOf approver open)))

{- | When the approver last wrote, while those words wait for an answer. An
approval settles the words before it and its own: it was given with them. It
needs every comment after it to be known: else, up to when some are not.
-}
unansweredWords :: Login -> Maybe Login -> OpenFacts -> Maybe UTCTime
unansweredWords viewer approver open = case (.at) <$> opinionOf Approves approver open of
    Nothing -> waiting
    Just approved ->
        mfilter (> approved) waiting <|> mfilter (> approved) open.saidSince
  where
    waiting = mfilter (unanswered viewer open) newest
    newest = maximum <$> NonEmpty.nonEmpty (map lastTouched (wordsOf approver open))

{- | Whether the agents' account neither pushed the head nor wrote after this
time. An edit is no answer: a bot edits its old comments. A push no check
suite saw has no time, so it answers nothing.
-}
unanswered :: Login -> OpenFacts -> UTCTime -> Bool
unanswered viewer open at = not (any (> at) (replies <> pushed))
  where
    replies = [words'.at | words' <- open.said, words'.author == Just viewer]
    pushed =
        foldMap
            (pure . minimum)
            (NonEmpty.nonEmpty [time | (login, time) <- open.pushes, login == viewer])

opinionOf :: ReviewVerdict -> Maybe Login -> OpenFacts -> Maybe Opinion
opinionOf verdict approver open = do
    login <- approver
    find (\o -> o.author == Just login && o.verdict == verdict) open.opinions

wordsOf :: Maybe Login -> OpenFacts -> [Said]
wordsOf approver open =
    [words' | isJust approver, words' <- open.said, words'.author == approver]

lastTouched :: Said -> UTCTime
lastTouched words' = maybe words'.at (max words'.at) words'.edited

-- | Who works on the PR now, as far as its owner's runs and sessions tell.
data OwnerAtWork = NobodyAtWork | OnHold Hold
    deriving stock (Eq, Show)

-- | Why an approved PR waits.
data Hold
    = SomeoneAtWork
    | -- | A run that holds it, or one below, cannot be read.
      RunUnreadable
    | -- | Whether its session is idle cannot be told.
      SessionUnreadable
    deriving stock (Bounded, Enum, Eq, Show)

settle :: Approvable -> OwnerAtWork -> PullState
settle approvable = \case
    OnHold hold -> Held hold
    NobodyAtWork -> Approved approvable.approval approvable.words

-- * The sighting

{- | The state as the roadmap keeps it, by GitHub's word alone: whether the
branch holds what it was built on is still 'Roadmap.sighted' to say.
-}
seenAs :: PullState -> Roadmap.Seen
seenAs = \case
    Merged _ -> Roadmap.Merged
    Closed -> closed
    OtherBase OverThere -> closed
    OtherBase DraftThere -> unfinished Roadmap.NeedsWork
    OtherBase OpenThere -> cannot Roadmap.OtherBase
    Draft -> unfinished Roadmap.NeedsWork
    Red _ -> unfinished Roadmap.NeedsWork
    ChecksRunning -> unfinished Roadmap.ChecksRunning
    CheckMissing _ -> unfinished Roadmap.ChecksRunning
    Conflicting -> cannot Roadmap.Conflicting
    ChangesRequested _ -> cannot Roadmap.ChangesRequested
    Commented _ -> cannot Roadmap.Commented
    Ready -> cannot Roadmap.NotApproved
    Blocked _ -> cannot Roadmap.Blocked
    Held _ -> cannot Roadmap.AgentAtWork
    Approved _ _ -> Roadmap.SeenUnmerged Roadmap.CanMerge
  where
    closed = Roadmap.SeenUnmerged Roadmap.Closed
    unfinished = Roadmap.SeenUnmerged . Roadmap.Unfinished
    cannot = Roadmap.SeenUnmerged . Roadmap.Cannot . Roadmap.HasObstacle
