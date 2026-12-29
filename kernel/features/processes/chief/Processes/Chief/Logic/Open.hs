{- | What is open now, as one list of rows: what waits on the user, who works,
and the PRs not merged. Joined from what was read, so a part that could not be
read is a row that says so, and the other parts still show.
-}
module Processes.Chief.Logic.Open (
    reposAsked,
    Pulls (..),
    openRows,
    agentsNow,
    Row (..),
    Fault (..),
    Agent (..),
    AgentRun (..),
    Step (..),
) where

import Data.List (genericLength, nubBy, partition, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Engine.Graph.Stored.StateName (StateName)
import Numeric.Natural (Natural)
import Processes.Chief.Data.Derived.LiveSessions (
    Activity (..),
    Listing (..),
    LiveSession (..),
    LiveSessions (..),
 )
import Processes.Chief.Logic.DeadRuns (DeadRuns (..), deadRuns)
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    prKey,
 )
import Processes.Chief.Logic.Pull.OpenPrs (
    Author (..),
    NoPrs (RepoNotShown),
    OpenPr (..),
    OpenPrs (..),
 )
import Processes.Chief.Logic.Pull.Reads (UnreadRoot (run), ledNow)
import Processes.Chief.Logic.Waiting (
    Due (DueNow),
    Ending,
    Lead (..),
    OpenQuestion (..),
    Relayed (..),
    Root,
    endingOf,
    leadOf,
    openQuestions,
    readyPrs,
    rootOf,
    unmoved,
    usersPrs,
    usersRoots,
 )
import Run.State (RunState (..), askedAt)
import Shared.Stored.Id (RunId, SessionId)
import Shared.Stored.StepArtifact (
    PrAddress (..),
    Repo,
    prAddress,
    prUrl,
    sameRepo,
 )

-- | The repositories to ask GitHub about, once each: those named, then those of the PRs handed over.
reposAsked :: [Repo] -> [Member] -> [Repo]
reposAsked named members =
    nubBy
        sameRepo
        (named <> map (.repo) (mapMaybe (prAddress . (.url) . snd) (readyPrs members)))

-- | What GitHub told of the open PRs.
data Pulls
    = -- | There was no repository to ask about.
      NoRepo
    | -- | It gave no answer, and why.
      NoAnswer Text
    | PullsAnswered (NonEmpty (Repo, Either NoPrs OpenPrs))

data Row
    = QuestionRow OpenQuestion
    | -- | An answer given through chief, whose agent did nothing since.
      UnmovedRow Relayed
    | AgentRow Agent
    | -- | How many dead runs chief may close, and how many are too young for it.
      DeadRow Natural Natural
    | -- | An open PR, and the root run that holds it.
      PrRow OpenPr (Maybe RunId)
    | -- | The numbers of Dependabot's open PRs.
      DependabotRow Repo (NonEmpty Natural)
    | -- | How many PRs are open past those shown.
      MoreRow Repo Natural
    | NoRepoRow
    | ErrorRow Fault
    deriving stock (Eq, Show)

-- | A part that could not be read, and why.
data Fault
    = SessionsFault Text
    | GitHubFault Text
    | RepoFault Repo NoPrs
    deriving stock (Eq, Show)

-- | A session that runs now.
data Agent = Agent
    { run :: AgentRun
    , activity :: Activity
    , session :: SessionId
    , title :: Maybe Text
    , since :: Maybe UTCTime
    -- ^ When it began to do this, if the harness recorded it.
    }
    deriving stock (Eq, Show)

-- | The run a session leads.
data AgentRun
    = NoRun
    | InRun Root Step
    deriving stock (Eq, Show)

data Step = AtStep StateName | Ended Ending
    deriving stock (Eq, Show)

{- | All rows, for the chief of this session, who named these repositories. The
root runs come oldest first, and those of them that do not read again as their
rows. Of a partial list of the sessions, those told have their rows, but no run
can be called dead.
-}
openRows ::
    UTCTime ->
    SessionId ->
    [Repo] ->
    [Member] ->
    [UnreadRoot] ->
    Listing ->
    Pulls ->
    [Row]
openRows now chief named members unreadRoots listing pulls =
    map QuestionRow questions
        <> map UnmovedRow (sortOn (.decidedAt) (foldMap unmoved roots))
        <> sessionRows
        <> pullRows named members pulls
  where
    roots = usersRoots members
    questions = sortOn (.askedAt) (foldMap openQuestions roots)
    sessionRows = case listing of
        Whole live -> agentRows live.sessions <> deadRow (deadRuns now live members)
        Partial why told -> agentRows told <> [ErrorRow (SessionsFault why)]
    agentRows = map AgentRow . agentsNow chief members unreadRoots

-- | The agents of these sessions, but for the chief of this one.
agentsNow :: SessionId -> [Member] -> [UnreadRoot] -> [LiveSession] -> [Agent]
agentsNow chief members unreadRoots =
    mapMaybe (\live -> agentOf members unreadRoots (toldAlready live) live)
        . oncePerSession chief
  where
    roots = usersRoots members
    toldAlready live = live.id `elem` asking || any (any (answers live) . unmoved) roots
    -- What it asked in its text before the answer came is not asked any more.
    answers live answer =
        fmap (.session) answer.lead == Just live.id
            && all (<= answer.decidedAt) live.since
    asking =
        [ lead.session
        | OpenQuestion {due = DueNow, lead = Just lead} <-
            foldMap openQuestions roots
        ]

deadRow :: DeadRuns -> [Row]
deadRow dead =
    [ DeadRow (genericLength dead.closable) (genericLength dead.young)
    | not (null dead.closable && null dead.young)
    ]

-- | Each session but chief's, in order. Of two processes, the one that needs the user or works.
oncePerSession :: SessionId -> [LiveSession] -> [LiveSession]
oncePerSession chief sessions =
    [ NonEmpty.head (NonEmpty.sortWith (Down . telling . (.activity)) processes)
    | processes <- NonEmpty.groupAllWith (.id) sessions
    , (NonEmpty.head processes).id /= chief
    ]
  where
    telling :: Activity -> Int
    telling = \case
        Resting -> 0
        Asking _ -> 1
        Working _ -> 2
        AtDialog _ -> 3

{- | None for a session whose run does not read. What it asks in its text may be
told already, by the question or the answer that has its own row.
-}
agentOf :: [Member] -> [UnreadRoot] -> Bool -> LiveSession -> Maybe Agent
agentOf members unreadRoots toldAlready live =
    case runLedBy members unreadRoots live.id of
        UnreadableRun _ -> Nothing
        Readable run ->
            Just
                Agent
                    { run
                    , activity = case live.activity of
                        Asking line
                            | toldAlready -> Resting
                            | otherwise -> Asking line
                        Resting -> Resting
                        AtDialog kind -> AtDialog kind
                        Working kind -> Working kind
                    , session = live.id
                    , title = live.title
                    , since = live.since
                    }

-- | What a session leads, as far as this kernel can read it.
data LedRun
    = Readable AgentRun
    | -- | It leads this run, whose log does not read.
      UnreadableRun RunId

-- | Of several runs, the newest that goes on, else the newest.
runLedBy :: [Member] -> [UnreadRoot] -> SessionId -> LedRun
runLedBy members unreadRoots session =
    maybe (Readable NoRun) fst (listToMaybe (goingOn <> others))
  where
    (goingOn, others) = partition snd (reverse (mapMaybe ledRun members))
    ledRun = \case
        Read root
            | fmap (.session) (leadOf root.logged) == Just session ->
                let step = stepOf root.state
                 in Just (Readable (InRun (rootOf root) step), goesOn step)
            | otherwise -> Nothing
        Unread run
            | any (\unread -> unread.run == run && ledNow unread == Just session) unreadRoots ->
                Just (UnreadableRun run, False)
            | otherwise -> Nothing
    goesOn = \case
        AtStep _ -> True
        Ended _ -> False

stepOf :: RunState -> Step
stepOf state = maybe (AtStep (askedAt state)) Ended (endingOf state)

{- | A repository nobody named is known from a run's PR alone. When GitHub does
not show it, it has no row: a repository deleted long ago would else fail every
call from then on, and the watch's @not_found@ row tells of the PR already.
-}
pullRows :: [Repo] -> [Member] -> Pulls -> [Row]
pullRows named members = \case
    NoRepo -> [NoRepoRow]
    NoAnswer why -> [ErrorRow (GitHubFault why)]
    PullsAnswered answers -> foldMap (uncurry ofRepo) answers
  where
    ofRepo repo = \case
        Right open -> openIn repo open
        Left RepoNotShown | not (any (sameRepo repo) named) -> []
        Left why -> [ErrorRow (RepoFault repo why)]
    openIn repo open =
        [PrRow pr (holder pr) | pr <- others]
            <> [ DependabotRow repo numbers
               | Just numbers <- [NonEmpty.nonEmpty (map (.address.number) dependabot)]
               ]
            <> [MoreRow repo (fromIntegral more) | more > 0]
      where
        (dependabot, others) = partition ((== Dependabot) . (.author)) open.prs
        more = open.total - length open.prs
    holder pr = (`Map.lookup` holders) =<< prKey (prUrl pr.address)
    holders =
        Map.fromList
            [ (key, root.state.run)
            | (root, held) <- usersPrs members
            , Just key <- [prKey held.url]
            ]
