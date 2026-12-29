{- | The PRs handed over, as one read of GitHub tells of them: which to ask
for, and where each stands by the replies. A watch and a merge both read
through here, so a merge acts on what a watch prints.
-}
module Processes.Chief.Logic.Pull.Reads (
    -- * One read
    pullsAsked,
    Replied (..),
    Stands (..),
    replied,

    -- * The reads of a watch
    Paces,
    freshPaces,
    pollGap,
    nowAndBefore,
    askedSince,
    failingSince,
    ofRuns,
    ofItems,
    PullList (..),
    TickCall (..),
    tickCall,
    Heard (..),
    listAnswered,
    limitToldBoth,
    ancestryFailed,
    ancestryAnswered,
    ancestryTold,

    -- * Who may be at work
    holdersOf,
    holdInLogs,
    leadsOf,
    UnreadRoot (run, leads),
    unreadRoot,
    ledNow,
    unloggedOn,
) where

import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Data.Aeson (decodeStrictText, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Char (isDigit)
import Data.Function (on)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import Engine.Run.Stored.Event (Start (..))
import GHC.Records (HasField)
import Processes.Chief.Logic.ChiefStart (Launched (..), launchedTo, maybeLive)
import Processes.Chief.Logic.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrKey,
    atWorkOn,
    heldPrs,
    prKey,
    unreadOn,
 )
import Processes.Chief.Logic.Pull
import Processes.Chief.Logic.Pull.Query (
    ItemAnswer (..),
    PullAnswer (..),
    PullsQuery,
    PullsReply (..),
    pullsQueries,
 )
import Processes.Chief.Logic.Waiting (Lead, leadOf)
import Run.State (RunState (..))
import Shared.Stored.FlowName (LedFlow (TenX))
import Shared.Stored.Id (RunId, SessionId (..))
import Shared.Stored.StepArtifact (
    Branch,
    PrAddress (..),
    Repo,
    RepoKey,
    RunFlow (Leads),
    Sha,
    Url,
    prAddress,
    prUrl,
    repoKey,
    repoText,
    urlText,
 )

-- | The queries that tell of these PRs, each with its repository.
pullsAsked :: (HasField "url" pr Url) => [(owner, pr)] -> [(Repo, PullsQuery)]
pullsAsked = queriesPast Map.empty

-- | Those that tell of the PRs not seen merged yet.
queriesPast ::
    (HasField "url" pr Url) =>
    Map PrKey (UTCTime, Sha) -> [(owner, pr)] -> [(Repo, PullsQuery)]
queriesPast merged prs =
    [ (repo, query)
    | group@((repo, _) :| _) <- Map.elems byRepo
    , query <- NonEmpty.toList (pullsQueries repo (snd <$> group))
    ]
  where
    byRepo =
        Map.fromListWith
            (flip (<>))
            [ (repoKey pr.repo, NonEmpty.singleton (pr.repo, pr.number))
            | (_, held) <- prs
            , all (`Map.notMember` merged) (prKey held.url)
            , Just pr <- [prAddress held.url]
            ]

-- | Whole replies, one per query, read together, and what they tell of each PR.
data Replied pull = Replied
    { approver :: Approver
    -- ^ None when it is the agents' own account.
    , redMains :: [(Repo, Sha)]
    {- ^ With its head. Of the repositories with a PR here not merged yet: once merged, one is
    not asked for again, and its repository's row must not go with that.
    -}
    , mainHeads :: [(Repo, Sha)]
    -- ^ The head of each default branch asked for.
    , pulls :: [pull]
    -- ^ One for each PR, in order.
    }
    deriving stock (Functor, Foldable, Traversable)

-- | A PR's head, since when its checks are awaited, and how far its gates let it.
data Stands = Stands {head :: Sha, awaited :: Maybe UTCTime, gated :: Gated}

-- | Each PR and where it stands. Nothing: GitHub does not show it.
replied ::
    (HasField "url" pr Url) =>
    Approver ->
    [(owner, pr)] ->
    [(Repo, PullsReply PullAnswer)] ->
    Replied ((owner, pr), Maybe Stands)
replied named prs replies =
    Replied
        { approver = maybe named (`independentOf` named) account
        , redMains =
            Map.elems
                ( Map.fromList
                    [ (repoKey repo, (repo, facts.mainHead))
                    | (repo, PullsRead facts pulls) <- replies
                    , mainRed facts
                    , any (unmergedAnswer . snd) pulls
                    ]
                )
        , mainHeads = [(repo, facts.mainHead) | (repo, PullsRead facts _) <- replies]
        , pulls = [(held, (`Map.lookup` states) =<< prKey (snd held).url) | held <- prs]
        }
  where
    account =
        listToMaybe [facts.viewer | (_, PullsRead facts _) <- replies]
    states =
        Map.fromList
            [ ( (repoKey repo, number)
              , Stands pull.head (awaitedIn facts pull.stage) (gates named facts pull)
              )
            | (repo, PullsRead facts pulls) <- replies
            , (number, Told pull) <- pulls
            ]
    awaitedIn facts = \case
        UpForMerge open -> awaitedSince facts.required open
        MergedAt _ -> Nothing
        ClosedUnmerged -> Nothing
        BasedOn _ _ -> Nothing
        InDraft -> Nothing
    unmergedAnswer = \case
        NotShown -> False
        Told pull -> unmerged pull.stage
    unmerged = \case
        MergedAt _ -> False
        ClosedUnmerged -> True
        BasedOn _ _ -> True
        InDraft -> True
        UpForMerge _ -> True

{- | What a watch knows between two calls when it reads the PRs of the runs and
those of the roadmap's items. Each list has its own replies, so a bad one for
one never blinds the other. The limit is one: GitHub counts per account.
-}
data Paces pair answer = Paces
    { limit :: Limit
    , runs :: Polls
    , items :: Polls
    , ancestry :: Map pair (AncestryRead answer)
    }

-- | An ancestry read that was made. An answer is for good.
data AncestryRead answer = Answered answer | Unanswered Retry

-- | A read that failed, and when it is due again.
data Retry = Retry {due :: UTCTime, trouble :: Trouble}

freshPaces :: Paces pair answer
freshPaces = Paces NotLimited freshPolls freshPolls Map.empty

-- | One list alone, to read what it tells.
ofRuns, ofItems :: Paces pair answer -> Polls
ofRuns = (.runs)
ofItems = (.items)

data PullList = OfRuns | OfItems
    deriving stock (Bounded, Enum, Eq, Show)

data TickCall pair branch
    = CheckLimit
    | ReadPulls PullList QueryKey Repo PullsQuery
    | -- | Whether this PR's branch holds the head of the PR below it.
      ReadAncestry pair branch

{- | The one call of a tick: the check of the limit when it is to be asked for,
else the 'longestDue' of the queries for the runs' PRs, those for the items' and
the ancestry reads of these pairs, none answered yet, listed in this order. A
spent limit holds back all of them: what a branch holds counts only beside a
fresh reply.

So no list can fill every tick. The limit aside, a due call waits for those due
with it, once each, and for those that came new since. New ancestry reads come
only from a reply or a change of the roadmap, so they cannot hold a query back
for good.
-}
tickCall ::
    (HasField "url" ofRun Url, HasField "url" ofItem Url, Ord pair) =>
    UTCTime ->
    [(run, ofRun)] ->
    [(item, ofItem)] ->
    [(pair, branch)] ->
    Paces pair answer ->
    Maybe (TickCall pair branch)
tickCall now runs items pairs paces =
    withinLimit now paces.limit . longestDue now $
        queryCalls OfRuns runs paces.runs
            <> queryCalls OfItems items paces.items
            <> [ ((.due) <$> failedRead pair paces, ReadAncestry pair branch)
               | (pair, branch) <- pairs
               ]

-- | What the query of this list told at this time, or why it told nothing.
listAnswered ::
    UTCTime ->
    PullList ->
    QueryKey ->
    Either Text Heard ->
    Paces pair answer ->
    Paces pair answer
listAnswered now list key answer paces = case list of
    OfRuns -> paces {limit, runs = told paces.runs}
    OfItems -> paces {limit, items = told paces.items}
  where
    limit = limitAfter answer
    told = pollAnswered now key answer

{- | What a watch knows of one list of PRs between two calls: each query's last
good replies, when it is due again, and the PRs seen merged, which no later read
can change, so they are asked for no more.
-}
data Polls = Polls
    { merged :: Map PrKey (UTCTime, Sha)
    , account :: Maybe Login
    , queries :: Map QueryKey Polled
    }

freshPolls :: Polls
freshPolls = Polls Map.empty Nothing Map.empty

-- | A repository, and which of its queries: one too large for one query has more.
type QueryKey = (RepoKey, Int)

data Polled = Polled
    { due :: UTCTime
    , trouble :: Maybe Trouble
    , good :: [Heard]
    -- ^ The last two good replies at most, the newest first.
    }

-- | A good reply, and when its call began: GitHub may not tell of what came after.
data Heard = Heard {asked :: UTCTime, reply :: PullsReply ItemAnswer}

-- | The failures in a row: since when, how many, and why the last one.
data Trouble = Trouble {since :: UTCTime, times :: Int, why :: Text}

data Limit
    = NotLimited
    | -- | A query failed: the limit may be why.
      ToAsk
    | SpentUntil UTCTime

-- | The check of the limit when it is to be asked for, else this call unless the limit is spent.
withinLimit ::
    UTCTime -> Limit -> Maybe (TickCall pair branch) -> Maybe (TickCall pair branch)
withinLimit now limit call = case limit of
    ToAsk -> Just CheckLimit
    SpentUntil reset | now < reset -> Nothing
    SpentUntil _ -> call
    NotLimited -> call

{- | Of these calls, each with when it is due, the one due that waited longest:
one never made (Nothing) first, else the earliest due, on a tie the first listed.
-}
longestDue :: UTCTime -> [(Maybe UTCTime, call)] -> Maybe call
longestDue now = listToMaybe . map snd . sortOn fst . filter (all (<= now) . fst)

-- | The queries of this list's PRs, each with when it is due.
queryCalls ::
    (HasField "url" pr Url) =>
    PullList ->
    [(owner, pr)] ->
    Polls ->
    [(Maybe UTCTime, TickCall pair branch)]
queryCalls list prs polls =
    [ ((.due) <$> Map.lookup key polls.queries, ReadPulls list key repo asked)
    | (key, (repo, asked)) <- keyed polls prs
    ]

keyed ::
    (HasField "url" pr Url) =>
    Polls -> [(owner, pr)] -> [(QueryKey, (Repo, PullsQuery))]
keyed polls prs =
    [ ((repoKey repo, part), (repo, query))
    | sameRepo <-
        NonEmpty.groupBy ((==) `on` (repoKey . fst)) (queriesPast polls.merged prs)
    , (part, (repo, query)) <- zip [0 ..] (NonEmpty.toList sameRepo)
    ]

limitAfter :: Either Text reply -> Limit
limitAfter = either (const ToAsk) (const NotLimited)

pollAnswered ::
    UTCTime ->
    QueryKey ->
    Either Text Heard ->
    Polls ->
    Polls
pollAnswered now key answer polls = case answer of
    Left why ->
        polls
            { queries =
                Map.insert
                    key
                    (Polled (retryAt now trouble.times) (Just trouble) good)
                    polls.queries
            }
      where
        trouble = failedAgain now why (before >>= (.trouble))
    Right heard ->
        polls
            { queries =
                Map.insert
                    key
                    (Polled (addUTCTime pollGap now) Nothing (heard : take 1 good))
                    polls.queries
            , merged = Map.union polls.merged (mergedIn heard.reply)
            , account = viewerIn heard.reply <|> polls.account
            }
  where
    before = Map.lookup key polls.queries
    good = foldMap (.good) before
    viewerIn = \case
        RepoNotFound -> Nothing
        PullsRead facts _ -> Just facts.viewer
    mergedIn = \case
        RepoNotFound -> Map.empty
        PullsRead _ pulls ->
            Map.fromList
                [ ((fst key, number), (at, pull.head))
                | (number, Known (Told pull)) <- pulls
                , MergedAt at <- [pull.stage]
                ]

-- | One failure more, at this time.
failedAgain :: UTCTime -> Text -> Maybe Trouble -> Trouble
failedAgain now why = \case
    Nothing -> Trouble now 1 why
    Just known -> Trouble known.since (known.times + 1) why

-- | When to try again after so many failures in a row.
retryAt :: UTCTime -> Int -> UTCTime
retryAt now times = addUTCTime (min longestGap (pollGap * 2 ^ (min 4 times - 1))) now

-- | At least a poll's wait: a reset just past must not make the watch spin.
limitFrom :: UTCTime -> Maybe UTCTime -> Limit
limitFrom now = maybe NotLimited (SpentUntil . max (addUTCTime pollGap now))

pollGap, longestGap :: NominalDiffTime
pollGap = 60
longestGap = 5 * 60

{- | What the last good replies tell, and those before them: only what both tell
stands, so a check that registers late wakes nobody. A merge stands at once,
as it is never undone. A PR a reply does not tell of yet is not in its half.
-}
nowAndBefore ::
    (HasField "url" pr Url) =>
    Approver ->
    [(owner, pr)] ->
    Polls ->
    ( Replied ((owner, pr), Maybe Stands)
    , Replied ((owner, pr), Maybe Stands)
    )
nowAndBefore named prs polls = (told 0, told 1)
  where
    told age =
        answer
            { approver = maybe named (`independentOf` named) polls.account
            , pulls =
                [ maybe pull (\(at, head') -> (held, Just (mergedAs at head'))) (seenMerged held)
                | pull@(held, _) <- answer.pulls
                , isJust (seenMerged held) || any (tellsOf (snd held)) replies
                ]
            }
      where
        replies =
            [ (repo, toldOf heard.reply)
            | (repo, good) <- goodReplies prs polls
            , heard <- take 1 (drop age good)
            ]
        answer = replied named prs replies
    seenMerged (_, held) = (`Map.lookup` polls.merged) =<< prKey held.url
    mergedAs at head' = Stands head' Nothing (Settled (Merged at))

-- | Since when both replies 'nowAndBefore' goes by were asked for, of each PR that the older one tells of.
askedSince ::
    (HasField "url" pr Url, Ord owner) =>
    [(owner, pr)] -> Polls -> Map owner UTCTime
askedSince prs polls =
    Map.fromListWith
        min
        [ (owner, older.asked)
        | (owner, held) <- prs
        , (repo, [_, older]) <- goodReplies prs polls
        , tellsOf held (repo, toldOf older.reply)
        ]

-- | The last good replies to each query of these PRs, the newest first.
goodReplies ::
    (HasField "url" pr Url) => [(owner, pr)] -> Polls -> [(Repo, [Heard])]
goodReplies prs polls =
    [ (repo, polled.good)
    | (key, (repo, _)) <- keyed polls prs
    , Just polled <- [Map.lookup key polls.queries]
    ]

-- | Whether this reply on that repository tells of the PR.
tellsOf ::
    (HasField "url" pr Url) => pr -> (Repo, PullsReply PullAnswer) -> Bool
tellsOf held (repo, reply) = case prAddress held.url of
    Just pr | repoKey repo == repoKey pr.repo -> case reply of
        RepoNotFound -> True
        PullsRead _ pulls -> isJust (lookup pr.number pulls)
    _ -> False

-- | The reply without the PRs it does not tell of yet.
toldOf :: PullsReply ItemAnswer -> PullsReply PullAnswer
toldOf = \case
    RepoNotFound -> RepoNotFound
    PullsRead facts pulls ->
        PullsRead facts [(number, answer) | (number, Known answer) <- pulls]

{- | Since when a query of these PRs or the ancestry read of one of these pairs
fails, and why: the one that fails longest.
-}
failingSince ::
    (HasField "url" ofRun Url, HasField "url" ofItem Url, Ord pair) =>
    [(run, ofRun)] ->
    [(item, ofItem)] ->
    [pair] ->
    Paces pair answer ->
    Maybe (UTCTime, Text)
failingSince runs items pairs paces =
    listToMaybe . sortOn fst $
        failingIn runs paces.runs
            <> failingIn items paces.items
            <> [ (failed.trouble.since, failed.trouble.why)
               | Just failed <- map (`failedRead` paces) pairs
               ]

failingIn ::
    (HasField "url" pr Url) => [(owner, pr)] -> Polls -> [(UTCTime, Text)]
failingIn prs polls =
    [ (trouble.since, repoText repo <> ": " <> trouble.why)
    | (key, (repo, _)) <- keyed polls prs
    , Just trouble <- [(.trouble) =<< Map.lookup key polls.queries]
    ]

-- | When the limit both lists share resets, if it is spent.
limitToldBoth ::
    UTCTime -> Maybe UTCTime -> Paces pair answer -> Paces pair answer
limitToldBoth now spent paces = paces {limit = limitFrom now spent}

-- | An ancestry read failed at this time, and why: it waits as long as a failed query does.
ancestryFailed ::
    (Ord pair) =>
    UTCTime -> pair -> Text -> Paces pair answer -> Paces pair answer
ancestryFailed now pair why paces =
    ancestryRead pair (Unanswered (Retry (retryAt now trouble.times) trouble)) paces
  where
    trouble = failedAgain now why ((.trouble) <$> failedRead pair paces)

-- | An ancestry read told this, and is not made again.
ancestryAnswered ::
    (Ord pair) => pair -> answer -> Paces pair answer -> Paces pair answer
ancestryAnswered pair = ancestryRead pair . Answered

ancestryRead ::
    (Ord pair) =>
    pair -> AncestryRead answer -> Paces pair answer -> Paces pair answer
ancestryRead pair made paces = paces {ancestry = Map.insert pair made paces.ancestry}

-- | The answers the ancestry reads gave.
ancestryTold :: Paces pair answer -> Map pair answer
ancestryTold = Map.mapMaybe answerOf . (.ancestry)
  where
    answerOf = \case
        Answered answer -> Just answer
        Unanswered _ -> Nothing

-- | How the ancestry read of this pair fails, if it was made and has no answer.
failedRead :: (Ord pair) => pair -> Paces pair answer -> Maybe Retry
failedRead pair paces =
    Map.lookup pair paces.ancestry >>= \case
        Answered _ -> Nothing
        Unanswered retry -> Just retry

-- | Why the logs of the root runs that hold this PR hold it up, if they do.
holdInLogs :: [Member] -> Url -> Maybe Hold
holdInLogs members url
    | not (all (null . atWorkOn) holders) = Just SomeoneAtWork
    | not (all (null . unreadOn) holders) = Just RunUnreadable
    | otherwise = Nothing
  where
    holders = holdersOf members url

{- | Who leads each root run that holds this PR, Nothing for one no session
took over. A 10x's lead is left out: it serves the sibling tasks too.
-}
leadsOf :: [Member] -> Url -> [Maybe Lead]
leadsOf members url =
    [ leadOf root.logged
    | (root, _) <- holdersOf members url
    , root.state.start.flow /= Leads TenX
    ]

-- | A root run whose log does not read, by its rows as they are stored.
data UnreadRoot = UnreadRoot
    { run :: RunId
    , leads :: [SessionId]
    -- ^ Each that ever led it, the first one first.
    , rows :: [Text]
    }

{- | The run of these rows ('App.Store.Log.rows'). A session that only wrote to it
does not lead it: chief relays answers into the runs of others.
-}
unreadRoot :: RunId -> [Text] -> UnreadRoot
unreadRoot run rows =
    UnreadRoot {run, leads = mapMaybe (ledBy <=< decodeStrictText) rows, rows}
  where
    ledBy = parseMaybe . withObject "row" $ \row ->
        row .: "type" >>= \case
            ("session_started" :: Text) -> SessionId <$> row .: "session_id"
            _ -> fail "it binds no session"

-- | The session that took it over last.
ledNow :: UnreadRoot -> Maybe SessionId
ledNow root = listToMaybe (reverse root.leads)

{- | The sessions that may be at work on this PR of this branch though no run
that reads says so: each launched there that shows no run of its own yet, and
each that led a root run that does not read and names the PR.
-}
unloggedOn :: [Launched] -> [UnreadRoot] -> Branch -> PrAddress -> [SessionId]
unloggedOn launched unread branch pr =
    maybeLive (filter (launchedTo pr.repo branch . (.launch)) launched)
        <> concat [root.leads | root <- unread, any names root.rows]
  where
    -- Its number whole: pull/22 is not in pull/224.
    names row =
        or
            [ not (any (isDigit . fst) (Text.uncons (Text.drop (Text.length url) found)))
            | (_, found) <- Text.breakOnAll url (Text.toCaseFold row)
            ]
    url = Text.toCaseFold (urlText (prUrl pr))

-- | Each root run that holds this PR, not only the one 'heldAcross' picks, and how it does.
holdersOf :: [Member] -> Url -> [(Lineage, HeldPr)]
holdersOf members url =
    [ (root, pr)
    | Read root <- members
    , pr <- heldPrs root
    , prKey pr.url == prKey url
    ]
