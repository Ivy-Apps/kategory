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
    Pace,
    freshPace,
    pollGap,
    Call (..),
    nextCall,
    answered,
    limitTold,
    nowAndBefore,
    failingSince,

    -- * The reads of a watch that has a roadmap too
    Paces (ofRuns, ofItems),
    freshPaces,
    PullList (..),
    TickCall (..),
    tickCall,
    listAnswered,
    limitToldBoth,
    ancestryFailed,

    -- * Who may be at work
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
    PullsQuery,
    PullsReply (..),
    pullsQueries,
 )
import Processes.Chief.Logic.Waiting (Lead, leadOf)
import Run.Event (Start (..))
import Run.Fold (RunState (..))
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
pullsAsked :: [(Lineage, HeldPr)] -> [(Repo, PullsQuery)]
pullsAsked = queriesPast Map.empty

-- | Those that tell of the PRs not seen merged yet.
queriesPast ::
    Map PrKey (UTCTime, Sha) -> [(Lineage, HeldPr)] -> [(Repo, PullsQuery)]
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
    Approver ->
    [(Lineage, HeldPr)] ->
    [(Repo, PullsReply)] ->
    Replied ((Lineage, HeldPr), Maybe Stands)
replied named prs replies =
    Replied
        { approver = maybe named (`independentOf` named) account
        , redMains =
            Map.elems
                ( Map.fromList
                    [ (repoKey repo, (repo, facts.mainHead))
                    | (repo, PullsRead facts pulls) <- replies
                    , mainRed facts
                    , any (any (unmerged . (.stage)) . snd) pulls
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
            , (number, Just pull) <- pulls
            ]
    awaitedIn facts = \case
        UpForMerge open -> awaitedSince facts.required open
        MergedAt _ -> Nothing
        ClosedUnmerged -> Nothing
        BasedOn _ -> Nothing
        InDraft -> Nothing
    unmerged = \case
        MergedAt _ -> False
        ClosedUnmerged -> True
        BasedOn _ -> True
        InDraft -> True
        UpForMerge _ -> True

{- | What a watch knows of GitHub between two calls: each query's last good
replies, when it is due again, and the PRs seen merged, which no later read
can change, so they are asked for no more.
-}
data Pace = Pace
    { merged :: Map PrKey (UTCTime, Sha)
    , account :: Maybe Login
    , queries :: Map QueryKey Polled
    , limit :: Limit
    }

freshPace :: Pace
freshPace = Pace Map.empty Nothing Map.empty NotLimited

-- | A repository, and which of its queries: one too large for one query has more.
type QueryKey = (RepoKey, Int)

data Polled = Polled
    { due :: UTCTime
    , trouble :: Maybe Trouble
    , good :: [PullsReply]
    -- ^ The last two good replies at most, the newest first.
    }

-- | The failures in a row: since when, how many, and why the last one.
data Trouble = Trouble {since :: UTCTime, times :: Int, why :: Text}

data Limit
    = NotLimited
    | -- | A query failed: the limit may be why.
      ToAsk
    | SpentUntil UTCTime

data Call = AskPulls QueryKey Repo PullsQuery | AskLimit

{- | The one call to make now, if any is due: the query that waited longest. A
call may block for 10 s, so the watch makes one at a time.
-}
nextCall :: UTCTime -> [(Lineage, HeldPr)] -> Pace -> Maybe Call
nextCall now prs pace = case pace.limit of
    ToAsk -> Just AskLimit
    SpentUntil reset | now < reset -> Nothing
    SpentUntil _ -> query
    NotLimited -> query
  where
    query =
        listToMaybe . map snd . sortOn fst $
            [ (dueAt, AskPulls key repo asked)
            | (key, (repo, asked)) <- keyed pace prs
            , let dueAt = (.due) <$> Map.lookup key pace.queries
            , all (<= now) dueAt
            ]

keyed :: Pace -> [(Lineage, HeldPr)] -> [(QueryKey, (Repo, PullsQuery))]
keyed pace prs =
    [ ((repoKey repo, part), (repo, query))
    | sameRepo <-
        NonEmpty.groupBy ((==) `on` (repoKey . fst)) (queriesPast pace.merged prs)
    , (part, (repo, query)) <- zip [0 ..] (NonEmpty.toList sameRepo)
    ]

-- | What the query told at this time, or why it told nothing.
answered :: UTCTime -> QueryKey -> Either Text PullsReply -> Pace -> Pace
answered now key answer pace = case answer of
    Left why ->
        pace
            { limit = ToAsk
            , queries =
                Map.insert key (Polled (addUTCTime wait now) (Just trouble) good) pace.queries
            }
      where
        trouble = case before >>= (.trouble) of
            Nothing -> Trouble now 1 why
            Just known -> Trouble known.since (known.times + 1) why
        wait = min longestGap (pollGap * 2 ^ (min 4 trouble.times - 1))
    Right reply ->
        pace
            { limit = NotLimited
            , queries =
                Map.insert
                    key
                    (Polled (addUTCTime pollGap now) Nothing (reply : take 1 good))
                    pace.queries
            , merged = Map.union pace.merged (mergedIn reply)
            , account = viewerIn reply <|> pace.account
            }
  where
    before = Map.lookup key pace.queries
    good = foldMap (.good) before
    viewerIn = \case
        RepoNotFound -> Nothing
        PullsRead facts _ -> Just facts.viewer
    mergedIn = \case
        RepoNotFound -> Map.empty
        PullsRead _ pulls ->
            Map.fromList
                [ ((fst key, number), (at, pull.head))
                | (number, Just pull) <- pulls
                , MergedAt at <- [pull.stage]
                ]

-- | When the spent limit resets, if it is spent. At least a poll's wait: a reset just past must not make the watch spin.
limitTold :: UTCTime -> Maybe UTCTime -> Pace -> Pace
limitTold now spent pace =
    pace
        { limit = maybe NotLimited (SpentUntil . max (addUTCTime pollGap now)) spent
        }

pollGap, longestGap :: NominalDiffTime
pollGap = 60
longestGap = 5 * 60

{- | What the last good replies tell, and those before them: only what both tell
stands, so a check that registers late wakes nobody. A merge stands at once,
as it is never undone. A PR no reply told of yet is in neither.
-}
nowAndBefore ::
    Approver ->
    [(Lineage, HeldPr)] ->
    Pace ->
    ( Replied ((Lineage, HeldPr), Maybe Stands)
    , Replied ((Lineage, HeldPr), Maybe Stands)
    )
nowAndBefore named prs pace = (told 0, told 1)
  where
    asked =
        [ (repo, polled.good)
        | (key, (repo, _)) <- keyed pace prs
        , Just polled <- [Map.lookup key pace.queries]
        ]
    told age =
        answer
            { approver = maybe named (`independentOf` named) pace.account
            , pulls =
                [ maybe pull (\(at, head') -> (held, Just (mergedAs at head'))) (seenMerged held)
                | pull@(held, _) <- answer.pulls
                , isJust (seenMerged held) || isTold held
                ]
            }
      where
        replies = [(repo, reply) | (repo, good) <- asked, reply <- take 1 (drop age good)]
        answer = replied named prs replies
        isTold (_, held) =
            or
                [ case reply of
                    RepoNotFound -> True
                    PullsRead _ pulls -> pr.number `elem` map fst pulls
                | Just pr <- [prAddress held.url]
                , (repo, reply) <- replies
                , repoKey repo == repoKey pr.repo
                ]
    seenMerged (_, held) = (`Map.lookup` pace.merged) =<< prKey held.url
    mergedAs at head' = Stands head' Nothing (Settled (Merged at))

-- | Since when a query of these PRs fails, and why: the one that fails longest.
failingSince :: [(Lineage, HeldPr)] -> Pace -> Maybe (UTCTime, Text)
failingSince prs pace =
    listToMaybe . sortOn fst $
        [ (trouble.since, repoText repo <> ": " <> trouble.why)
        | (key, (repo, _)) <- keyed pace prs
        , Just trouble <- [(.trouble) =<< Map.lookup key pace.queries]
        ]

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
