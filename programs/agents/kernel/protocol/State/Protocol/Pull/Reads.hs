{- | The PRs handed over, as one read of GitHub tells of them: which to ask
for, and where each stands by the replies. A watch and a merge both read
through here, so a merge acts on what a watch prints.
-}
module State.Protocol.Pull.Reads (
    -- * What a process keeps
    Kept,
    nothingKept,

    -- * One read
    pullsAsked,
    Replied (..),
    replied,
    kept,

    -- * Who may be at work
    holdInLogs,
    leadsOf,
    UnreadRoot (run),
    unreadRoot,
    ledNow,
    unloggedOn,
) where

import Control.Monad ((<=<))
import Data.Aeson (decodeStrictText, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import State.FlowName (LedFlow (TenX))
import State.Protocol.ChiefStart (Launched (..), launchedTo, maybeLive)
import State.Protocol.Lineage (
    HeldPr (..),
    Lineage (..),
    Member (..),
    PrKey,
    atWorkOn,
    heldPrs,
    prKey,
    unreadOn,
 )
import State.Protocol.Pull
import State.Protocol.Pull.Query (
    PullsQuery,
    PullsReply (..),
    pullsQueries,
 )
import State.Protocol.Snapshot (Found (..), PullRead (..))
import State.Protocol.Waiting (Lead, leadOf)
import State.Run.Event (SessionId (..), Start (..))
import State.Run.Fold (RunState (..))
import State.Run.Id (RunId)
import State.Step.Artifact (
    Branch,
    PrAddress (..),
    Repo,
    RunFlow (Leads),
    Sha,
    Url,
    prAddress,
    prUrl,
    repoKey,
    urlText,
 )

{- | What no later read can change, so a process asks for it once: the PRs seen
merged, with when and at which head, and the account that asks.
-}
data Kept = Kept {viewer :: Maybe Login, merged :: Map PrKey (UTCTime, Sha)}

nothingKept :: Kept
nothingKept = Kept Nothing Map.empty

-- | The queries that tell of these PRs what is not kept, each with its repository.
pullsAsked :: Kept -> [(Lineage, HeldPr)] -> [(Repo, PullsQuery)]
pullsAsked known prs =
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
            , all (`Map.notMember` known.merged) (prKey held.url)
            , Just pr <- [prAddress held.url]
            ]

-- | Whole replies, one per query, read together, and what they tell of each PR.
data Replied pull = Replied
    { approver :: Approver
    -- ^ None when it is the agents' own account.
    , redMains :: [Repo]
    {- ^ Of the repositories with a PR here not merged yet: once merged, one is
    not asked for again, and its repository's row must not go with that.
    -}
    , mainHeads :: [(Repo, Sha)]
    -- ^ The head of each default branch asked for.
    , pulls :: [pull]
    -- ^ One for each PR, in order.
    , account :: Maybe Login
    -- ^ The one that asks.
    }
    deriving stock (Functor, Foldable, Traversable)

-- | Each PR with its head and how far its gates let it. Nothing: GitHub does not show it.
replied ::
    Approver ->
    Kept ->
    [(Lineage, HeldPr)] ->
    [(Repo, PullsReply)] ->
    Replied ((Lineage, HeldPr), Maybe (Sha, Gated))
replied named known prs replies =
    Replied
        { approver = maybe named (`independentOf` named) account
        , redMains =
            Map.elems
                ( Map.fromList
                    [ (repoKey repo, repo)
                    | (repo, PullsRead facts pulls) <- replies
                    , mainRed facts
                    , any (any (unmerged . (.stage)) . snd) pulls
                    ]
                )
        , mainHeads = [(repo, facts.mainHead) | (repo, PullsRead facts _) <- replies]
        , pulls = [(held, (`Map.lookup` states) =<< prKey (snd held).url) | held <- prs]
        , account
        }
  where
    account =
        listToMaybe
            ( [facts.viewer | (_, PullsRead facts _) <- replies]
                <> foldMap pure known.viewer
            )
    states =
        Map.map (\(at, head') -> (head', Settled (Merged at))) known.merged
            <> Map.fromList
                [ ((repoKey repo, number), (pull.head, gates named facts pull))
                | (repo, PullsRead facts pulls) <- replies
                , (number, Just pull) <- pulls
                ]
    unmerged = \case
        MergedAt _ -> False
        ClosedUnmerged -> True
        BasedOn _ -> True
        InDraft -> True
        UpForMerge _ -> True

-- | What to keep of a read, for the reads after it.
kept :: Replied PullRead -> Kept
kept answer =
    Kept
        answer.account
        ( Map.fromList
            [ (key, (at, head'))
            | pull <- answer.pulls
            , Found head' (Merged at) <- [pull.found]
            , Just key <- [prKey pull.url]
            ]
        )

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

{- | The run of these rows ('Effects.Log.rows'). A session that only wrote to it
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
