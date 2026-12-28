{- | The friction report (@state report friction@): what slowed agents down,
by how many runs it hit. It ranks the groups "App.Reports" reads from
@v_signals@, then the open gaps by cluster, and prints both for a terminal.
Pure: the store's rows and the window's start come in, text goes out.
-}
module App.Friction (
    Signal (..),
    SignalGroup (..),
    HookOnly (..),
    Treatment (..),
    treatmentOf,
    defaultDays,
    windowStart,
    friction,
    newestFirst,
) where

import Data.Aeson (FromJSON)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (find, sortOn)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime, addUTCTime, nominalDay)
import Engine.Store.Tsv (terminalLines)
import Facts.Gaps.Api (ReportedGap (..), isOpen, rootStatus, severityText)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)
import Shared.Show (counted, sanitize, sqlLoad, sqlText)
import Shared.Stored.Id (EventRef (..), eventRefText)
import Shared.Stored.Words (timeText, tshow)

-- | What a row of @v_signals@ says happened, such as @refused@; its code says why.
newtype Signal = Signal {text :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromJSON)

-- | The rows of @v_signals@ in the window with one signal and code.
data SignalGroup = SignalGroup
    { signal :: Signal
    , code :: Maybe Text
    , runs :: Natural
    , times :: Natural
    , lastSeen :: Text
    -- ^ As the store spells a time, as is 'newest'.
    , detail :: Maybe Text
    -- ^ The newest row's.
    }
    deriving stock (Eq, Generic, Show)
    deriving anyclass (FromJSON)

-- | The requests in the window a hook stored and the listener did not: at least one.
data HookOnly = HookOnly {requests :: Natural, newest :: Text}
    deriving stock (Eq, Generic, Show)
    deriving anyclass (FromJSON)

-- | How the report shows a signal.
data Treatment
    = -- | An act that blocks nobody: named with its count, never ranked.
      Unranked
    | -- | Ranked, its detail never printed.
      CodeOnly
    | -- | Ranked, with its newest detail.
      WithDetail
    deriving stock (Eq, Show)

{- | A detail may hold what an agent typed, so a signal prints it only once it
is listed here: one this list does not know shows its code alone.
@spawn_refused@'s detail only repeats its code.
-}
treatmentOf :: Signal -> Treatment
treatmentOf signal = case signal.text of
    "stop" -> Unranked
    "voided" -> Unranked
    "overridden" -> Unranked
    "refused" -> WithDetail
    "handback_refused" -> WithDetail
    "agent_error" -> WithDetail
    "extend" -> WithDetail
    "stuck" -> WithDetail
    _ -> CodeOnly

-- | The days the window goes back when no start is given.
defaultDays :: Int
defaultDays = 3

-- | Where the window starts: at the time given, else 'defaultDays' before now.
windowStart :: UTCTime -> Maybe UTCTime -> UTCTime
windowStart now = fromMaybe (addUTCTime (negate (fromIntegral defaultDays * nominalDay)) now)

-- | The report of the window that starts at this time, its groups and gaps in any order.
friction :: UTCTime -> Maybe HookOnly -> [SignalGroup] -> [ReportedGap] -> Text
friction since hookOnly groups gaps =
    Text.intercalate "\n" . filter (not . Text.null) $
        [ hookOnlyLine hookOnly
        , heading "" <> ", by runs hit. A refusal may be correct.\n" <> signalLines shown
        , unrankedLine groups
        , heading "open gap clusters "
            <> ", by runs hit\n"
            <> clusterLines (clustersOf gaps)
        , foldMap (casesLine since) (take 1 shown)
        ]
  where
    shown = take most (ranked groups)
    heading what = "Top " <> tshow most <> " " <> what <> "since " <> timeText since

-- | The most lines each ranking prints.
most :: Int
most = 20

hookOnlyLine :: Maybe HookOnly -> Text
hookOnlyLine = \case
    Nothing -> requestsText 0 <> "\n"
    Just found ->
        requestsText (fromIntegral found.requests)
            <> ", newest at "
            <> found.newest
            <> "\n"
  where
    requestsText n = counted n "request" "requests" <> " with no listener row"

ranked :: [SignalGroup] -> [SignalGroup]
ranked = sortOn order . filter ((/= Unranked) . treatmentOf . (.signal))
  where
    order group = (Down group.runs, Down group.times, group.signal, group.code)

signalLines :: [SignalGroup] -> Text
signalLines groups =
    terminalLines
        ( map Just ["runs", "times", "last_seen", "signal", "code", "detail"]
            : map line groups
        )
  where
    line group =
        [ Just (tshow group.runs)
        , Just (tshow group.times)
        , Just group.lastSeen
        , Just group.signal.text
        , group.code
        , if showsDetail group.signal then sanitize <$> group.detail else Nothing
        ]

-- | The acts' counts over every code, on one line; none of them, no line.
unrankedLine :: [SignalGroup] -> Text
unrankedLine groups = case sortOn (\(signal, times) -> (Down times, signal)) acts of
    [] -> ""
    counts ->
        "Not ranked, as they block nobody: "
            <> Text.intercalate
                ", "
                [signal.text <> " " <> tshow times | (signal, times) <- counts]
            <> "\n"
  where
    acts =
        Map.toList . Map.fromListWith (+) $
            [ (group.signal, group.times)
            | group <- groups
            , treatmentOf group.signal == Unranked
            ]

-- | The open gaps of one cluster in the window, which may leave out the root itself.
data Cluster = Cluster
    { root :: EventRef
    , runs :: Int
    , gaps :: Int
    , shownGap :: ReportedGap
    -- ^ The root when the window keeps it, else the first gap it keeps.
    }

clustersOf :: [ReportedGap] -> [Cluster]
clustersOf = sortOn order . map clusterOf . NonEmpty.groupAllWith (.root) . filter open
  where
    open = isOpen . rootStatus . (.status)
    order cluster = (Down cluster.runs, Down cluster.gaps, cluster.root)
    clusterOf members =
        Cluster
            { root
            , runs = length . nubOrd . map (.ref.run) . toList $ members
            , gaps = length members
            , shownGap = fromMaybe (NonEmpty.head byRef) (find ((== root) . (.ref)) byRef)
            }
      where
        root = (NonEmpty.head members).root
        byRef = NonEmpty.sortWith (.ref) members

clusterLines :: [Cluster] -> Text
clusterLines clusters =
    terminalLines
        (map Just ["runs", "gaps", "root", "severity", "text"] : map line shown)
        <> if null rest then "" else tshow (length rest) <> " more\n"
  where
    (shown, rest) = splitAt most clusters
    line cluster =
        [ Just (tshow cluster.runs)
        , Just (tshow cluster.gaps)
        , Just (eventRefText cluster.root)
        , Just (severityText cluster.shownGap.severity)
        , Just (sanitize cluster.shownGap.text)
        ]

{- | The query of a line's cases, the newest first, so its first row holds the
detail the line shows. A signal whose detail the report keeps back does not
select it here either.
-}
casesLine :: UTCTime -> SignalGroup -> Text
casesLine since group = "The cases of the first line: " <> sqlLoad query <> "\n"
  where
    query =
        Text.unwords
            [ "SELECT " <> Text.intercalate ", " columns <> " FROM v_signals"
            , "WHERE signal = " <> sqlText group.signal.text
            , "AND code IS " <> maybe "NULL" sqlText group.code
            , "AND time >= " <> sqlText (timeText since)
            , "ORDER BY " <> newestFirst
            ]
    columns = ["run_id", "seq", "time"] <> ["detail" | showsDetail group.signal]

{- | The order of a group's cases in SQL. "App.Reports" picks the detail a line
shows by it too, so that detail is on the first case.
-}
newestFirst :: Text
newestFirst = "time DESC, run_id, seq DESC"

-- | Whether the report may print this signal's detail, or select it.
showsDetail :: Signal -> Bool
showsDetail = (== WithDetail) . treatmentOf
