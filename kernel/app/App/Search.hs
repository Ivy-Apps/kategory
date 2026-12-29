{- | @state show --find@: the past runs that hold these words, best first. It
decodes only the events that hold texts ("App.RunTexts") and ranks them in
the store's in-memory index. The best runs alone are read whole, for their
status. A run it cannot read is skipped and counted.
-}
module App.Search (
    Query (..),
    Runs (..),
    FoundRun (..),
    inWindow,
    docs,
    pageOf,
    Found (..),
    Hit (..),
    hitOf,
    statusIn,
    statusText,
    foundText,
) where

import App.Reports (readBack)
import App.RunTexts
import Control.Monad (join)
import Data.Either (partitionEithers)
import Data.Foldable (find, toList)
import Data.Int (Int64)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Engine.Run.Stored.Event (
    AgentLaunch (..),
    EngineEvent (..),
    Start (..),
 )
import Engine.Store.Effects.Log (Reader)
import Engine.Store.EventRow (EventRow (..))
import Engine.Store.Query (Bounds (..))
import Engine.Store.Search (Doc (..), Word, wordText)
import Engine.Store.Table (Value (..))
import Engine.Store.Tsv (terminalLines)
import Engine.Store.Upcast (Upcasts)
import Run.Caller (OwnRun (..), ownRun)
import Run.Codec (Decoded (..), decodeRow)
import Run.Event hiding (eventType)
import Run.Fold (runStart, trace, traceLenient, unvoided)
import Run.Lifecycle (Standing (..), StatusCase (..), statusName)
import Run.Role (graphOf)
import Run.State (standingOf)
import Shared.Json (jsonText)
import Shared.Show (clippedLine, counted, sqlLoad, sqlText)
import Shared.Stored.Field qualified as Field
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.Id (RunId, SessionId (..), parseRunId, runIdText)
import Shared.Stored.StepArtifact (nonBlankText, repoText, runFlowName, urlText)
import Shared.Stored.Words (tshow)
import Prelude hiding (Word, until)

-- | What to look for, in the runs with an event in this window.
data Query = Query
    { words' :: NonEmpty Word
    , window :: Bounds
    , chief :: Text
    -- ^ The fleet flow's lead as its users call it: a word its runs are found by.
    }

-- | The window's runs, the one active last first.
data Runs = Runs
    { readable :: [FoundRun]
    , skipped :: Int
    -- ^ How many this kernel cannot read.
    }

data FoundRun = FoundRun
    { run :: RunId
    , lastActive :: Text
    -- ^ The time of its last event, as the store spells it.
    , launchTitle :: Maybe Text
    -- ^ Of the launch whose session started it for itself.
    , texts :: RunTexts
    }

{- | Reads the texts of every run once, whatever the window: a run's launch is
in another run's log. An event of a type or version this kernel does not know
is read too, so it fails to decode and its run is skipped.
-}
inWindow :: (Monad n) => Upcasts -> Reader n -> Bounds -> n Runs
inWindow upcasts ro window = do
    raw <-
        readBack
            ro
            [ "SELECT json_group_array(json_array(type, schema_version))"
            , "FROM (SELECT type, schema_version FROM events GROUP BY type, schema_version)"
            ]
            []
    let types = sortTypes upcasts (Set.fromList raw)
    stored <-
        readBack
            ro
            -- The cross join keeps the few types outside, so each one's events come by the index.
            [ "SELECT json_group_array("
            , "  json_array(run_id, seq, schema_version, type, time, session_id, data))"
            , "FROM (SELECT e.* FROM json_each(?1) AS wanted CROSS JOIN events AS e"
            , "  WHERE e.type = json_extract(wanted.value, '$[0]')"
            , "    AND e.schema_version = json_extract(wanted.value, '$[1]')"
            , "  ORDER BY e.position)"
            ]
            [SqlText (jsonText (Set.toList (types.unknown <> types.texts)))]
    active <-
        readBack
            ro
            [ "SELECT json_group_array(json_array(run_id, last))"
            , "FROM (SELECT run_id, max(time) AS last FROM events GROUP BY run_id"
            , "  HAVING max((?1 IS NULL OR time >= ?1) AND (?2 IS NULL OR time < ?2))"
            , "  ORDER BY last DESC, run_id)"
            ]
            ( map
                (maybe SqlNull (SqlText . Field.encode Field.time))
                [window.since, window.until]
            )
    pure (runsOf upcasts (map textRow stored) active)

-- | The columns a text is read by. The rest, a hook's id and a commit, hold none.
type TextRow = (Text, Int64, Int64, Text, Text, Maybe Text, Text)

textRow :: TextRow -> EventRow
textRow (runId, seq', schemaVersion, eventType, time, sessionId, payload) =
    EventRow
        { runId
        , seq = seq'
        , schemaVersion
        , eventType
        , time
        , sessionId
        , headSha = Nothing
        , hookDigest = Nothing
        , payload
        }

-- | These runs, each with its last time, read out of the text rows of every run, in append order.
runsOf :: Upcasts -> [EventRow] -> [(Text, Text)] -> Runs
runsOf upcasts stored active = Runs {readable, skipped = length unread}
  where
    (unread, readable) = partitionEithers (map readRun active)
    readRun (raw, lastActive) = maybe (Left raw) Right $ do
        run <- parseRunId raw
        logged <- Map.findWithDefault (Just []) raw logs
        pure
            FoundRun
                { run
                , lastActive
                , launchTitle = Map.lookup run titles
                , texts = runTexts logged
                }
    decoded = [(row, decodeRow upcasts row) | row <- stored]
    -- None for a run with a row that does not read.
    logs =
        fmap catMaybes . sequenceA
            <$> byKey [(row.runId, known read') | (row, read') <- decoded]
    known = \case
        Known e -> Just (Just e)
        Retired _ -> Just Nothing
        Unknown _ -> Nothing
    titles =
        launchTitles
            ( byKey
                [ (SessionId by, first' read')
                | (row, read') <- decoded
                , row.seq == 1
                , Just by <- [row.sessionId]
                ]
            )
            (catMaybes (Map.elems logs))
    first' = maybe (Left ()) Right . join . known

byKey :: (Ord k) => [(k, a)] -> Map k [a]
byKey pairs = Map.fromListWith (flip (<>)) [(key, [value]) | (key, value) <- pairs]

{- | Each launched session's title, by the run it started for itself, given the
first event of each run a session started. Of two launches the newest names it.
-}
launchTitles ::
    Map SessionId [Either () Envelope] -> [[Envelope]] -> Map RunId Text
launchTitles begun logs =
    Map.fromList
        [ (own, nonBlankText launch.title)
        | -- The oldest first, as a map keeps a key's last value.
        Envelope {event = OfEngine (Launched launch)} <-
            sortOn (.ts) (foldMap (fst . unvoided) logs)
        , OwnRun own <-
            [ownRun launch.session (Map.findWithDefault [] launch.session begun)]
        ]

-- | Every text to rank, those of the run active last first, so it leads a tie.
docs :: Text -> [FoundRun] -> [Doc]
docs chief found =
    [ Doc {run = runIdText one.run, text}
    | one <- found
    , text <- textsOf chief one
    , not (Text.null text)
    ]

textsOf :: Text -> FoundRun -> [Text]
textsOf chief FoundRun {launchTitle, texts} =
    foldMap (pure . flowWords . runFlowName . (.flow)) texts.origin
        <> toList texts.title
        <> toList launchTitle
        <> toList ((.text) <$> texts.goal)
        <> texts.instructions
        <> texts.answers
        <> [note.topic <> " " <> note.text | note <- texts.notes]
        <> texts.links
        <> [Text.unwords texts.files]
  where
    flowWords flow = case flow of
        FleetFlow -> flowText flow <> " " <> chief
        EngineerFlow -> flowText flow
        TenXFlow -> flowText flow
        ArchitectFlow -> flowText flow
        UpgraderFlow -> flowText flow
        ReviewFlow -> flowText flow
        PrReviewFlow -> flowText flow

-- | The best runs, which a search shows, and how many more it found, given the ranked ids.
pageOf :: [FoundRun] -> [Text] -> ([FoundRun], Int)
pageOf found ranked = (page, length more)
  where
    (page, more) = splitAt 20 (mapMaybe (`Map.lookup` byId) ranked)
    byId = Map.fromList [(runIdText one.run, one) | one <- found]

-- | What a search found: its page of hits, how many runs more, and how many it skipped.
data Found = Found {hits :: [Hit], more :: Int, skipped :: Int}

data Hit = Hit
    { found :: FoundRun
    , status :: Maybe StatusCase
    -- ^ None when no replay of its log tells it.
    }

-- | The hit of a run and its whole log, none when a line of it does not read.
hitOf :: FoundRun -> Maybe [Envelope] -> Hit
hitOf found logged = Hit {found, status = statusIn =<< nonEmpty =<< logged}

-- | A run's status by its whole log: by its flow's graph, or else by a lenient replay. None when neither tells it.
statusIn :: NonEmpty Envelope -> Maybe StatusCase
statusIn logged@(first' :| _) = do
    start <- runStart first'.event
    let g = graphOf (runFlowName start.flow)
    traced <- either (const Nothing) Just (trace g logged <> traceLenient g logged)
    pure $ case standingOf (snd (NonEmpty.last traced)) of
        RunActive -> ActiveCase
        RunStopped _ -> StoppedCase
        RunFinished -> FinishedCase

statusText :: Maybe StatusCase -> Text
statusText = maybe "unknown" statusName

-- | What the search prints: its window, then the hits, or what to try when there is none.
foundText :: Query -> Found -> Text
foundText query Found {hits, more, skipped} =
    windowLine query.window
        <> ( if null hits
                then noHit query.window
                else terminalLines (map (map Just . cellsOf) hits)
           )
        <> note
            (more > 0)
            ("and " <> tshow more <> " more: use rarer words or narrow --since")
        <> note
            (skipped > 0)
            ("skipped " <> counted skipped "run" "runs" <> " this state cannot read")
        <> note
            (null hits)
            ("or search every stored text: " <> sqlLoad (readyQuery query.words'))
  where
    note said text = if said then text <> "\n" else ""

windowLine :: Bounds -> Text
windowLine window =
    "window: " <> case (window.since, window.until) of
        (Nothing, Nothing) -> "every day\n"
        (Just from, Nothing) -> "from " <> timeOf from <> "\n"
        (Nothing, Just to) -> "before " <> timeOf to <> "\n"
        (Just from, Just to) -> "from " <> timeOf from <> ", before " <> timeOf to <> "\n"
  where
    timeOf :: UTCTime -> Text
    timeOf = Text.pack . iso8601Show

noHit :: Bounds -> Text
noHit window = case [option | (option, True) <- given] of
    [] -> "no run holds any of these words: try other words\n"
    options ->
        "no run in this window holds any of these words: drop "
            <> Text.intercalate " and " options
            <> " to search every day\n"
  where
    given = [("--since", isJust window.since), ("--until", isJust window.until)]

cellsOf :: Hit -> [Text]
cellsOf Hit {found = FoundRun {run, lastActive, launchTitle, texts}, status} =
    [ runIdText run
    , lastActive
    , statusText status
    , orDash (repoText <$> (texts.origin >>= (.repo)))
    , orDash (flowText . runFlowName . (.flow) <$> texts.origin)
    , orDash (runIdText <$> (texts.origin >>= (.parent)))
    , orDash . find (not . Text.null) . map (clippedLine 100) $
        catMaybes
            [ texts.title
            , launchTitle
            , (.text) <$> texts.goal
            , urlText <$> (reviewedPr . (.flow) =<< texts.origin)
            ]
    ]
  where
    orDash = fromMaybe "-"

{- | A SELECT over every stored text that holds one of the first five words,
newest first, each cut to 120 characters around a hit.
-}
readyQuery :: NonEmpty Word -> Text
readyQuery words' =
    "SELECT e.run_id, e.time, e.type, substr(j.atom, max(1, max(0, "
        <> Text.intercalate ", " places
        <> ") - 40), 120) AS text FROM events e, json_tree(e.data) j WHERE j.type = 'text' AND ("
        <> Text.intercalate " OR " (map (<> " > 0") places)
        <> ") ORDER BY e.position DESC LIMIT 20"
  where
    -- max takes a 0 first: with one argument it would be the aggregate.
    places =
        [ "instr(lower(j.atom), lower(" <> sqlText (wordText word) <> "))"
        | word <- NonEmpty.take 5 words'
        ]
