{- | The gaps projection (#552 Appendix A): the friction each run logged
(@gaps@), where its fix stands, and what backs it (@gap_evidence@). Every
row is the last state's of the trace: a gap is never dropped, and its
status is the newest the fold took.
-}
module Facts.Gaps.View.Table (
    projection,
    rows,
    GapRow (..),
    gapInsert,
    evidenceInserts,
    openStatuses,
    StatusCells (..),
    statusCells,
    storedStatus,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (roleText)
import Engine.Store.Column (runIdValue)
import Engine.Store.Projection (Projection (..), enumIn, enumLiteral, spellings)
import Engine.Store.Table (
    Insert,
    Table,
    Value (..),
    insertInto,
    integer,
    nullable,
    strictTable,
 )
import Facts.Gaps.Data.Derived.State (
    GapStatus (..),
    StatusCase (..),
    Tracked (..),
 )
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    gapAreaText,
    gapKindText,
    gapSourceMeaning,
    gapSourceText,
    gapTextText,
    severityMeaning,
    severityText,
 )
import Facts.Gaps.Logic.Status (openCase, statusCase)
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (parseUri, uriText)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (EventRef (..), RunId)
import Shared.Stored.Text (oneLineText, parseOneLine)

projection :: Projection
projection =
    Projection
        { name = "gaps"
        , version = 3
        , tables = gaps :| [gapEvidence]
        }

-- | The run's rows in every table of this projection, from its gaps, each with its line's seq.
rows :: RunId -> [(Natural, Tracked)] -> [Insert]
rows run gaps' = foldMap (\row -> gapInsert row : evidenceInserts row) gapRows
  where
    gapRows = [GapRow run n tracked | (n, tracked) <- gaps']

-- | A gap the run logged, by the seq of its @gap@ line, and where its fix stands.
data GapRow = GapRow {runId :: RunId, id :: Natural, tracked :: Tracked}
    deriving stock (Eq, Show)

-- | A gap's status as its row spells it.
gapStatusName :: StatusCase -> Text
gapStatusName = \case
    OpenCase -> "open"
    FixProposedCase -> "fix_proposed"
    FixedCase -> "fixed"
    WontFixCase -> "wont_fix"
    LinkedCase -> "linked"

{- | The spellings of the statuses 'openCase' holds open: the runs report
counts a run's open gaps by them, so open has one definition.
-}
openStatuses :: [Text]
openStatuses = [gapStatusName c | c <- [minBound .. maxBound], openCase c]

data EvidenceKind = EventEvidence | UrlEvidence
    deriving stock (Eq, Show, Enum, Bounded)

evidenceKindName :: EvidenceKind -> Text
evidenceKindName = \case
    EventEvidence -> "event"
    UrlEvidence -> "url"

gapInsert :: GapRow -> Insert
gapInsert row =
    insertInto
        "gaps"
        ( ("run_id", runIdValue row.runId)
            :| [ ("id", integer row.id)
               , ("source", SqlText (gapSourceText gap.source))
               , ("kind", SqlText (gapKindText gap.kind))
               , ("severity", SqlText (severityText gap.severity))
               , ("area", SqlText (gapAreaText gap.area))
               , ("text", SqlText (gapTextText gap.text))
               , ("reporter_role", SqlText (roleText gap.reporter))
               , ("status", SqlText cells.status)
               , ("fix_pr_url", nullable SqlText cells.fixPrUrl)
               , ("wont_fix_reason", nullable SqlText cells.wontFixReason)
               , ("root_run_id", nullable (runIdValue . (.run)) cells.root)
               , ("root_seq", nullable (integer . (.seq)) cells.root)
               ]
        )
  where
    gap = row.tracked.gap
    cells = statusCells row.tracked.status

{- | A gap's status as its row's cells spell it: the status, the fix's pull
request, the wont-fix reason and the root a linked gap names.
-}
data StatusCells = StatusCells
    { status :: Text
    , fixPrUrl :: Maybe Text
    , wontFixReason :: Maybe Text
    , root :: Maybe EventRef
    }
    deriving stock (Eq, Show)

statusCells :: GapStatus -> StatusCells
statusCells status = StatusCells (gapStatusName (statusCase status)) pr why root
  where
    (pr, why, root) = case status of
        Open -> (Nothing, Nothing, Nothing)
        FixProposed url -> (Just (uriText url), Nothing, Nothing)
        Closed (Fixed url) -> (Just (uriText url), Nothing, Nothing)
        Closed (WontFix reason) -> (Nothing, Just (oneLineText reason), Nothing)
        Linked named -> (Nothing, Nothing, Just named)

{- | The status 'statusCells' spelled as these cells; 'Nothing' for cells it
never spells.
-}
storedStatus :: StatusCells -> Maybe GapStatus
storedStatus cells =
    parseByName gapStatusName cells.status >>= \case
        OpenCase -> Just Open
        FixProposedCase -> FixProposed <$> (parseUri =<< cells.fixPrUrl)
        FixedCase -> Closed . Fixed <$> (parseUri =<< cells.fixPrUrl)
        WontFixCase -> Closed . WontFix <$> (parseOneLine =<< cells.wontFixReason)
        LinkedCase -> Linked <$> cells.root

-- | Each piece of a gap's evidence, in the order given, from 1.
evidenceInserts :: GapRow -> [Insert]
evidenceInserts row =
    [ insertInto
        "gap_evidence"
        ( ("run_id", runIdValue row.runId)
            :| [ ("gap_id", integer row.id)
               , ("ordinal", integer ordinal)
               , ("kind", SqlText (evidenceKindName kind))
               , ("event_run_id", nullable (runIdValue . (.run)) event)
               , ("event_seq", nullable (integer . (.seq)) event)
               , ("url", nullable (SqlText . uriText) url)
               ]
        )
    | (ordinal, evidence) <- zip [1 :: Natural ..] row.tracked.gap.evidence
    , let (kind, event, url) = case evidence of
            OfEvent ref -> (EventEvidence, Just ref, Nothing)
            OfUrl uri -> (UrlEvidence, Nothing, Just uri)
    ]

gaps :: Table
gaps =
    strictTable
        "gaps"
        [ "  -- Friction an agent hit with a flow, a skill or state itself."
        , ""
        , "  -- The run that recorded the gap."
        , "  run_id          TEXT    NOT NULL REFERENCES runs (id),"
        , "  -- The seq of the gap event."
        , "  id              INTEGER NOT NULL,"
        , "  -- Who owns the fix: the newest source the run named. "
            <> Text.unwords
                [ gapSourceText s <> ": " <> gapSourceMeaning s <> "."
                | s <- [minBound .. maxBound]
                ]
        , "  source          TEXT    NOT NULL"
        , "                  CONSTRAINT gaps_source_enum CHECK (source IN "
            <> spellings gapSourceText
            <> "),"
        , "  -- Which part of the harness the gap is in."
        , "  kind            TEXT    NOT NULL"
        , "                  CONSTRAINT gaps_kind_enum CHECK ("
        , "                    kind IN " <> spellings gapKindText <> "),"
        , "  -- How much it hurt. "
            <> Text.unwords
                [ severityText s <> ": " <> severityMeaning s <> "."
                | s <- [minBound .. maxBound]
                ]
        , "  severity        TEXT    NOT NULL"
        , "                  CONSTRAINT gaps_severity_enum CHECK (severity IN "
            <> spellings severityText
            <> "),"
        , "  -- The step, skill or command the gap is in."
        , "  area            TEXT    NOT NULL,"
        , "  -- What happened, in the reporter's words."
        , "  text            TEXT    NOT NULL,"
        , "  -- The role that reported it: the lead's, or the worker whose hand-back held a Gap: line."
        , "  reporter_role   TEXT    NOT NULL,"
        , "  -- open: nothing done. fix_proposed: a pull request may fix it, the gap still counts as open. fixed: a pull request fixes it, merged or still open. wont_fix: closed with a reason. linked: a duplicate, its root's fix its fix."
        , "  status          TEXT    NOT NULL"
        , "                  CONSTRAINT gaps_status_enum CHECK (status IN "
            <> spellings gapStatusName
            <> "),"
        , "  -- The pull request that fixes the gap. Set only when fix_proposed or fixed."
        , "  fix_pr_url      TEXT,"
        , "  -- Why the gap will not be fixed. Set only when wont_fix."
        , "  wont_fix_reason TEXT,"
        , "  -- The run of the gap a linked gap names: a gap of its cluster, the root or nearer it. Set only when linked."
        , "  -- No foreign key: the gap may lie in another run, or be voided, which makes this gap a root again."
        , "  -- A report resolves each gap's root and its status across runs."
        , "  root_run_id     TEXT,"
        , "  -- The seq of that gap. Set only when linked."
        , "  root_seq        INTEGER,"
        , "  PRIMARY KEY (run_id, id),"
        , "  FOREIGN KEY (run_id, id) REFERENCES events (run_id, seq),"
        , "  CONSTRAINT gaps_fix_pr_url_iff_fix_proposed_or_fixed CHECK ((fix_pr_url IS NOT NULL) = (status IN "
            <> enumIn (map gapStatusName [FixProposedCase, FixedCase])
            <> ")),"
        , "  CONSTRAINT gaps_wont_fix_reason_iff_wont_fix CHECK ((wont_fix_reason IS NOT NULL) = (status = "
            <> enumLiteral (gapStatusName WontFixCase)
            <> ")),"
        , "  CONSTRAINT gaps_root_run_id_iff_linked CHECK ((root_run_id IS NOT NULL) = (status = "
            <> enumLiteral (gapStatusName LinkedCase)
            <> ")),"
        , "  CONSTRAINT gaps_root_seq_iff_linked CHECK ((root_seq IS NOT NULL) = (status = "
            <> enumLiteral (gapStatusName LinkedCase)
            <> "))"
        ]

gapEvidence :: Table
gapEvidence =
    strictTable
        "gap_evidence"
        [ "  -- What backs a gap, in the order given: an event of any run, or a URL."
        , "  -- A registered file is an event too: its artifact event."
        , ""
        , "  -- The run of the gap."
        , "  run_id       TEXT    NOT NULL REFERENCES runs (id),"
        , "  -- The gap: gaps.id."
        , "  gap_id       INTEGER NOT NULL,"
        , "  -- The place of this piece in the gap's evidence list, from 1."
        , "  ordinal      INTEGER NOT NULL,"
        , "  -- event: an event in the store. url: a web address."
        , "  kind         TEXT    NOT NULL"
        , "               CONSTRAINT gap_evidence_kind_enum CHECK (kind IN "
            <> spellings evidenceKindName
            <> "),"
        , "  -- The run of the event. Set only when event."
        , "  -- No foreign key: the reporter typed the reference, and the command checks it."
        , "  event_run_id TEXT,"
        , "  -- The seq of the event. Set only when event."
        , "  event_seq    INTEGER,"
        , "  -- The web address. Set only when url."
        , "  url          TEXT,"
        , "  PRIMARY KEY (run_id, gap_id, ordinal),"
        , "  FOREIGN KEY (run_id, gap_id) REFERENCES gaps (run_id, id),"
        , "  CONSTRAINT gap_evidence_event_run_id_iff_event CHECK ((event_run_id IS NOT NULL) = (kind = "
            <> enumLiteral (evidenceKindName EventEvidence)
            <> ")),"
        , "  CONSTRAINT gap_evidence_event_seq_iff_event CHECK ((event_seq IS NOT NULL) = (kind = "
            <> enumLiteral (evidenceKindName EventEvidence)
            <> ")),"
        , "  CONSTRAINT gap_evidence_url_iff_url CHECK ((url IS NOT NULL) = (kind = "
            <> enumLiteral (evidenceKindName UrlEvidence)
            <> "))"
        ]
