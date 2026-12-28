{- | A gap: a flaw a run met in the flow, its prose or its tools, typed so a
report can rank it, and where its fix stands (#552's Appendix B, Gaps). A
gap is logged open; a status event moves it along 'transition', in the
gap's own run, whatever state that run is in. A closed gap stays closed: a
gap that comes back is a new gap, its evidence pointing at the old one.
-}
module Facts.Gaps.Data.Stored.Gap (
    Gap (..),
    GapSource (..),
    gapSourceText,
    gapSourceMeaning,
    GapKind (..),
    gapKindText,
    Severity (..),
    severityText,
    severityMeaning,
    GapArea (..),
    gapAreaText,
    Evidence (..),
    GapText,
    gapTextText,
    parseGapText,
    GapDraft (..),
    draft,
    filed,
    GapLine (..),
    parseGapLine,
    gapLineText,
    gapLineRule,
    lineGap,
    GapStatus (..),
    Closure (..),
    GapMove (..),
    GapChange (..),
    StatusChange (..),
    statusGapChange,
    Transition (..),
    transition,
    Tracked (..),
    isOpen,
    StatusCase (..),
    statusCase,
    openCase,
    linkingType,
) where

import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Data.Char (isSpace)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole)
import Shared.Stored.Artifact (Uri)
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.Id (EventRef)
import Shared.Stored.Text (OneLine, oneLineText, parseOneLine)

data Gap = Gap
    { source :: GapSource
    , kind :: GapKind
    , severity :: Severity
    , area :: GapArea
    , text :: GapText
    , reporter :: AgentRole
    -- ^ The role that saw it: the run's lead, or the worker whose hand-back named it.
    , evidence :: [Evidence]
    -- ^ In the order given (POSIX Guideline 11 for a repeated option).
    }
    deriving stock (Eq, Show)

{- | Who owns the gap's fix: the agent harness, the project's code, or the
project's tooling and CI. A gap logged before sources were named is 'Harness'.
-}
data GapSource = Harness | Code | Setup
    deriving stock (Eq, Show, Enum, Bounded)

-- | A gap source as the log, the CLI and a hand-back's @Gap:@ line spell it.
gapSourceText :: GapSource -> Text
gapSourceText = \case
    Harness -> "harness"
    Code -> "code"
    Setup -> "setup"

{- | What a source means: whose fix it is. The gaps table's comment and the
agents' prose (@state render gaps@) both read it.
-}
gapSourceMeaning :: GapSource -> Text
gapSourceMeaning = \case
    Harness -> "the agent harness: its flow, prose, tools and hooks"
    Code -> "the project's own code"
    Setup -> "the project's tooling, CI and environment"

data GapKind = Kernel | Prose | Tool | Permission | Ci | Process | Other
    deriving stock (Eq, Show, Enum, Bounded)

-- | A gap kind as the log, the CLI and a hand-back's @Gap:@ line spell it.
gapKindText :: GapKind -> Text
gapKindText = \case
    Kernel -> "kernel"
    Prose -> "prose"
    Tool -> "tool"
    Permission -> "permission"
    Ci -> "ci"
    Process -> "process"
    Other -> "other"

-- | Worst first: the order @state resume@ lists open gaps in.
data Severity = Blocker | Slowdown | Papercut
    deriving stock (Eq, Ord, Show, Enum, Bounded)

severityText :: Severity -> Text
severityText = \case
    Blocker -> "blocker"
    Slowdown -> "slowdown"
    Papercut -> "papercut"

{- | When a severity fits: how much the gap hurt the run. The gaps table's
comment and the agents' prose (@state render gaps@) both read it.
-}
severityMeaning :: Severity -> Text
severityMeaning = \case
    Blocker -> "the run could not go on"
    Slowdown -> "it cost time or tokens"
    Papercut -> "an annoyance"

{- | Where the gap was met: by default the step the run was at, or a hand-back
closed; any one line, not blank, @--area@ gives.
-}
newtype GapArea = GapArea OneLine
    deriving stock (Eq, Show)

gapAreaText :: GapArea -> Text
gapAreaText (GapArea area) = oneLineText area

-- | What shows the gap: a line of any run, as an artifact's line names a file, or a URL.
data Evidence = OfEvent EventRef | OfUrl Uri
    deriving stock (Eq, Show)

-- | A gap's text: one line, not blank. Only 'parseGapText' builds one.
newtype GapText = GapText OneLine
    deriving stock (Eq, Show)

gapTextText :: GapText -> Text
gapTextText (GapText text) = oneLineText text

parseGapText :: Text -> Maybe GapText
parseGapText raw
    | Text.null (Text.strip raw) = Nothing
    | otherwise = GapText <$> parseOneLine raw

{- | A gap as @state record gap@ gives it, before the run fills in the area
it left out and the reporter.
-}
data GapDraft = GapDraft
    { source :: GapSource
    , kind :: GapKind
    , severity :: Severity
    , area :: Maybe GapArea
    , text :: GapText
    , evidence :: [Evidence]
    }
    deriving stock (Eq, Show)

{- | A bare gap's defaults (#552's Appendix B): kind other, severity slowdown,
no evidence. Its source has none: the reporter names who owns the fix.
-}
draft :: GapSource -> GapText -> GapDraft
draft source text = GapDraft source Other Slowdown Nothing text []

-- | The gap a draft logs, met here by this role.
filed :: GapArea -> AgentRole -> GapDraft -> Gap
filed here reporter d =
    Gap
        { source = d.source
        , kind = d.kind
        , severity = d.severity
        , area = fromMaybe here d.area
        , text = d.text
        , reporter
        , evidence = d.evidence
        }

{- | A hand-back's @Gap: <source> <kind> <severity> <text>@ line, or one
whose words do not read so, its source left out among them: never refused,
it logs no gap, and recording it prints the fix that logs it.
-}
data GapLine = WellFormed GapSource GapKind Severity GapText | Malformed GapText
    deriving stock (Eq, Show)

{- | A hand-back line that starts @Gap:@, indented or as a @- @ or @* @ list
item as agents write it; a blank value is no gap, nor is any other line.
-}
parseGapLine :: Text -> Maybe GapLine
parseGapLine = parseGapValue <=< Text.stripPrefix "Gap:" . unlisted . Text.stripStart
  where
    unlisted text =
        maybe
            text
            Text.stripStart
            (asum [Text.stripPrefix marker text | marker <- ["- ", "* "]])

{- | The value after @Gap:@: source, kind, severity and text, else
malformed. A line with no source word is malformed: no default names who
owns the fix.
-}
parseGapValue :: Text -> Maybe GapLine
parseGapValue raw = sourced <|> (Malformed <$> parseGapText value)
  where
    value = Text.strip raw
    sourced = do
        let (sourceWord, afterSource) = word value
            (kindWord, afterKind) = word afterSource
            (severityWord, rest) = word afterKind
        WellFormed
            <$> parseByName gapSourceText sourceWord
            <*> parseByName gapKindText kindWord
            <*> parseByName severityText severityWord
            <*> parseGapText (Text.strip rest)
    word = Text.break isSpace . Text.stripStart

-- | The value a @Gap:@ line holds, as 'parseGapLine' reads it back after @Gap: @.
gapLineText :: GapLine -> Text
gapLineText = \case
    WellFormed source kind severity text ->
        Text.unwords
            [ gapSourceText source
            , gapKindText kind
            , severityText severity
            , gapTextText text
            ]
    Malformed text -> gapTextText text

-- | The words a @Gap:@ line takes, as a malformed one is told.
gapLineRule :: Text
gapLineRule =
    "Gap: <source> <kind> <severity> <text>, source "
        <> choices gapSourceText
        <> ", kind "
        <> choices gapKindText
        <> ", severity "
        <> choices severityText

{- | The gap a hand-back's line logs, met at the step it closes by the worker
that sent it: none for a malformed line.
-}
lineGap :: GapArea -> AgentRole -> GapLine -> Maybe Gap
lineGap here reporter = \case
    WellFormed source kind severity text ->
        Just (filed here reporter (GapDraft source kind severity Nothing text []))
    Malformed _ -> Nothing

{- | Where a gap's fix stands. A linked gap duplicates the gap it names,
maybe in another run: that gap's fix is its fix.
-}
data GapStatus = Open | FixProposed Uri | Closed Closure | Linked EventRef
    deriving stock (Eq, Show)

-- | How a gap closed: fixed by a PR, or left as it is, and why.
data Closure = Fixed Uri | WontFix OneLine
    deriving stock (Eq, Show)

-- | A status event: a fix proposed in a PR, or the gap closed.
data GapMove = Propose Uri | Close Closure
    deriving stock (Eq, Show)

{- | What a later event does to a logged gap, naming it by its seq: move its
status on, name who owns its fix, or link it to the gap it duplicates.
-}
data GapChange = Moves GapMove | Sources GapSource | SameAs EventRef
    deriving stock (Eq, Show)

-- | A change to where a gap's fix stands: a move, or a link to the gap it duplicates.
data StatusChange = Moving GapMove | Linking EventRef
    deriving stock (Eq, Show)

-- | A status change as the change a gap command names.
statusGapChange :: StatusChange -> GapChange
statusGapChange = \case
    Moving move -> Moves move
    Linking root -> SameAs root

-- | What a status change does to a gap.
data Transition
    = To GapStatus
    | -- | The PR proposed already is proposed again, or the link made already made again: a no-op.
      Again
    | -- | The gap closed already, so: every change is refused.
      Shut Closure
    | -- | A fix is proposed in this PR, so: a link is refused, as only an open gap links.
      Pending Uri
    deriving stock (Eq, Show)

{- | Appendix B's gap table, as one run sees it: an open gap or one with a
fix proposed takes every move, a new PR replacing the last; a closed one
takes none. Only an exactly open gap links. A linked gap takes a move or a
link elsewhere here: whether its root still holds it, so that its root moves
for it, needs the root's run, which 'Facts.Gaps.Logic.Cluster.linkedTo' judges
before the event is logged. A member of a voided root is open again.
-}
transition :: GapStatus -> StatusChange -> Transition
transition status change = case (status, change) of
    (Closed closure, Moving _) -> Shut closure
    (Closed closure, Linking _) -> Shut closure
    (Linked _, Moving move) -> To (after move)
    (Linked root, Linking again) | again == root -> Again
    (Linked _, Linking root) -> To (Linked root)
    (Open, Moving move) -> To (after move)
    (Open, Linking root) -> To (Linked root)
    (FixProposed current, Moving (Propose pr)) | pr == current -> Again
    (FixProposed _, Moving move) -> To (after move)
    (FixProposed current, Linking _) -> Pending current
  where
    after = \case
        Propose pr -> FixProposed pr
        Close closure -> Closed closure

-- | A gap the run logged, and where its fix stands.
data Tracked = Tracked {gap :: Gap, status :: GapStatus}
    deriving stock (Eq, Show)

-- | Open, or a fix proposed and not yet merged: still a gap.
isOpen :: GapStatus -> Bool
isOpen = openCase . statusCase

-- | A status by its case alone, its PR, reason and root dropped, as a gap's row spells it.
data StatusCase = OpenCase | FixProposedCase | FixedCase | WontFixCase | LinkedCase
    deriving stock (Eq, Show, Enum, Bounded)

statusCase :: GapStatus -> StatusCase
statusCase = \case
    Open -> OpenCase
    FixProposed _ -> FixProposedCase
    Closed (Fixed _) -> FixedCase
    Closed (WontFix _) -> WontFixCase
    Linked _ -> LinkedCase

{- | Whether gaps of this case are open: the one open-gap rule, which
'isOpen', resume's open gaps and the runs report's count share. A linked
gap is not: its root counts for it.
-}
openCase :: StatusCase -> Bool
openCase = \case
    OpenCase -> True
    FixProposedCase -> True
    FixedCase -> False
    WontFixCase -> False
    LinkedCase -> False

{- | The event type of a gap's link to the gap it duplicates: the store reads
every run holding one to resolve a link.
-}
linkingType :: Text
linkingType = "gap_same"
