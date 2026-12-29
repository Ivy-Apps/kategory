{- | A gap: a flaw a run met in the flow, its prose or its tools, typed so a
report can rank it, and where its fix stands (#552's Appendix B, Gaps). A
gap is logged open; a status event moves it along 'Facts.Gaps.Logic.Decide.transition', in the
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
    Closure (..),
    GapMove (..),
    linkingType,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole)
import Shared.Stored.Artifact (Uri)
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

-- | How a gap closed: fixed by a PR, or left as it is, and why.
data Closure = Fixed Uri | WontFix OneLine
    deriving stock (Eq, Show)

-- | A status event: a fix proposed in a PR, or the gap closed.
data GapMove = Propose Uri | Close Closure
    deriving stock (Eq, Show)

{- | The event type of a gap's link to the gap it duplicates: the store reads
every run holding one to resolve a link.
-}
linkingType :: Text
linkingType = "gap_same"
