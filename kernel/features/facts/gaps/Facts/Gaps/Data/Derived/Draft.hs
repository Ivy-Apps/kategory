-- | A gap before it is logged: a command's, or a hand-back line's.
module Facts.Gaps.Data.Derived.Draft (
    GapDraft (..),
    GapLine (..),
) where

import Facts.Gaps.Data.Stored.Gap (
    Evidence,
    GapArea,
    GapKind,
    GapSource,
    GapText,
    Severity,
 )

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

{- | A hand-back's @Gap: <source> <kind> <severity> <text>@ line, or one
whose words do not read so, its source left out among them: never refused,
it logs no gap, and recording it prints the fix that logs it.
-}
data GapLine = WellFormed GapSource GapKind Severity GapText | Malformed GapText
    deriving stock (Eq, Show)
