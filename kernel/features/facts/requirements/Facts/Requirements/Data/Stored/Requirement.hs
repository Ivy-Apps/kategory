{- | A requirement as the log saves it (ISO/IEC/IEEE 29148:2018 s5.2.8): what
must hold, and where it comes from. Its id is the kernel's own, @R1@ on, unique
and never used again; its text is versioned, a change of it its next version.

@state requirement add|change|drop@ edit them, and @state requirements@
prints the live ones as the file the review-lead reads.
-}
module Facts.Requirements.Data.Stored.Requirement (
    Source (..),
    sourceText,
    Requirement (..),
) where

import Data.Text (Text)
import Shared.Stored.PrSource (linkedIssueName, prBodyName)
import Shared.Stored.StepArtifact (NonBlank)

{- | Where a requirement comes from: the plan's acceptance criteria, a
decision, a security topic, or the PR under review's body or linked issue.
-}
data Source = Plan | Decision | Security | PrBody | LinkedIssue
    deriving stock (Eq, Show, Enum, Bounded)

-- | As @--source@ and the log spell it: the PR's two as their gathered sources do.
sourceText :: Source -> Text
sourceText = \case
    Plan -> "plan"
    Decision -> "decision"
    Security -> "security"
    PrBody -> prBodyName
    LinkedIssue -> linkedIssueName

-- | What must hold, one line, and where it comes from: a change keeps the source.
data Requirement = Requirement {source :: Source, text :: NonBlank}
    deriving stock (Eq, Show)
