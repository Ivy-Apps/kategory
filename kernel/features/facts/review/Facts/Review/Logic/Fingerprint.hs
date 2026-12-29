-- | What a finding is told by across rounds: its fingerprint.
module Facts.Review.Logic.Fingerprint (
    Fingerprint,
    fingerprintText,
    fingerprint,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Facts.Review.Data.Stored.Finding (
    Finding (..),
    FindingId,
    lane,
    locationPath,
    titleKey,
    titleKeyText,
 )
import Facts.Review.Data.Stored.Reviewer (ruleText)
import Shared.Artifact (sha256Of)
import Shared.Stored.Artifact (Sha256, sha256Text)
import Shared.Stored.FilePath (pathText)

{- | A finding's identity across rounds, for a tool that tracks it from one
report to the next: the same file, rule and title give the same print,
whatever its id, round, line, severity, why or fix. Recipe v1, frozen: the
SHA-256 of the UTF-8 bytes of the path, the 'ruleText' and the title
(case-folded, trimmed, inner whitespace one space), joined by NUL. A change
to the recipe is a new version. The title is not NFC-normalised.
-}
newtype Fingerprint = Fingerprint Sha256
    deriving stock (Eq, Show)

-- | 64 lowercase hex digits.
fingerprintText :: Fingerprint -> Text
fingerprintText (Fingerprint digest) = sha256Text digest

fingerprint :: Finding FindingId -> Fingerprint
fingerprint finding =
    Fingerprint
        ( sha256Of
            ( Text.encodeUtf8
                ( Text.intercalate
                    "\NUL"
                    [ pathText (locationPath finding.location)
                    , ruleText (lane finding)
                    , titleKeyText (titleKey finding.title)
                    ]
                )
            )
        )
