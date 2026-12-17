-- | The review domain's values from a test's literals, which always parse.
module State.Review.Fixtures (
    path,
    line,
    no,
    round',
    findingId,
    concernId,
    rid,
    text,
    prUrl,
    bareRun,
    findingAt,
    quoted,
    reason,
    known,
    attribute,
    diffFile,
) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import State.Requirement.Id (RequirementId, parseRequirementId)
import State.Review.Finding (
    ConcernId,
    Finding (..),
    FindingId,
    FindingNo,
    Line,
    Location,
    Path,
    Round,
    Severity,
    Stated (..),
    findingNoFrom,
    lineFrom,
    parseConcernId,
    parseFindingId,
    parsePath,
    roundFrom,
 )
import State.Review.Log (Change, DiffFile (..))
import State.Review.Render (Hunk, RunFacts (..))
import State.Review.Skip (Filter)
import State.Review.TestCode (noMarks)
import State.Review.Verification (Evidence (..), Quote (..), Reason (..))
import State.Step.Artifact (NonBlank, Url (..), knownNonBlank)

-- | The PR every review fixture is on.
prUrl :: Url
prUrl = Url "https://github.com/o/r/pull/1"

-- | A run's facts with no reviewer span, no time passed and no tokens known.
bareRun :: RunFacts
bareRun = RunFacts {reviewers = Map.empty, wallTime = 0, tokens = Map.empty}

path :: Text -> Path
path = known . parsePath

line :: Natural -> Line
line = known . lineFrom

no :: Natural -> FindingNo
no = known . findingNoFrom

round' :: Natural -> Round
round' = known . roundFrom

findingId :: Text -> FindingId
findingId = known . parseFindingId

concernId :: Text -> ConcernId
concernId = known . parseConcernId

rid :: Text -> RequirementId
rid = known . parseRequirementId

text :: Text -> NonBlank
text = knownNonBlank

{- | A finding with the id, at the location, of the severity. Its texts match
the golden payload's, @test/golden/payload/finding.json@.
-}
findingAt :: Text -> Location -> Severity -> Finding FindingId
findingAt fid location severity =
    Finding
        (findingId fid)
        location
        severity
        (text "the limiter resets on restart")
        (text "its count lives in memory")
        (text "keep the count in the store")
        Unstated

-- | A verdict's evidence: the quote on this line of this file.
quoted :: Text -> Natural -> Text -> Evidence
quoted file n cut = Evidence {path = path file, line = line n, quote = Quote (text cut)}

reason :: Text -> Reason
reason = Reason . text

known :: Maybe a -> a
known = fromMaybe (error "a test's literal parses")

{- | A diff file with no test marks, as gather reads a file with no
@review-test@ attribute and no Rust test span.
-}
diffFile :: Path -> Change -> Maybe Filter -> [Hunk] -> DiffFile
diffFile path' change filtered hunks =
    DiffFile {path = path', change, filtered, marks = noMarks, hunks}

-- | One @git check-attr -z@ entry: path, attribute and value, each NUL-ended.
attribute :: Text -> Text -> Text -> Text
attribute p name value = Text.concat [p, "\0", name, "\0", value, "\0"]
