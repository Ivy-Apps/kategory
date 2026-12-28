-- | Generators of the ids a log names its things by, and of its instants.
module Shared.Testlib.IdGen (
    genRunId,
    genEventRef,
    genIdText,
    lineBreaks,
    genQId,
    genEventId,
    genTaskId,
    genTaskRef,
    genSeq,
    genSliceId,
    genShardId,
    genDigest,
    genKey,
    genTime,
    genRequirementId,
    genVerdictKey,
    genVerdicts,
    genPicks,
) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime (..), picosecondsToDiffTime)
import Data.Time.Calendar (Day (..))
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.Id (
    AgentId (..),
    Digest (..),
    EventId (..),
    EventRef (..),
    Key (..),
    RunId (..),
    ShardId,
    SliceId (..),
    TaskRef (..),
    parseEventId,
    parseRunId,
 )
import Shared.Stored.QId (QId (..))
import Shared.Stored.RequirementId (RequirementId, Version (..))
import Shared.Stored.StepArtifact (
    Judgement,
    Label (..),
    Picks (..),
    TaskId (..),
    VerdictKey (..),
 )
import Shared.Stored.Words (breaksLine)
import Shared.Testlib.ArtifactGen (genHex)
import Shared.Testlib.JsonGen (genIJsonNatural)
import Shared.Testlib.Spelled (requirementId, shardIds, sliceId)
import Shared.Testlib.TextGen (genSet, genText)

-- | The main agent or a subagent.
genKey :: Gen Key
genKey = Gen.choice [pure Main, AgentKey . AgentId <$> genText]

genTaskId :: Gen TaskId
genTaskId = TaskId <$> Gen.element ["t1", "t2", "t3", "t4", "t5"]

genSliceId :: Gen SliceId
genSliceId = sliceId <$> Gen.element ["s1", "s2", "s3", "s4", "s5"]

genShardId :: Gen ShardId
genShardId = Gen.element shardIds

genRequirementId :: Gen RequirementId
genRequirementId = requirementId <$> Gen.integral (Range.linear 1 50)

genTaskRef :: Gen TaskRef
genTaskRef = TaskRef <$> genTaskId <*> genSeq

-- | A seq of the log, an I-JSON integer.
genSeq :: Gen Natural
genSeq = Gen.integral (Range.linear 1 5000)

-- | Few labels and requirements, so rounds share them often.
genPicks :: Gen Picks
genPicks = Picks <$> genSet (Label <$> Gen.element ["A", "B", "C"]) <*> genVerdicts

genVerdicts :: Gen (Map.Map VerdictKey Judgement)
genVerdicts =
    Map.fromList
        <$> Gen.list (Range.linear 0 2) ((,) <$> genVerdictKey <*> Gen.enumBounded)

-- | Keyed at R1 or R2, v1 or v2, or legacy: a log from before ids holds these.
genVerdictKey :: Gen VerdictKey
genVerdictKey =
    Gen.choice
        [ Keyed . requirementId
            <$> Gen.integral (Range.linear 1 2)
            <*> (Version <$> Gen.integral (Range.linear 1 2))
        , Legacy <$> Gen.element ["R1", "the docs build"]
        ]

-- | A hook record's digest: FNV-1a 64's 16 lowercase hex.
genDigest :: Gen Digest
genDigest = Digest <$> genHex 16

-- | Any instant the clock stamps: whole milliseconds, 1968 to 2077.
genTime :: Gen UTCTime
genTime =
    UTCTime . ModifiedJulianDay
        <$> Gen.integral (Range.linear 40000 80000)
        <*> ( picosecondsToDiffTime . (* 1000000000)
                <$> Gen.integral (Range.linear 0 (86400 * 1000 - 1))
            )

-- | Any run id the kernel accepts.
genRunId :: Gen RunId
genRunId = Gen.mapMaybe parseRunId genIdText

-- | Any line of any run: a gap's evidence, or the root a link names.
genEventRef :: Gen EventRef
genEventRef = EventRef <$> genRunId <*> genIJsonNatural

{- | Raw id text, often with a line break, so a property sees whether the id
parsers refuse one: 'Gen.unicode' alone almost never draws one.
-}
genIdText :: Gen Text
genIdText =
    Gen.text
        (Range.linear 1 8)
        (Gen.frequency [(9, Gen.unicode), (1, Gen.element lineBreaks)])

lineBreaks :: [Char]
lineBreaks = filter breaksLine [minBound .. maxBound]

genQId :: Gen QId
genQId = QId <$> genRunId <*> Gen.integral (Range.linear 0 1000)

genEventId :: Gen EventId
genEventId =
    Gen.choice
        [ Numbered <$> genRunId <*> Gen.integral (Range.linear 0 1000)
        , Gen.mapMaybe (parseEventId . ("h:" <>)) genIdText
        ]
