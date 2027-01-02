-- | Notes a run may keep, and events that often name what they hold.
module Facts.Notes.Testlib.NotesGen (
    genNotes,
    genMovables,
    genNoteEvent,
    genRetierOf,
    genRetier,
    genMessage,
    genFact,
    genSeq,
) where

import Control.Monad (join)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (
    Captured (..),
    Item (..),
    Memory (..),
    Movable (..),
    Notes (..),
    Place (..),
    Stopgap (..),
 )
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Fact (
    Cited (..),
    Fact (..),
    Origin (..),
    lineSpan,
 )
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (AutonomousInstruction),
 )
import Facts.Notes.Data.Stored.Message (Message (..), MessageId (..))
import Facts.Notes.Data.Stored.Retier (Retier (..))
import Facts.Notes.Data.Stored.Stopgap (StopgapAt (..))
import Facts.Notes.Testlib.StopgapGen (stopgapKey)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Stored.FilePath (lineFrom, parsePath)
import Shared.Stored.Id (SpanId (..))
import Shared.Testlib.IdGen (genTime)
import Shared.Testlib.JsonGen (genIJson, genIJsonNatural)
import Shared.Testlib.PathGen (genArtifact)
import Shared.Testlib.TextGen (genNonBlank, genVerbatim)

{- | Each line's seq is one of 'genSeq', each stopgap's place one of two.
At most one instruction is the autonomous mode's, as in a log.
-}
genNotes :: Gen Notes
genNotes =
    Notes
        <$> genMemory
        <*> (oneMode <$> few genSeq genInstruction)
        <*> few genAt (Stopgap <$> genSeq <*> genIJson <*> genNonBlank)
  where
    genMemory =
        Memory
            <$> few genSeq genItem
            <*> (Map.mapWithKey place <$> few genSeq (Gen.either genSeq Gen.enumBounded))
            <*> few genSeq genVerbatim
    -- Only under a later line: no circle, as in a log.
    place n = either (\target -> Under (n + target)) Own
    genItem =
        Gen.choice
            [ pure Plain
            , File <$> Gen.enumBounded
            , pure Decision
            , Captured . Said <$> genMessage
            , Captured . Found <$> genFact
            ]
    oneMode instructions =
        let (modes, others) = Map.partition isMode instructions
         in others <> Map.take 1 modes
    isMode instruction = instruction.kind == AutonomousInstruction

-- | What some of the seqs of 'genNotes' are to a retier.
genMovables :: Gen (Map Natural Movable)
genMovables = few genSeq (Gen.element (Free : map (Bound . pure) [minBound ..]))

few :: (Ord key) => Gen key -> Gen a -> Gen (Map key a)
few key value = Gen.map (Range.linear 0 4) ((,) <$> key <*> value)

-- | Any event, over the seqs and the places of 'genNotes'.
genNoteEvent :: Gen NoteEvent
genNoteEvent =
    Gen.choice
        [ ArtifactLogged
            <$> genArtifact
            <*> pure Nothing
            <*> pure Nothing
            <*> pure mempty
            <*> Gen.enumBounded
        , Noted "topic" "text" mempty <$> Gen.enumBounded
        , Retiered <$> genSeq <*> genRetier genSeq
        , Instructed <$> genInstruction <*> Gen.maybe genSeq
        , StopgapSet <$> genAt <*> genIJson <*> genNonBlank
        , StopgapUnset <$> genAt <*> genNonBlank
        , UserMessage <$> genMessage
        , FactLogged <$> genFact
        ]

-- | Any change of a line, one it merges under of these seqs.
genRetier :: Gen Natural -> Gen Retier
genRetier seqs =
    Gen.choice
        [ Ranked <$> Gen.enumBounded <*> Gen.enumBounded
        , Fixed <$> Gen.enumBounded <*> genVerbatim
        , MergedUnder <$> seqs
        ]

genMessage :: Gen Message
genMessage = Message . MessageId <$> genNonBlank <*> genVerbatim <*> genTime

genFact :: Gen Fact
genFact =
    Fact
        <$> genVerbatim
        <*> Gen.maybe genNonBlank
        <*> Gen.choice
            [ pure ByLead
            , FromReport . SpanId <$> genIJsonNatural <*> Gen.enumBounded
            ]
        <*> Gen.list (Range.linear 0 3) genCited
  where
    genCited = Cited <$> genPath <*> genLines <*> genVerbatim
    genPath = Gen.mapMaybe parsePath (Gen.element ["a.hs", "src/Run/Fold.hs", "docs/é.md"])
    genLines = Gen.just $ do
        start <- Gen.integral (Range.linear 1 500)
        more <- Gen.integral (Range.linear 0 40)
        pure (join (lineSpan <$> lineFrom start <*> lineFrom (start + more)))

-- | A retier of one of these lines to any tier, or of any seq where there are none.
genRetierOf :: Map Natural Movable -> Gen NoteEvent
genRetierOf movables =
    Retiered
        <$> maybe genSeq Gen.element (nonEmpty (Map.keys movables))
        <*> (Ranked <$> Gen.enumBounded <*> Gen.enumBounded)

-- | A line's seq, 1 to 6.
genSeq :: Gen Natural
genSeq = Gen.integral (Range.linear 1 6)

genInstruction :: Gen Instruction
genInstruction = Instruction <$> Gen.enumBounded <*> genVerbatim <*> pure Nothing

genAt :: Gen StopgapAt
genAt = StopgapAt Nothing . stopgapKey <$> Gen.element ["deploy.window", "owner"]
