-- | Notes a run may keep, and events that often name what they hold.
module Facts.Notes.Testlib.NotesGen (
    genNotes,
    genNoteEvent,
    genSeq,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Facts.Notes.Data.Derived.State (Notes (..), Stopgap (..))
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    Instruction (..),
    InstructionKind (AutonomousInstruction),
 )
import Facts.Notes.Data.Stored.Stopgap (StopgapAt (..))
import Facts.Notes.Testlib.StopgapGen (stopgapKey)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Shared.Testlib.JsonGen (genIJson)
import Shared.Testlib.PathGen (genArtifact)
import Shared.Testlib.TextGen (genNonBlank, genVerbatim)

{- | Each line's seq is one of 'genSeq', each stopgap's place one of two.
At most one instruction is the autonomous mode's, as in a log.
-}
genNotes :: Gen Notes
genNotes =
    Notes
        <$> few genSeq Gen.enumBounded
        <*> (oneMode <$> few genSeq genInstruction)
        <*> few genAt (Stopgap <$> genSeq <*> genIJson <*> genNonBlank)
  where
    oneMode instructions =
        let (modes, others) = Map.partition isMode instructions
         in others <> Map.take 1 modes
    isMode instruction = instruction.kind == AutonomousInstruction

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
        , Retiered <$> genSeq <*> Gen.enumBounded
        , Instructed <$> genInstruction <*> Gen.maybe genSeq
        , StopgapSet <$> genAt <*> genIJson <*> genNonBlank
        , StopgapUnset <$> genAt <*> genNonBlank
        ]

-- | A line's seq, 1 to 6.
genSeq :: Gen Natural
genSeq = Gen.integral (Range.linear 1 6)

genInstruction :: Gen Instruction
genInstruction = Instruction <$> Gen.enumBounded <*> genVerbatim <*> pure Nothing

genAt :: Gen StopgapAt
genAt = StopgapAt Nothing . stopgapKey <$> Gen.element ["deploy.window", "owner"]
