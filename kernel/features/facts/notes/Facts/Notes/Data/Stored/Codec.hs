-- | How the log writes the notes' events and reads them back.
module Facts.Notes.Data.Stored.Codec (
    noteEventData,
    noteEventReaders,
) where

import Control.Monad (when)
import Data.Aeson (Object, Value, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (RuleInstruction),
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Stopgap (
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyText,
 )
import Shared.Stored.Artifact (
    Artifact (File),
    FileArtifact (..),
    FileRef (..),
    Size (..),
    absPathText,
    fileKindText,
    parseSha256,
    parseUri,
    sha256Text,
    uriText,
    urlKindText,
 )
import Shared.Stored.Artifact qualified as Registry (Artifact (Url))
import Shared.Stored.Codec (
    childTaskRefOf,
    ijsonNatural,
    labelsData,
    labelsOf,
    nonBlankAt,
    pathOf,
    qidData,
    qidOf,
    replyData,
    replyOf,
    spanIdOf,
    taskRefData,
    tierData,
    tierNamed,
    tierOf,
    verbatimAt,
 )
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.IJson (ijsonOf, ijsonValue)
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.StepArtifact (named, tag, tagged, unknownCase)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (verbatimText)

noteEventData :: NoteEvent -> Series
noteEventData = \case
    ArtifactLogged artifact from by labels tier ->
        artifactData artifact
            <> foldMap ("derived_from" .=) from
            <> foldMap (("span" .=) . (.spanSeq)) by
            <> labelsData labels
            <> tierData tier
    Noted topic text labels tier ->
        "topic" .= topic <> "text" .= text <> labelsData labels <> tierData tier
    -- The target is its line's seq in this run, as a void names its line.
    Retiered n tier -> "target" .= n <> tierData tier
    Instructed instruction replaces ->
        "instruction_kind" .= instructionKindText instruction.kind
            <> "text" .= verbatimText instruction.text
            <> foldMap (pair "about" . aboutEncoding) instruction.about
            <> foldMap ("replaces" .=) replaces
    StopgapSet at value reason ->
        stopgapAtData at
            <> "value" .= ijsonValue value
            <> "reason" .= Artifact.nonBlankText reason
    StopgapUnset at reason -> stopgapAtData at <> "reason" .= Artifact.nonBlankText reason

noteEventReaders :: [(Text, Object -> Parser NoteEvent)]
noteEventReaders =
    [
        ( "artifact"
        , \obj ->
            ArtifactLogged
                <$> artifactOf obj
                <*> (obj .:? "derived_from" >>= traverse ijsonNatural)
                <*> (obj .:? "span" >>= traverse spanIdOf)
                <*> labelsOf obj
                <*> tierOf obj
        )
    ,
        ( "note"
        , \obj ->
            Noted
                <$> obj .: "topic"
                <*> obj .: "text"
                <*> labelsOf obj
                <*> tierOf obj
        )
    ,
        ( "retiered"
        , \obj ->
            Retiered
                <$> (obj .: "target" >>= ijsonNatural)
                <*> (obj .: "tier" >>= tierNamed)
        )
    ,
        ( "instructed"
        , \obj ->
            Instructed
                <$> instructionOf obj
                <*> (obj .:? "replaces" >>= traverse ijsonNatural)
        )
    ,
        ( "stopgap_set"
        , \obj ->
            StopgapSet
                <$> stopgapAtOf obj
                <*> (obj .: "value" >>= either (fail . show) pure . ijsonOf)
                <*> nonBlankAt "reason" obj
        )
    ,
        ( "stopgap_unset"
        , \obj ->
            StopgapUnset
                <$> stopgapAtOf obj
                <*> nonBlankAt "reason" obj
        )
    ]

-- | A stopgap's key, and its task when it is a task's, as a child's task is written.
stopgapAtData :: StopgapAt -> Series
stopgapAtData at = "key" .= stopgapKeyText at.key <> foldMap taskRefData at.scope

stopgapAtOf :: Object -> Parser StopgapAt
stopgapAtOf obj =
    flip StopgapAt
        <$> (obj .: "key" >>= named "stopgap key" parseStopgapKey)
        <*> childTaskRefOf obj

{- | An artifact's kind and its @location@, the union by @kind@: a file's
path and digest (the OCI descriptor's), or a URL. The kind is read as one
of its location's, so a kind that fits none is refused.
-}
artifactData :: Artifact -> Series
artifactData = \case
    File file ->
        "artifact_kind" .= fileKindText file.kind
            <> pair
                "location"
                ( pairs
                    ( tag "file"
                        <> "path" .= absPathText file.ref.path
                        <> "sha256" .= sha256Text file.ref.sha256
                        <> "size_bytes" .= file.ref.size.bytes
                    )
                )
    Registry.Url kind uri ->
        "artifact_kind" .= urlKindText kind
            <> pair "location" (pairs (tag "url" <> "url" .= uriText uri))

artifactOf :: Object -> Parser Artifact
artifactOf obj = do
    kind <- obj .: "artifact_kind"
    obj .: "location"
        >>= tagged
            "location"
            ( \location -> \case
                "file" ->
                    fmap File $
                        FileArtifact
                            <$> named "file artifact kind" (parseByName fileKindText) kind
                            <*> ( FileRef
                                    <$> (location .: "path" >>= pathOf)
                                    <*> (location .: "sha256" >>= named "sha256" parseSha256)
                                    <*> (Size <$> (location .: "size_bytes" >>= ijsonNatural))
                                )
                "url" ->
                    Registry.Url
                        <$> named "url artifact kind" (parseByName urlKindText) kind
                        <*> (location .: "url" >>= named "absolute URI" parseUri)
                other -> unknownCase "location" other
            )

instructionOf :: Object -> Parser Instruction
instructionOf obj = do
    kind <-
        obj .: "instruction_kind"
            >>= named "instruction kind" (parseByName instructionKindText)
    text <- verbatimAt "text" obj
    about <- obj .:? "about" >>= traverse aboutOf
    when (isJust about && kind /= RuleInstruction) $
        fail
            (Text.unpack (instructionKindText kind) <> ": only a rule is about a question")
    pure (Instruction kind text about)

{- | The question an instruction is about, with the reply it gives, spelled
as an @answered@ line spells both. An older kernel ignores the key: its fold
keeps the instruction like any other.
-}
aboutEncoding :: About -> Encoding
aboutEncoding about = pairs (qidData about.question <> replyData about.reply)

aboutOf :: Value -> Parser About
aboutOf = withObject "about" $ \obj -> About <$> qidOf obj <*> replyOf obj
