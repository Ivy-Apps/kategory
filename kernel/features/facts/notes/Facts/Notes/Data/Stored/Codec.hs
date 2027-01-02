-- | How the log writes the notes' events and reads them back.
module Facts.Notes.Data.Stored.Codec (
    noteEventData,
    noteEventReaders,
) where

import Control.Monad (when)
import Data.Aeson (Object, Value, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, list, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Fact (
    Cited (..),
    Fact (..),
    Origin (..),
    firstLine,
    lastLine,
    lineSpan,
    pieceText,
 )
import Facts.Notes.Data.Stored.Instruction (
    About (..),
    Instruction (..),
    InstructionKind (RuleInstruction),
    instructionKindText,
 )
import Facts.Notes.Data.Stored.Message (Message (..), MessageId (..))
import Facts.Notes.Data.Stored.Retier (RankedBy (..), Retier (..))
import Facts.Notes.Data.Stored.Stopgap (
    StopgapAt (..),
    parseStopgapKey,
    stopgapKeyText,
 )
import Shared.Stored.Artifact (
    Artifact (..),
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
import Shared.Stored.Codec (
    bothOrNeither,
    childTaskRefOf,
    ijsonNatural,
    ijsonOf,
    ijsonValue,
    labelsData,
    labelsOf,
    named,
    nonBlankAt,
    pathNamed,
    pathOf,
    qidData,
    qidOf,
    replyData,
    replyOf,
    spanIdOf,
    tag,
    tagged,
    taskRefData,
    tierData,
    tierNamed,
    tierOf,
    unknownCase,
    verbatimAt,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.FilePath (lineFrom, lineNumber, pathText)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (SpanId (..))
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (parseVerbatim, verbatimText)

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
    Retiered n retier -> "target" .= n <> retierData retier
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
    UserMessage message -> messageData message
    FactLogged fact -> factData fact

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
                <*> retierOf obj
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
    , ("user_message", fmap UserMessage . messageOf)
    , ("fact", fmap FactLogged . factOf)
    ]

{- | A tier, with a @text@ when it fixes the line and @rest@ when the last
resort ranked it, or a @merged_into@ alone. A merged line has the tier of the
one it stands under, so it names none.
-}
retierData :: Retier -> Series
retierData = \case
    Ranked tier by ->
        tierData tier <> case by of
            BySorting -> mempty
            ByRest -> "rest" .= True
    Fixed tier text -> tierData tier <> "text" .= verbatimText text
    MergedUnder under -> "merged_into" .= under

-- | Any other mix of the keys is refused: it has no one reading.
retierOf :: Object -> Parser Retier
retierOf obj = do
    tier <- obj .:? "tier" >>= traverse tierNamed
    text <- obj .:? "text" >>= traverse (named "verbatim words" parseVerbatim)
    under <- obj .:? "merged_into" >>= traverse ijsonNatural
    rest <- obj .:? "rest"
    case (tier, text, under, rest) of
        (Just to, Nothing, Nothing, Nothing) -> pure (Ranked to BySorting)
        (Just to, Nothing, Nothing, Just True) -> pure (Ranked to ByRest)
        (Just to, Just fixed, Nothing, Nothing) -> pure (Fixed to fixed)
        (Nothing, Nothing, Just n, Nothing) -> pure (MergedUnder n)
        _ ->
            fail
                "a retiered line holds a tier, with a text or rest: true or neither, or merged_into alone"

messageData :: Message -> Series
messageData message =
    "message_id" .= Artifact.nonBlankText messageId
        <> "text" .= verbatimText message.text
        <> "sent" .= Field.encode Field.time message.sent
  where
    MessageId messageId = message.id

messageOf :: Object -> Parser Message
messageOf obj =
    Message . MessageId
        <$> nonBlankAt "message_id" obj
        <*> verbatimAt "text" obj
        <*> (obj .: "sent" >>= named "time" (Field.decode Field.time))

-- | A report's fact names its span and piece, the lead's own neither.
factData :: Fact -> Series
factData fact =
    "text" .= verbatimText fact.text
        <> foldMap (("source" .=) . Artifact.nonBlankText) fact.source
        <> originData fact.origin
        <> case fact.cited of
            [] -> mempty
            places -> pair "cited" (list (pairs . citedData) places)
  where
    originData = \case
        ByLead -> mempty
        FromReport by piece -> "span" .= by.spanSeq <> "piece" .= pieceText piece

factOf :: Object -> Parser Fact
factOf obj =
    Fact
        <$> verbatimAt "text" obj
        <*> (obj .:? "source" >>= traverse (named "source" Artifact.parseNonBlank))
        <*> originOf
        <*> (obj .:? "cited" >>= maybe (pure []) (traverse citedOf))
  where
    originOf = do
        by <- obj .:? "span" >>= traverse spanIdOf
        piece <- obj .:? "piece" >>= traverse (named "piece" (parseByName pieceText))
        maybe ByLead (uncurry FromReport) <$> bothOrNeither "span" "piece" (by, piece)

citedData :: Cited -> Series
citedData place =
    "path" .= pathText place.path
        <> "start_line" .= lineNumber (firstLine place.lines)
        <> "end_line" .= lineNumber (lastLine place.lines)
        <> "text" .= verbatimText place.text

citedOf :: Value -> Parser Cited
citedOf = withObject "cited" $ \obj ->
    Cited
        <$> (obj .: "path" >>= pathNamed)
        <*> ( (lineSpan <$> lineAt "start_line" obj <*> lineAt "end_line" obj)
                >>= maybe (fail "end_line comes before start_line") pure
            )
        <*> verbatimAt "text" obj
  where
    lineAt key obj =
        obj .: key
            >>= ijsonNatural
            >>= maybe (fail "a line counts from 1") pure . lineFrom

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
    Url kind uri ->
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
                    Url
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
