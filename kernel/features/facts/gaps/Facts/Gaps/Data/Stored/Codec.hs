-- | How the log writes a gap's events and reads them back.
module Facts.Gaps.Data.Stored.Codec (
    gapEventData,
    gapEventReaders,
) where

import Data.Aeson (Object, Value, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, list, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Facts.Gaps.Data.Stored.Event (GapEvent (..))
import Facts.Gaps.Data.Stored.Gap (
    Closure (..),
    Evidence (..),
    Gap (..),
    GapArea (..),
    GapMove (..),
    GapSource (..),
    gapAreaText,
    gapKindText,
    gapSourceText,
    gapTextText,
    parseGapText,
    severityText,
 )
import Numeric.Natural (Natural)
import Shared.Stored.Artifact (Uri, parseUri, uriText)
import Shared.Stored.Codec (ijsonNatural, oneLineAt)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (eventRefText, parseEventRef)
import Shared.Stored.StepArtifact (named, tag, tagged, unknownCase)
import Shared.Stored.Text (oneLineText)

gapEventData :: GapEvent -> Series
gapEventData = \case
    Gapped gap ->
        "source" .= gapSourceText gap.source
            <> "gap_kind" .= gapKindText gap.kind
            <> "severity" .= severityText gap.severity
            <> "area" .= gapAreaText gap.area
            <> "text" .= gapTextText gap.text
            <> "reporter" .= roleText gap.reporter
            <> pair "evidence" (list evidenceEncoding gap.evidence)
    -- The gap is its line's seq in this run, as a void names its line.
    GapMoved n move ->
        "gap" .= n <> case move of
            Propose pr -> "pr_url" .= uriText pr
            Close (Fixed pr) -> "pr_url" .= uriText pr
            Close (WontFix why) -> "reason" .= oneLineText why
    GapSourced n source -> "gap" .= n <> "source" .= gapSourceText source
    GapSame n root -> "gap" .= n <> "root" .= eventRefText root

gapEventReaders :: [(Text, Object -> Parser GapEvent)]
gapEventReaders =
    [ ("gap", fmap Gapped . gapOf)
    ,
        ( "gap_fix_proposed"
        , \obj -> GapMoved <$> gapSeq obj <*> (Propose <$> prUri obj)
        )
    ,
        ( "gap_fixed"
        , \obj ->
            GapMoved <$> gapSeq obj <*> (Close . Fixed <$> prUri obj)
        )
    ,
        ( "gap_wont_fix"
        , \obj ->
            GapMoved
                <$> gapSeq obj
                <*> (Close . WontFix <$> oneLineAt "reason" obj)
        )
    ,
        ( "gap_sourced"
        , \obj ->
            GapSourced
                <$> gapSeq obj
                <*> (obj .: "source" >>= gapSourceOf)
        )
    ,
        ( "gap_same"
        , \obj ->
            GapSame
                <$> gapSeq obj
                <*> (obj .: "root" >>= named "root, <run>:<seq>" parseEventRef)
        )
    ]

gapSeq :: Object -> Parser Natural
gapSeq obj = obj .: "gap" >>= ijsonNatural

prUri :: Object -> Parser Uri
prUri obj = obj .: "pr_url" >>= named "absolute URI" parseUri

{- | A gap's payload. Its keys are required and v1 changed in place, as
@refused@'s @code@ did: no store holds the older bare @text@. The one
exception is @source@, added later as an optional key: a gap logged
before it is 'Harness'.
-}
gapOf :: Object -> Parser Gap
gapOf obj =
    Gap
        <$> (obj .:? "source" >>= maybe (pure Harness) gapSourceOf)
        <*> (obj .: "gap_kind" >>= named "gap kind" (parseByName gapKindText))
        <*> (obj .: "severity" >>= named "severity" (parseByName severityText))
        <*> (GapArea <$> oneLineAt "area" obj)
        <*> (obj .: "text" >>= named "gap text, one line" parseGapText)
        <*> (AgentRole <$> obj .: "reporter")
        <*> (obj .: "evidence" >>= traverse evidenceOf)

gapSourceOf :: Text -> Parser GapSource
gapSourceOf = named "gap source" (parseByName gapSourceText)

-- | Evidence is the union by @kind@: a line of a run, @<run>:<seq>@, or a URL.
evidenceEncoding :: Evidence -> Encoding
evidenceEncoding =
    pairs . \case
        OfEvent ref -> tag "event" <> "event" .= eventRefText ref
        OfUrl uri -> tag "url" <> "url" .= uriText uri

evidenceOf :: Value -> Parser Evidence
evidenceOf = tagged "evidence" $ \obj -> \case
    "event" -> OfEvent <$> (obj .: "event" >>= named "event, <run>:<seq>" parseEventRef)
    "url" -> OfUrl <$> (obj .: "url" >>= named "absolute URI" parseUri)
    other -> unknownCase "evidence" other
