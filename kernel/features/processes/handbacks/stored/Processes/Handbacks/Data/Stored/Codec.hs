-- | The JSON of a refused hand-back's reason.
module Processes.Handbacks.Data.Stored.Codec (
    handbackRefusalData,
    handbackRefusalOf,
) where

import Data.Aeson (Object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, Series)
import Processes.Handbacks.Data.Stored.Refusal (
    RefusalCase (..),
    refusalCase,
    refusalCaseText,
 )
import Processes.Handbacks.Data.Stored.Refusal qualified as HandbackRefusal
import Shared.Stored.Codec (headShaIn, runIdOf)
import Shared.Stored.Field qualified as Field
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (runIdText)
import Shared.Stored.StepArtifact (named)

{- | Why a hand-back was refused: its stable code as OpenTelemetry's
@error.type@, and the case's own fields.
-}
handbackRefusalData :: HandbackRefusal.Refusal -> Series
handbackRefusalData refusal =
    "error_type" .= refusalCaseText (refusalCase refusal) <> case refusal of
        HandbackRefusal.NoToken -> mempty
        HandbackRefusal.NoArea name -> "name" .= name
        HandbackRefusal.NoSimplified head' ->
            foldMap (("head_sha" .=) . Field.encode Field.sha) head'
        HandbackRefusal.NotAwaitable awaited ofRun ->
            "awaited" .= awaited <> foldMap (("run" .=) . runIdText) ofRun
        HandbackRefusal.Why why -> "detail" .= why

handbackRefusalOf :: Object -> Parser HandbackRefusal.Refusal
handbackRefusalOf obj =
    obj .: "error_type" >>= named "handback refusal" (parseByName refusalCaseText) >>= \case
        NoTokenCase -> pure HandbackRefusal.NoToken
        NoAreaCase -> HandbackRefusal.NoArea <$> obj .: "name"
        NoSimplifiedCase ->
            HandbackRefusal.NoSimplified
                <$> headShaIn obj
        NotAwaitableCase ->
            HandbackRefusal.NotAwaitable
                <$> obj .: "awaited"
                <*> (obj .:? "run" >>= traverse runIdOf)
        WhyCase -> HandbackRefusal.Why <$> obj .: "detail"
