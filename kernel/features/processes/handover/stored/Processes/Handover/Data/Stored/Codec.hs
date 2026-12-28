-- | The JSON of a handover, of a self-resume's steps and of the pages handed out.
module Processes.Handover.Data.Stored.Codec (
    handoverData,
    handoverReaders,
    selfResumeData,
    selfResumeReaders,
    handoutData,
    handoutReaders,
    tokensAt,
) where

import Data.Aeson (Object, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, Series)
import Data.Text (Text)
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Codec (handoverReasonText)
import Processes.Handover.Data.Stored.Handout (Handout (..), handoutType)
import Processes.Handover.Data.Stored.Handover (Handover (..))
import Processes.Handover.Data.Stored.SelfResume (
    Launch (..),
    SelfResume (..),
    Successor (..),
    Tokens (..),
    relayRefusalText,
    spawnRefusalText,
 )
import Shared.Stored.Codec (ijsonNatural, nonBlankAt, verbatimAt)
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.StepArtifact (named)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (parseVerbatim, verbatimText)

handoverData :: Handover -> Series
handoverData handover =
    "reason" .= handoverReasonText handover.reason
        <> "summary" .= verbatimText handover.summary
        <> "next_steps" .= fmap verbatimText handover.next

handoverReaders :: [(Text, Object -> Parser Handover)]
handoverReaders =
    [
        ( "handover"
        , \obj ->
            Handover
                <$> (obj .: "reason" >>= named "handover reason" (parseByName handoverReasonText))
                <*> verbatimAt "summary" obj
                <*> (obj .: "next_steps" >>= traverse (named "verbatim words" parseVerbatim))
        )
    ]

-- | A self-resume step's payload ('Processes.Handover.Data.Stored.SelfResume').
selfResumeData :: SelfResume -> Series
selfResumeData = \case
    HardStopCrossed tokens -> "tokens" .= tokens.tokenCount
    DrainStarted tokens -> "tokens" .= tokens.tokenCount
    SpawnRefused role why ->
        foldMap (\(AgentRole spawned) -> "role" .= spawned) role
            <> "reason" .= spawnRefusalText why
    DrainFinished -> mempty
    SuccessorLaunched launch ->
        "session_name" .= Artifact.nonBlankText launch.successor.name
            <> "tmux_session" .= Artifact.nonBlankText launch.successor.tmux
            <> "platform" .= Artifact.nonBlankText launch.successor.platform
            <> "restart" .= launch.restart
    RelayRefused why -> "reason" .= relayRefusalText why
    PredecessorEnded -> mempty
    Revived -> mempty

selfResumeReaders :: [(Text, Object -> Parser SelfResume)]
selfResumeReaders =
    [ ("hard_stop_crossed", fmap HardStopCrossed . tokensAt)
    , ("drain_started", fmap DrainStarted . tokensAt)
    ,
        ( "spawn_refused"
        , \obj ->
            SpawnRefused . fmap AgentRole
                <$> obj .:? "role"
                <*> (obj .: "reason" >>= named "spawn refusal" (parseByName spawnRefusalText))
        )
    , ("drain_finished", \_ -> pure DrainFinished)
    ,
        ( "successor_launched"
        , \obj ->
            SuccessorLaunched
                <$> ( Launch
                        <$> ( Successor
                                <$> nonBlankAt "session_name" obj
                                <*> nonBlankAt "tmux_session" obj
                                <*> nonBlankAt "platform" obj
                            )
                        <*> (obj .: "restart" >>= ijsonNatural)
                    )
        )
    ,
        ( "relay_refused"
        , \obj ->
            RelayRefused
                <$> (obj .: "reason" >>= named "relay refusal" (parseByName relayRefusalText))
        )
    , ("predecessor_ended", \_ -> pure PredecessorEnded)
    , ("revived", \_ -> pure Revived)
    ]

-- | A handout's payload is empty: its type says it all.
handoutData :: Handout -> Series
handoutData = \case
    TakenOver -> mempty
    PageOut -> mempty
    PageRefused -> mempty
    LastPageOut -> mempty

handoutReaders :: [(Text, Object -> Parser Handout)]
handoutReaders = [(handoutType handout, \_ -> pure handout) | handout <- [minBound ..]]

tokensAt :: Object -> Parser Tokens
tokensAt obj = Tokens <$> (obj .: "tokens" >>= ijsonNatural)
