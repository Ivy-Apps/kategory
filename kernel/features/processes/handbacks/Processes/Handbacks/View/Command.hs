-- | The command that records a role's hand-back, its arguments and help. App runs what it reads.
module Processes.Handbacks.View.Command (
    HandedBack (..),
    Worked (..),
    handbackInfo,
    PipedIn (..),
) where

import Control.Applicative (optional, (<|>))
import Data.Text (Text)
import Engine.Graph.Stored.AgentRole (AgentRole (..), roleText)
import Facts.Review.Api (Slot (..), VerifierGroup, groupOf, roleOf, slotOf)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.Arguments (runId, sliceIdOf, textArgument, textOption, usage)
import Shared.Console (Failure)
import Shared.Stored.Id (RunId, SliceId)

{- | A hand-back from this role, of this child run when it names none, and of
the node its worker worked.
-}
data HandedBack = HandedBack AgentRole (Maybe RunId) (Maybe Worked)

-- | The plan's node a worker's hand-back ends: a slice worker's slice, a reviewer's reviewer, or a verifier's group.
data Worked
    = WorkedSlice SliceId
    | WorkedReviewer Slot
    | WorkedVerifier VerifierGroup
    deriving stock (Eq, Show)

-- | @state handback@, the role it takes read by this parser.
handbackInfo ::
    (Text -> Either Failure AgentRole) -> ParserInfo (Either Failure HandedBack)
handbackInfo knownRole =
    Optparse.info
        ( ( \role child worked ->
                knownRole role >>= \known ->
                    HandedBack known
                        <$> traverse runId child
                        <*> traverse ($ known) worked
          )
            <$> textArgument "<role>"
            <*> optional
                ( textOption
                    "child"
                    "<run>"
                    "the child run handing back, when the hand-back names none"
                )
            <*> optional
                ( (\raw _ -> WorkedSlice <$> sliceIdOf raw)
                    <$> textOption "slice" "<id>" "the slice its worker worked"
                    <|> flip reviewerWorked
                        <$> textOption
                            "reviewer"
                            "<id>"
                            "the reviewer a reviewer worked, when its hand-back hook missed it"
                    <|> (\raw _ -> WorkedVerifier <$> groupOf raw)
                        <$> textOption
                            "verifier"
                            "<group>"
                            "the group a verifier checked, when its hand-back hook missed it"
                )
        )
        (Optparse.progDesc "Record a role's hand-back, read from stdin")

-- | Only the role a reviewer runs as works it; a slice's job's role is checked as its hand-back records.
reviewerWorked :: AgentRole -> Text -> Either Failure Worked
reviewerWorked role raw =
    slotOf raw >>= \reviewer -> case roleOf reviewer.reviewer of
        worker
            | worker == role -> Right (WorkedReviewer reviewer)
            | otherwise ->
                Left
                    ( usage
                        ("--reviewer " <> raw)
                        ( "only the role a reviewer runs as ends it: state handback "
                            <> roleText worker
                            <> " --reviewer "
                            <> raw
                        )
                    )

-- | A worker's hand-back piped in by hand: what its command line names, and its message.
data PipedIn = PipedIn
    { role :: AgentRole
    , child :: Maybe RunId
    , worked :: Maybe Worked
    , message :: Text
    }
