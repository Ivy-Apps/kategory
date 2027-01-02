-- | The commands that log notes and artifacts and change their tier: their arguments and help. App runs what it reads.
module Facts.Notes.View.Command (
    NewNote (..),
    noteInfo,
    retierInfo,
    RegisterAt (..),
    Location (..),
    artifactInfo,
    locatedArtifact,
) where

import Control.Applicative (many, optional, (<|>))
import Data.ByteString (ByteString)
import Data.Foldable (asum)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Notes.Data.Stored.Event (NoteEvent (..))
import Facts.Notes.Data.Stored.Retier (RankedBy (..), Retier (..))
import Numeric.Natural (Natural)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Shared.Arguments (
    labelsOption,
    named,
    rerunWith,
    sentence,
    seqOf,
    textArgument,
    textOption,
    usage,
 )
import Shared.Artifact (Snapshot (..), register)
import Shared.Console (Exit (..), Failure (..), refused)
import Shared.FixLine (commented)
import Shared.Stored.Artifact (
    AbsPath,
    Artifact (..),
    FileKind,
    Uri,
    UrlKind,
    fileKindText,
    parseUri,
    uriRule,
    urlKindText,
 )
import Shared.Stored.Fuel (choices, parseByName)
import Shared.Stored.Id (SpanId (..), parseEventRef, storedLoad)
import Shared.Stored.RunLabel (RunLabel)
import Shared.Stored.StepArtifact (quotedWord)
import Shared.Stored.Tier (Tier, tierChoice, tierMeaning, tierText)

-- | A note under its topic, then its text, labels and tier.
data NewNote = NewNote Text Text (Set RunLabel) Tier

-- | @state note@, for this argv: a missing @--tier@'s fixes repeat it ('tierOf').
noteInfo :: [Text] -> ParserInfo (Either Failure NewNote)
noteInfo argv =
    Optparse.info
        ( (\topic labels tier text -> NewNote topic text <$> labels <*> tierOf argv tier)
            <$> textOption "topic" "<topic>" "what the note is about"
            <*> labelsOption
            <*> tierOption
            <*> sentence "<text>"
        )
        ( Optparse.progDesc "Note context for a fresh agent, under a topic"
            <> Optparse.forwardOptions
        )

retierInfo :: [Text] -> ParserInfo (Either Failure NoteEvent)
retierInfo argv =
    Optparse.info
        ( ( \n tier ->
                Retiered <$> seqOf n <*> (flip Ranked BySorting <$> tierOf argv tier)
          )
            <$> textArgument "<seq>"
            <*> tierOption
        )
        ( Optparse.progDesc
            "Move a note, an artifact or an instruction, by its seq, to another tier"
        )

-- | An artifact registered: derived from the artifact of this seq, and made by the agent of this span, if any, under these labels, at this tier.
data RegisterAt
    = RegisterAt
        (Location FilePath)
        (Maybe Natural)
        (Maybe SpanId)
        (Set RunLabel)
        Tier

{- | Where an artifact is, with a kind that fits it: a URL, or a file at a
path, as typed until the shell reads it.
-}
data Location path = AtUrl UrlKind Uri | AtPath FileKind path
    deriving stock (Eq, Show, Functor, Foldable, Traversable)

artifactInfo :: [Text] -> ParserInfo (Either Failure RegisterAt)
artifactInfo argv =
    Optparse.info
        (artifactShowGone <|> artifactRegister argv)
        (Optparse.progDesc "Register a file or URL")

-- | The old @state artifact show@: 'Optparse.subparser', as 'Optparse.hsubparser' would answer its @--help@.
artifactShowGone :: Optparse.Parser (Either Failure a)
artifactShowGone =
    Optparse.subparser
        ( Optparse.internal
            <> Optparse.command
                "show"
                ( Optparse.info
                    (Left . shownElsewhere <$> many (textArgument "<run:seq>"))
                    Optparse.forwardOptions
                )
        )
  where
    shownElsewhere given =
        refused
            "artifact show"
            "state show prints any line or file"
            (showing (asum (map parseEventRef given)))
    showing = maybe "state show <run:seq>" storedLoad

artifactRegister :: [Text] -> Optparse.Parser (Either Failure RegisterAt)
artifactRegister argv =
    ( \raw kind from by labels tier ->
        RegisterAt
            <$> locationOf raw kind
            <*> traverse seqOf from
            <*> traverse (fmap SpanId . seqOf) by
            <*> labels
            <*> tierOf argv tier
    )
        <$> textArgument "<path|url>"
        <*> textOption
            "kind"
            "<kind>"
            ( Text.unpack
                ( "a file's kind, "
                    <> choices fileKindText
                    <> ", or a URL's, "
                    <> choices urlKindText
                )
            )
        <*> optional
            (textOption "from" "<seq>" "the seq of the artifact of this run it derives from")
        <*> optional
            ( textOption
                "span"
                "<seq>"
                "the seq of the span_started of the agent that made it"
            )
        <*> labelsOption
        <*> tierOption

{- | An artifact's location and kind, as typed: text that is an absolute URI
is a URL, any other a path. A kind that does not fit the location is
refused, before anything is read or written.
-}
locationOf :: Text -> Text -> Either Failure (Location FilePath)
locationOf raw kind = case (parseUri raw, parseByName fileKindText kind, parseByName urlKindText kind) of
    (Just uri, _, Just urlKind) -> Right (AtUrl urlKind uri)
    (Just _, Just _, Nothing) ->
        Left
            ( Failure
                BadInput
                ("--kind " <> kind)
                ("a URL's kind is " <> choices urlKindText)
                ( pure
                    ( "state artifact "
                        <> quotedWord raw
                        <> " --kind <kind> "
                        <> tierChoice
                        <> ", or "
                        <> quotedWord ("./" <> raw)
                        <> " for a file"
                    )
                )
            )
    (Nothing, Just fileKind, _) -> Right (AtPath fileKind (Text.unpack raw))
    (Nothing, Nothing, Just _) ->
        Left
            ( Failure
                BadInput
                raw
                ("a " <> kind <> " is a URL: " <> uriRule)
                (pure ("state artifact <url> --kind " <> kind <> " " <> tierChoice))
            )
    (_, Nothing, Nothing) ->
        Left
            ( usage
                ("no artifact kind " <> kind)
                ( "a file's kind is "
                    <> choices fileKindText
                    <> ", a URL's "
                    <> choices urlKindText
                )
            )

{- | @--tier@, optional to the grammar: a missing one is 'tierOf''s
failure with a fix per tier, where optparse's would name none.
-}
tierOption :: Optparse.Parser (Maybe Text)
tierOption =
    optional
        ( textOption
            "tier"
            (choices tierText)
            "how much it matters to a fresh agent resuming the run"
        )

{- | The tier typed, else a failure whose fixes are this argv again with
each tier, most important first: the agent picks, no tier is chosen for it.
-}
tierOf :: [Text] -> Maybe Text -> Either Failure Tier
tierOf argv = \case
    Just raw -> named "tier" (parseByName tierText) raw
    Nothing ->
        Left
            ( Failure
                BadInput
                "--tier"
                ("a note or artifact names its tier: " <> choices tierText)
                (fmap fix (minBound :| [succ minBound ..]))
            )
  where
    fix tier = rerunWith ["--tier", tierText tier] argv `commented` tierMeaning tier

-- | The artifact at a location, a file's named by the bytes read.
locatedArtifact :: Location (AbsPath, ByteString) -> Artifact
locatedArtifact = \case
    AtUrl kind uri -> Url kind uri
    AtPath kind (path, bytes) -> File (register kind path bytes).file
