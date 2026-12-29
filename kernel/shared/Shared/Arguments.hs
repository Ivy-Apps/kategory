{- | The parts every command's grammar is built from: subcommands, options and
arguments, and the parsers of the values more than one feature takes.
-}
module Shared.Arguments (
    -- * Subcommands
    sub,
    freeText,
    paragraph,

    -- * Options and arguments
    textOption,
    textArgument,
    sentence,
    tierOption,
    labelsOption,

    -- * Values
    tierOf,
    rerunWith,
    runId,
    sliceIdOf,
    seqOf,
    repoOf,
    requirementIdOf,
    titleOf,
    fuelOf,
    flowNamed,
    absoluteWorktree,
    oneLine,
    named,
    parsedOr,
    usage,
) where

import Control.Applicative (many, optional, some)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Options.Applicative qualified as Optparse
import Options.Applicative.Help.Pretty (Doc, fillSep, hang, pretty)
import Shared.Console (Exit (..), Failure (..))
import Shared.FixLine (commented)
import Shared.Stored.Artifact (AbsPath, absPath)
import Shared.Stored.FlowName (FlowName, flowText)
import Shared.Stored.Fuel (Fuel, choices, parseByName, parseFuel)
import Shared.Stored.Id (RunId, SliceId, newSliceId, parseRunId)
import Shared.Stored.RequirementId (RequirementId, parseRequirementId)
import Shared.Stored.RunLabel (RunLabel, parseRunLabel)
import Shared.Stored.StepArtifact (NonBlank, Repo, parseNonBlank, parseRepo)
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Text (OneLine, parseOneLine)
import Shared.Stored.Tier (Tier, tierMeaning, tierText)
import Text.Read (readMaybe)

-- | A subcommand: its name, what it does and its arguments.
sub ::
    String -> String -> Optparse.Parser a -> Optparse.Mod Optparse.CommandFields a
sub name about parser = Optparse.command name (Optparse.info parser (Optparse.progDesc about))

-- | A 'sub' whose last words are free text, which may start with a dash: an option it does not take is a word.
freeText ::
    String -> String -> Optparse.Parser a -> Optparse.Mod Optparse.CommandFields a
freeText name about parser =
    Optparse.command
        name
        (Optparse.info parser (Optparse.progDesc about <> Optparse.forwardOptions))

-- | A help footer's line, wrapped: a bullet's lines after its first hang under its text.
paragraph :: Text -> Doc
paragraph line =
    hang
        (if "- " `Text.isPrefixOf` line then 2 else 0)
        (fillSep (map pretty (Text.words line)))

textOption :: String -> Text -> String -> Optparse.Parser Text
textOption name value about =
    Optparse.strOption
        ( Optparse.long name
            <> Optparse.metavar (Text.unpack value)
            <> Optparse.help about
        )

textArgument :: Text -> Optparse.Parser Text
textArgument value = Optparse.strArgument (Optparse.metavar (Text.unpack value))

-- | One or more words, joined: a shell user need not quote a sentence.
sentence :: Text -> Optparse.Parser Text
sentence value = Text.unwords <$> some (textArgument value)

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

-- | Each @--label@ given, none to many: a repeat is one label.
labelsOption :: Optparse.Parser (Either Failure (Set RunLabel))
labelsOption =
    fmap Set.fromList . traverse labelOf
        <$> many
            ( textOption
                "label"
                "<l>"
                "a label to select it by later, as state sql reads the labels table; repeatable"
            )
  where
    labelOf raw =
        parsedOr
            ("--label " <> raw)
            "a label is 1 to 63 ASCII letters, digits, -, _ or ., a letter or digit at each end"
            (parseRunLabel raw)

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

{- | This argv again as one shell line, these words added right after its
subcommand word: past a @--@ they would be text.
-}
rerunWith :: [Text] -> [Text] -> Text
rerunWith added argv =
    "state " <> Text.unwords (map Artifact.shellWord (subcommand <> added <> rest))
  where
    (subcommand, rest) = splitAt 1 argv

runId :: Text -> Either Failure RunId
runId = named "run id" parseRunId

sliceIdOf :: Text -> Either Failure SliceId
sliceIdOf raw = first (usage raw) (newSliceId raw)

-- | A line's seq, as @recorded <seq>@ and the log print it.
seqOf :: Text -> Either Failure Natural
seqOf raw =
    parsedOr
        ("seq " <> raw)
        "a seq is a line's number in the log, from 1"
        (readMaybe (Text.unpack raw))

repoOf :: Text -> Either Failure Repo
repoOf raw =
    parsedOr
        ("--repo " <> raw)
        "a repo is <owner>/<name>, as gh names it"
        (parseRepo raw)

requirementIdOf :: Text -> Either Failure RequirementId
requirementIdOf raw =
    parsedOr
        ("requirement " <> raw)
        "a requirement's id is R<number>, as state requirements prints it"
        (parseRequirementId raw)

titleOf :: Text -> Either Failure NonBlank
titleOf raw =
    parsedOr ("title " <> raw) "a title is one line, not blank" (parseNonBlank raw)

fuelOf :: Text -> Either Failure Fuel
fuelOf = named "fuel" parseFuel

flowNamed :: Text -> Either Failure FlowName
flowNamed = named "flow" (parseByName flowText)

-- | A worktree's path, its refusal opening with the argument as this command names it.
absoluteWorktree :: Text -> Text -> Either Failure AbsPath
absoluteWorktree argument raw =
    parsedOr
        (argument <> " " <> raw)
        "a worktree is an absolute path, such as /work/p3-parser"
        (absPath (Text.unpack raw))

oneLine :: Text -> Either Failure OneLine
oneLine raw =
    parsedOr
        "a line break"
        "answers, reasons and questions are one line each"
        (parseOneLine raw)

named :: Text -> (Text -> Maybe a) -> Text -> Either Failure a
named what parse raw =
    parsedOr
        ("no " <> what <> " " <> raw)
        ("see the " <> what <> "s state help lists")
        (parse raw)

-- | A parse's value, else the usage failure: what is wrong, and why.
parsedOr :: Text -> Text -> Maybe a -> Either Failure a
parsedOr what why = maybe (Left (usage what why)) Right

-- | The usage failure, with @state help@ as the fix.
usage :: Text -> Text -> Failure
usage what why = Failure BadInput what why (pure "state help")
