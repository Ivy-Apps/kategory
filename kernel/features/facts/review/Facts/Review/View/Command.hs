{- | The commands on shards, concerns, causes and reviewers, and the locked
reviewers a review spawns: their arguments and their help. App runs them.
-}
module Facts.Review.View.Command (
    shardInfo,
    concernInfo,
    causeInfo,
    reviewerInfo,
    ReviewersAsk (..),
    reviewersInfo,
    slotOf,
    groupOf,
) where

import Control.Applicative (many, optional, (<|>))
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Review.Data.Stored.Cause (Owner (..), laneSlot, parseCauseId)
import Facts.Review.Data.Stored.Event (ReviewEvent (..))
import Facts.Review.Data.Stored.Finding (ConcernId, parseConcernId)
import Facts.Review.Data.Stored.ReviewerMove (ReviewerMove (ReviewerSent))
import Facts.Review.Data.Stored.Shard (Shard (Shard), ShardScope (..))
import Facts.Review.Data.Stored.Slot (parseSlot)
import Facts.Review.Data.Stored.Slot qualified as Reviewer (Slot)
import Facts.Review.Data.Stored.Tier (Tiered, tierChoices)
import Facts.Review.Data.Stored.Verification (VerifierGroup)
import Facts.Review.Logic.Log (shardPath)
import Facts.Review.Logic.Seed (
    GroupCount (..),
    TierRefusal (..),
    factSwitches,
    skippingTests,
    tieredBy,
 )
import Facts.Review.Logic.Verifiers (parseGroup)
import Numeric.Natural (Natural)
import Options.Applicative (ParserInfo)
import Options.Applicative qualified as Optparse
import Options.Applicative.NonEmpty (some1)
import Shared.Arguments (
    fuelOf,
    parsedOr,
    sub,
    textArgument,
    textOption,
    titleOf,
    usage,
 )
import Shared.Console (Failure)
import Shared.Stored.FilePath (Path)
import Shared.Stored.Fuel (Fuel, choices, fuelName)
import Shared.Stored.Id (ShardId, newShardId)
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)
import Text.Read (readMaybe)

shardInfo :: ParserInfo (Either Failure ReviewEvent)
shardInfo =
    Optparse.info
        (Optparse.hsubparser (shardAdd <> shardDrop <> shardDefer))
        (Optparse.progDesc "Add or drop a shard of the review's plan, at review_plan")

shardAdd :: Optparse.Mod Optparse.CommandFields (Either Failure ReviewEvent)
shardAdd =
    sub
        "add"
        "Add a shard at review_plan"
        $ ( \raw title why assigned context ports scope' ->
                ShardPlanned
                    <$> ( Shard
                            <$> shardIdOf raw
                            <*> titleOf title
                            <*> whyOf why
                            <*> traverse shardPathOf assigned
                            <*> traverse shardPathOf context
                            <*> traverse shardPathOf ports
                            <*> pure scope'
                        )
          )
            <$> textArgument "<id>"
            <*> textOption "title" "<title>" "what the shard is, in a few words"
            <*> textOption "why" "<why>" "why its files belong together"
            <*> some1
                ( textOption
                    "assign"
                    "<path>"
                    "a file or directory its reviewers review, one per flag; repeatable"
                )
            <*> many
                ( textOption
                    "context"
                    "<path>"
                    "a file or directory its reviewers read for context, one per flag; repeatable"
                )
            <*> many
                ( textOption
                    "port"
                    "<path>"
                    "a file or directory, in the checkout or deleted by the diff, whose code the shard moves or rewrites; repeatable"
                )
            <*> Optparse.flag
                Whole
                TestsOnly
                ( Optparse.long "tests"
                    <> Optparse.help
                        ( "its files are tests alone: the "
                            <> Text.unpack skippingTests
                            <> " lanes skip it"
                        )
                )

shardDrop :: Optparse.Mod Optparse.CommandFields (Either Failure ReviewEvent)
shardDrop =
    sub "drop" "Drop a shard at review_plan" $
        fmap ShardDropped . shardIdOf
            <$> textArgument "<id>"

shardDefer :: Optparse.Mod Optparse.CommandFields (Either Failure ReviewEvent)
shardDefer =
    sub
        "defer"
        "Leave the diff's files under a path out of the plan at review_plan, for a reason: they still count as unread"
        $ ( \raw why ->
                FileDeferred <$> shardPathOf raw <*> whyOf why
          )
            <$> textArgument "<path>"
            <*> textOption "why" "<why>" "why no reviewer needs to read them"

shardIdOf :: Text -> Either Failure ShardId
shardIdOf raw = first (usage raw) (newShardId raw)

shardPathOf :: Text -> Either Failure Path
shardPathOf raw =
    parsedOr
        ("path " <> raw)
        "a path is relative to the repository's root, with no empty, . or .. segment and no space, colon, backtick or <"
        (shardPath raw)

concernInfo :: ParserInfo (Either Failure ConcernId)
concernInfo =
    Optparse.info
        (Optparse.hsubparser concernRaise)
        (Optparse.progDesc "Raise findings from a reviewer's concern, at triage")

concernRaise :: Optparse.Mod Optparse.CommandFields (Either Failure ConcernId)
concernRaise =
    sub
        "raise"
        "Raise the findings on stdin, as a reviewer's ## Findings holds them, from an open concern: that settles it"
        $ ( \raw ->
                parsedOr
                    ("concern " <> raw)
                    "a concern id is <round>.<reviewer>.c<n>, as the triage lists it"
                    (parseConcernId raw)
          )
            <$> textArgument "<concern-id>"

causeInfo :: ParserInfo (Either Failure ReviewEvent)
causeInfo =
    Optparse.info
        causeOwned
        ( Optparse.progDesc
            "Give a skeptic's cause, C<n>, the lane's reviewer that answers for it, or settle it for a reason"
        )

causeOwned :: Optparse.Parser (Either Failure ReviewEvent)
causeOwned =
    ( \raw owner ->
        CauseOwned
            <$> parsedOr
                ("cause " <> raw)
                "a cause's id is C<n>, as state next lists it at review_plan"
                (parseCauseId raw)
            <*> owner
    )
        <$> textArgument "<id>"
        <*> ( ( \raw ->
                    OwnedBy
                        <$> parsedOr
                            ("--owner " <> raw)
                            "an owner is a lane's reviewer, then @<shard> on a planned shard, as state show lists it: never a group's G<n>"
                            (laneSlot =<< parseSlot raw)
              )
                <$> textOption
                    "owner"
                    "<lane>[@<shard>]"
                    "the lane's reviewer that files the cause as a finding, or says in its coverage why not"
                <|> fmap Settled . whyOf
                    <$> ( Optparse.flag'
                            ()
                            (Optparse.long "settled" <> Optparse.help "no lane answers for it")
                            *> textOption "why" "<why>" "why no reviewer needs to"
                        )
            )

whyOf :: Text -> Either Failure NonBlank
whyOf raw =
    parsedOr ("why " <> raw) "a why is one line, not blank" (parseNonBlank raw)

reviewerInfo :: ParserInfo (Either Failure ReviewEvent)
reviewerInfo =
    Optparse.info
        (Optparse.hsubparser (reviewerDrop <> reviewerSpawned))
        ( Optparse.progDesc
            "Drop a requirement group's reviewer, or record a reviewer's spawn"
        )

reviewerDrop :: Optparse.Mod Optparse.CommandFields (Either Failure ReviewEvent)
reviewerDrop =
    sub "drop" "Drop a group's reviewer, G<n>: its id is never used again" $
        fmap ReviewerDropped . slotOf
            <$> textArgument "<id>"

reviewerSpawned ::
    Optparse.Mod Optparse.CommandFields (Either Failure ReviewEvent)
reviewerSpawned =
    sub
        "spawned"
        "A worker was sent to the reviewer: when the spawn hook missed it"
        $ fmap
            (`ReviewerMoved` ReviewerSent)
            . slotOf
            <$> textArgument "<id>"

slotOf :: Text -> Either Failure Reviewer.Slot
slotOf raw =
    parsedOr
        ("reviewer " <> raw)
        "a reviewer's id is a lane's name or G<n>, then @<shard> on a planned shard, as state show lists it"
        (parseSlot raw)

groupOf :: Text -> Either Failure VerifierGroup
groupOf raw =
    parsedOr
        ("verifier " <> raw)
        "a verifier's group is its number, as its brief's Verifier: line names it"
        (parseGroup raw)

-- | The locked reviewers of a review at this Fuel, on a diff of this tier, facts and requirement groups.
data ReviewersAsk = ReviewersAsk Fuel Tiered GroupCount

reviewersInfo :: ParserInfo (Either Failure ReviewersAsk)
reviewersInfo =
    Optparse.info
        ( ( \fuel tier on groups ->
                ReviewersAsk
                    <$> fuelOf fuel
                    <*> tieredNamed (`elem` on) tier
                    <*> maybe (Right (GroupCount 0)) (fmap GroupCount . groupsOf) groups
          )
            <$> textOption "fuel" (choices fuelName) "the review's Fuel"
            <*> textOption "tier" tierChoices "the diff's tier, as review_plan.done takes it"
            <*> (concat <$> traverse factSwitch factSwitches)
            <*> optional
                ( textOption
                    "groups"
                    "<number>"
                    "how many requirement groups it draws (default 0)"
                )
        )
        ( Optparse.progDesc
            "Print the locked reviewers a review spawns, by Fuel, tier and facts"
        )

-- | A tier and its facts as @state reviewers@ takes them, refused as @review_plan.done@ refuses them.
tieredNamed :: (Text -> Bool) -> Text -> Either Failure Tiered
tieredNamed on raw = case tieredBy on raw of
    Right tiered -> Right tiered
    Left (NoTier _) -> Left (usage ("no tier " <> raw) ("one of " <> tierChoices))
    Left SweepOffDocs ->
        Left
            ( usage
                ("--sweep-hit on a " <> raw <> " diff")
                "only a docs-only diff is swept: drop --sweep-hit"
            )

factSwitch :: Text -> Optparse.Parser [Text]
factSwitch name = (\on -> [name | on]) <$> Optparse.switch (Optparse.long (Text.unpack name))

groupsOf :: Text -> Either Failure Natural
groupsOf raw =
    parsedOr ("--groups " <> raw) "a count, from 0" (readMaybe (Text.unpack raw))
