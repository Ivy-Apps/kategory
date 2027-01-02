-- | The JSON of chief's events.
module Processes.Chief.Data.Stored.Codec (
    chiefEventData,
    chiefEventReaders,
) where

import Data.Aeson (Object, (.:), (.:?), (.=))
import Data.Aeson.Encoding (Encoding, list, pair, pairs)
import Data.Aeson.Types (Parser, Series)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Processes.Chief.Data.Stored.Event qualified as Chief
import Shared.Stored.Artifact (absPathText, sha256Text)
import Shared.Stored.Codec (
    bothOrNeither,
    ijsonNatural,
    itemIdNamed,
    named,
    oneLineAt,
    planFileAt,
    qidData,
    qidOf,
    replyData,
    replyOf,
    runIdOf,
    sessionAt,
    tag,
    tagged,
    unknownCase,
    verbatimAt,
 )
import Shared.Stored.Field qualified as Field
import Shared.Stored.Fuel (parseByName)
import Shared.Stored.Id (eventRefText, parseEventRef, runIdText)
import Shared.Stored.ItemId (itemIdText)
import Shared.Stored.PlanFile (PlanFile (..))
import Shared.Stored.StepArtifact (Url (..), urlText)
import Shared.Stored.Text (oneLineText, verbatimText)

-- | A line of chief's inbox ('Processes.Chief.Data.Stored.Event').
chiefEventData :: Chief.ChiefEvent -> Series
chiefEventData = \case
    Chief.ItemsShown items -> pair "items" (list shownData (toList items))
    Chief.Acted act -> actData act

chiefEventReaders :: [(Text, Object -> Parser Chief.ChiefEvent)]
chiefEventReaders =
    [ ("items_shown", fmap Chief.ItemsShown . shownAt)
    , ("chief_acted", fmap Chief.Acted . actOf)
    ]

-- | An act: its name under @act@, its items under @items@, a deed's own data beside them.
actData :: Chief.Act -> Series
actData act =
    "act" .= Chief.actCaseText (Chief.actCase act)
        <> "items"
            .= map (\(Chief.ItemKey key) -> Field.encode Field.digest key) (Chief.actItems act)
        <> case act of
            Chief.Marked _ _ -> mempty
            Chief.Did deed _ -> deedData deed

deedData :: Chief.Deed -> Series
deedData = \case
    Chief.Answered given ->
        qidData given.qid
            <> "question" .= oneLineText given.question
            <> replyData given.reply
            <> "line" .= eventRefText given.line
            <> pair "by" (answerByEncoding given.by)
    Chief.Told to text -> receiverData to <> "text" .= verbatimText text
    Chief.Merged url sha facts ->
        "pr_url" .= urlText url
            <> "sha" .= Field.encode Field.sha sha
            <> mergeFactsData facts
    Chief.Archived run session -> runSessionData run session
    Chief.Revived run session -> runSessionData run session
    Chief.IssueClosed url -> "issue_url" .= urlText url
  where
    runSessionData run session =
        "run" .= runIdText run <> "session_id" .= Field.encode Field.session session
    receiverData = \case
        Chief.LeadOf run address -> "run" .= runIdText run <> "address" .= address.addressText
        Chief.SentTo to -> "to" .= to.recipientText
    answerByEncoding =
        pairs . \case
            Chief.UsersWords -> tag "user"
            Chief.ChiefsProof -> tag "proof"
            Chief.PlanPermission plan ->
                tag "plan_permission"
                    <> "path" .= absPathText plan.path
                    <> "sha256" .= sha256Text plan.sha256

actOf :: Object -> Parser Chief.Act
actOf obj =
    obj .: "act" >>= named "act" (parseByName Chief.actCaseText) >>= \case
        Chief.SeenCase -> marked Chief.Seen
        Chief.TakenCase -> marked Chief.Taken
        Chief.RoundStartedCase -> marked Chief.RoundStarted
        Chief.AnsweredCase -> did (Chief.Answered <$> answerGiven)
        Chief.ToldCase -> did (Chief.Told <$> receiver <*> verbatimAt "text" obj)
        Chief.MergedCase ->
            did
                ( Chief.Merged
                    <$> url "pr_url"
                    <*> (obj .: "sha" >>= named "sha" (Field.decode Field.sha))
                    <*> mergeFactsOf obj
                )
        Chief.ArchivedCase -> did (Chief.Archived <$> run <*> session)
        Chief.RevivedCase -> did (Chief.Revived <$> run <*> session)
        Chief.IssueClosedCase -> did (Chief.IssueClosed <$> url "issue_url")
  where
    marked mark = Chief.Marked mark <$> (obj .: "items" >>= traverse itemKeyOf)
    did deed = Chief.Did <$> deed <*> (obj .: "items" >>= traverse itemKeyOf)
    run = obj .: "run" >>= runIdOf
    session = sessionAt obj
    url key = Url <$> obj .: key
    receiver =
        obj .:? "to"
            >>= maybe
                (Chief.LeadOf <$> run <*> (Chief.Address <$> obj .: "address"))
                (pure . Chief.SentTo . Chief.Recipient)
    answerGiven =
        Chief.AnswerGiven
            <$> qidOf obj
            <*> oneLineAt "question" obj
            <*> replyOf obj
            <*> (obj .: "line" >>= named "line, <run>:<seq>" parseEventRef)
            <*> (obj .: "by" >>= answerBy)
    answerBy = tagged "answer's giver" $ \by -> \case
        "user" -> pure Chief.UsersWords
        "proof" -> pure Chief.ChiefsProof
        "plan_permission" -> Chief.PlanPermission <$> planFileAt "path" "sha256" by
        other -> unknownCase "answer's giver" other

{- | What a merge recorded: @approved_sha@ and @mode@ both, or neither for a
line that recorded nothing. New optional keys, so no version bump (ADR 0023).
One nobody approved has its whole record under @github_decided@: a @state@ that
does not know that key reads a merge that recorded nothing, never an approval.
-}
mergeFactsData :: Chief.MergeFacts -> Series
mergeFactsData = \case
    Chief.NotRecorded -> mempty
    Chief.Recorded record -> case record.authority of
        Chief.ApprovedAt approved ->
            "approved_sha" .= Field.encode Field.sha approved <> restData record
        Chief.GitHubDecided -> pair "github_decided" (pairs (restData record))
  where
    restData record =
        pair "mode" (pairs (modeData record.mode)) <> mergedAsData record.mergedAs
    modeData = \case
        Chief.WithUser -> tag "with_user"
        Chief.Autonomous line -> tag "autonomous" <> "seq" .= line
    mergedAsData = \case
        Chief.OutsideRoadmap -> mempty
        Chief.AsItem item -> "roadmap_item" .= itemIdText item

-- | A @roadmap_item@ with no record beside it is refused, else the item would be lost.
mergeFactsOf :: Object -> Parser Chief.MergeFacts
mergeFactsOf obj = do
    item <- itemOf obj
    approval <-
        (,) <$> obj .:? "approved_sha" <*> obj .:? "mode"
            >>= bothOrNeither "approved_sha" "mode"
    unapproved <- obj .:? "github_decided"
    case (approval, unapproved, item) of
        (Just (approved, mode), Nothing, _) -> do
            authority <-
                Chief.ApprovedAt <$> named "approved sha" (Field.decode Field.sha) approved
            Chief.Recorded . Chief.MergeRecord authority (mergedAs item) <$> modeOf mode
        (Nothing, Just record, Nothing) ->
            fmap Chief.Recorded $
                Chief.MergeRecord Chief.GitHubDecided . mergedAs
                    <$> itemOf record
                    <*> (record .: "mode" >>= modeOf)
        (Nothing, Nothing, Nothing) -> pure Chief.NotRecorded
        (Nothing, Nothing, Just _) -> fail "roadmap_item with no approved_sha and mode"
        (Just _, Just _, _) -> fail "both approved_sha and github_decided"
        (Nothing, Just _, Just _) -> fail "roadmap_item beside github_decided, not in it"
  where
    itemOf from = from .:? "roadmap_item" >>= traverse itemIdNamed
    mergedAs = maybe Chief.OutsideRoadmap Chief.AsItem
    modeOf = tagged "merge mode" $ \mode -> \case
        "with_user" -> pure Chief.WithUser
        "autonomous" -> Chief.Autonomous <$> (mode .: "seq" >>= ijsonNatural)
        other -> unknownCase "merge mode" other

itemKeyOf :: Text -> Parser Chief.ItemKey
itemKeyOf = fmap Chief.ItemKey . named "item key" (Field.decode Field.digest)

shownData :: Chief.Shown -> Encoding
shownData (Chief.Shown (Chief.ItemKey key) about run pr) =
    pairs $
        "key" .= Field.encode Field.digest key
            <> "about" .= about
            <> foldMap (("run" .=) . Field.encode Field.runId) run
            <> foldMap (("pr_url" .=) . urlText) pr

shownAt :: Object -> Parser (NonEmpty Chief.Shown)
shownAt obj = obj .: "items" >>= traverse shown
  where
    shown item =
        Chief.Shown
            <$> (item .: "key" >>= itemKeyOf)
            <*> item .: "about"
            <*> (item .:? "run" >>= traverse (named "run id" (Field.decode Field.runId)))
            <*> (fmap Url <$> item .:? "pr_url")
