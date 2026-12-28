{- | What chief is told of its own answer on proof: the line it rests on, or why
it is no answer. A refused one is the user's to give.
-}
module Processes.Chief.Workflows.ProvenAnswer (
    evidenceLine,
    refused,
    noRepo,
    worktreeGone,
    otherRepo,
    notFetched,
) where

import App.Command (Exit (..), Failure (..), relayForm)
import App.Show (proofSourceText, quoted)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Questions.Data.Stored.Decider (Proof (..))
import Facts.Questions.Data.Stored.Question (kindName, replyWords)
import Facts.Review.Logic.Verification (quoteText)
import Processes.Chief.Logic.ProvenAnswer (
    Claim (..),
    ClaimedSource (..),
    NotOpen (..),
    Refusal (..),
 )
import Run.Commands (commented)
import Shared.Stored.Artifact (AbsPath)
import Shared.Stored.Artifact qualified as Artifact (pathText)
import Shared.Stored.FilePath (pathText)
import Shared.Stored.Id (runIdText)
import Shared.Stored.QId (QId, qidText)
import Shared.Stored.Reply (Reply)
import Shared.Stored.StepArtifact (Repo, repoText)

{- | The whole line the quote stands on, and where, so chief sees what it
quoted. One recorded before keeps only its quote.
-}
evidenceLine :: Proof -> Maybe Text -> Text
evidenceLine proof line =
    "  on proof: "
        <> quoted (fromMaybe (quoteText proof.quote) line)
        <> ", "
        <> proofSourceText proof
        <> "\n"

-- | Why the proof does not answer the question, given the answer its run holds.
refused :: QId -> Maybe Reply -> Claim -> Refusal -> Failure
refused qid held claim = \case
    NotLaunchedByChief -> why "its run was not started by an agent chief launched"
    LaunchUnread ->
        why
            "this kernel cannot read a run of its agent's session, so it cannot tell that chief launched it"
    BelowUnread runs ->
        why
            ( "this kernel cannot read "
                <> Text.intercalate ", " (map runIdText (NonEmpty.toList runs))
                <> " below its run, which may hold it as another kind"
            )
    NotWaiting InTriage ->
        notForUser "its agent has yet to rule on it or forward it to the user"
    AgentsOwn ->
        notForUser "its own agent answers a question of its kind, and never sends it up"
    NotWaiting Parked -> why "it is parked: no answer yet, on purpose"
    NotWaiting Closed ->
        why
            ( "it waits for no answer"
                <> foldMap ((": its run holds " <>) . quoted . replyWords) held
            )
    UsersKind run kind ->
        why
            ( "run "
                <> runIdText run
                <> " holds it as "
                <> kindName kind
                <> ", a kind only the user answers"
            )
    NoOpinion ->
        why
            "no second-opinion agent has handed back on it, from a prompt with its full qid and its text word for word"
    NotAgreed line -> why ("a second opinion does not agree, its line 1: " <> quoted line)
    QuoteNotFound ->
        why
            ( "no line holds the quote "
                <> quoted (quoteText claim.quote)
                <> case claim.from of
                    UsersOwnLine -> " among the user's own words in chief's run"
                    FileOnMain path -> " in " <> pathText path <> " on origin's main"
            )
  where
    why = no qid
    -- The user's words are refused on it too, so asking them is no fix.
    notForUser reason =
        Failure
            BadInput
            ("question " <> qidText qid)
            reason
            (pure ("chief open" `commented` "the questions the user may answer"))

noRepo :: QId -> Failure
noRepo qid = no qid "its run names no repo, so no file can prove it"

worktreeGone :: QId -> AbsPath -> Failure
worktreeGone qid top = no qid ("its run's worktree is gone: " <> Artifact.pathText top)

otherRepo :: QId -> AbsPath -> Repo -> Failure
otherRepo qid top repo =
    no
        qid
        ( "the origin of "
            <> Artifact.pathText top
            <> " is not its run's repo, "
            <> repoText repo
        )

-- | An outage: the same command may pass once git reaches origin.
notFetched :: QId -> Text -> Failure
notFetched qid why =
    Failure
        Outage
        ("question " <> qidText qid)
        ("origin's main could not be read: " <> why)
        (pure "run the same state answer again once git reaches origin")

no :: QId -> Text -> Failure
no qid why =
    Failure
        BadInput
        ("question " <> qidText qid)
        why
        ( pure
            (relayForm (qidText qid) `commented` "ask the user, then relay their answer")
        )
