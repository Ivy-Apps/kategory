{- | What chief is told of its own answer on proof: the line it rests on, or why
it is no answer. A refused one is the user's to give.
-}
module State.Cli.ProvenAnswer (
    evidenceLine,
    refused,
    noRepo,
    worktreeGone,
    otherRepo,
    notFetched,
) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Artifact (AbsPath)
import State.Artifact qualified as Artifact (pathText)
import State.Cli.Command (Exit (..), Failure (..), relayForm)
import State.Cli.View (proofSourceText, quoted)
import State.Protocol.ProvenAnswer (
    Claim (..),
    ClaimedSource (..),
    NotOpen (..),
    PlanUnread (..),
    Refusal (..),
 )
import State.Protocol.Record (commented)
import State.Review.Finding (pathText)
import State.Review.Verification (quoteText)
import State.Run.Ask (QId, Reply, kindName, qidText, replyWords)
import State.Run.Event (Proof (..), Repo, runIdText)
import State.Step.Artifact (repoText)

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
refused qid held claim =
    no qid . \case
        NotLaunchedByChief -> "its run was not started by an agent chief launched"
        LaunchUnread ->
            "this kernel cannot read a run of its agent's session, so it cannot tell that chief launched it"
        BelowUnread runs ->
            "this kernel cannot read "
                <> Text.intercalate ", " (map runIdText (NonEmpty.toList runs))
                <> " below its run, which may hold it as another kind"
        NotWaiting InTriage -> "its agent has yet to rule on it or forward it to the user"
        NotWaiting Parked -> "it is parked: no answer yet, on purpose"
        NotWaiting Closed ->
            "it waits for no answer"
                <> foldMap ((": its run holds " <>) . quoted . replyWords) held
        UsersKind run kind ->
            "run "
                <> runIdText run
                <> " holds it as "
                <> kindName kind
                <> ", a kind only the user answers"
        NoOpinion ->
            "no second-opinion agent has handed back on it, from a prompt with its full qid and its text word for word"
        NotAgreed line -> "a second opinion does not agree, its line 1: " <> quoted line
        QuoteNotFound ->
            "no line holds the quote "
                <> quoted (quoteText claim.quote)
                <> case claim.from of
                    UsersOwnLine -> " among the user's own words in chief's run"
                    FileOnMain path -> " in " <> pathText path <> " on origin's main"
        NoPermission ->
            "no line of a permission of the user's in force holds the quote "
                <> quoted (quoteText claim.quote)
        FileForPlan ->
            "a plan's confirm takes no --file, only a line of a permission of the user's"
        PlanNotRead NotRegistered -> "its run registered no plan"
        PlanNotRead (Unreadable path) -> "its plan file cannot be read: " <> Artifact.pathText path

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
