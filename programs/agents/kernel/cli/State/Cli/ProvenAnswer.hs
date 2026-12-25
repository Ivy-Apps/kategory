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

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import State.Artifact (AbsPath, Sha256, sha256Text)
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
import State.Run.ChiefEvent (PlanFile (..))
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
    NotWaiting InTriage -> why "its agent has yet to rule on it or forward it to the user"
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
    NoPermission ->
        why
            ( "no line of a permission of the user's in force holds the quote "
                <> quoted (quoteText claim.quote)
            )
    FileForPlan ->
        why
            "a plan's confirm takes no --file, only a line of a permission of the user's"
    PlanNotRead NotRegistered -> why "its run registered no plan"
    PlanNotRead (Unreadable path) ->
        why ("its plan file cannot be read: " <> Artifact.pathText path)
    PlanNotAsRead given plan -> planNotAsRead qid given plan
    NoPlanConfirm ->
        Failure
            BadInput
            ("question " <> qidText qid)
            "it confirms no plan, so --plan-sha256 does not fit it"
            (pure "run the same command without --plan-sha256")
  where
    why = no qid

{- | The plan may hold what neither chief nor the second opinion saw, so both
read it again before the new digest counts.
-}
planNotAsRead :: QId -> Maybe Sha256 -> PlanFile -> Failure
planNotAsRead qid given plan =
    Failure
        BadInput
        ("question " <> qidText qid)
        ( maybe
            "it confirms a plan, and no --plan-sha256 says which text of it you read"
            ( \old ->
                "its plan is not the one you read: its sha256 is no longer " <> sha256Text old
            )
            given
        )
        ( ("read the plan again: " <> Artifact.pathText plan.path)
            :| [ "get a new second opinion on it"
               , "run the same command with --plan-sha256 " <> sha256Text plan.sha256
               ]
        )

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
