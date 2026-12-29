-- | An issue chief closes on GitHub: read, closed, then its one public line posted.
module Processes.Chief.Workflows.CloseIssue (
    closeOnGitHub,
    postReason,
    issueAt,
) where

import Data.Text qualified as Text
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, throwError)
import Effectful.Exception (try)
import Processes.Chief.Logic.CloseIssue qualified as CloseIssue
import Processes.Chief.View.CloseIssue (commentBody, commentByHand)
import Processes.Chief.View.CloseIssue qualified as CloseIssue (
    parseCloseReply,
    parseIssue,
 )
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.FixLine (commented)
import Shared.Github.Rest (ApiPath (..), RestResponse (..), RestResult (..))
import Shared.Stored.HttpStatus (HttpStatus (..))
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.Words (tshow)

-- | The issue closed for its reason, a duplicate's target read first.
closeOnGitHub ::
    (Error Failure :> es, Gh :> es) =>
    CloseIssue.Closing -> CloseIssue.IssueId -> Eff es ()
closeOnGitHub closing issue = do
    reason <-
        traverse
            (fmap (.id) . issueAt . CloseIssue.IssueRef closing.issue.repo)
            closing.reason
    try (Gh.graphql (CloseIssue.closeMutation issue reason)) >>= \case
        Left (Gh.GhOutage why) ->
            throwError
                ( outage
                    ("it may be closed, no comment posted: " <> Text.strip why)
                    (commentByHand closing "only if it is closed: else run the close again")
                )
        Right reply -> case CloseIssue.parseCloseReply reply of
            CloseIssue.Closed -> pure ()
            CloseIssue.NotClosed why ->
                throwError
                    (outage ("not closed: " <> why) "run it again once GitHub allows it")
  where
    outage why = Failure Outage (CloseIssue.issueRefText closing.issue) why . pure

-- | The one public line of a closed issue, posted.
postReason ::
    (Error Failure :> es, Gh :> es) => CloseIssue.Closing -> Eff es ()
postReason closing =
    Gh.restPost
        ( ApiPath
            ( "repos/"
                <> Artifact.repoText closing.issue.repo
                <> "/issues/"
                <> tshow closing.issue.number
                <> "/comments"
            )
        )
        (commentBody closing.why)
        >>= \case
            Responded response
                | response.status.statusCode == 201 -> pure ()
                | otherwise ->
                    throwError
                        ( unposted
                            ("closed, comment not posted: HTTP " <> tshow response.status.statusCode)
                            "posts it"
                        )
            RestTimeout -> throwError (unheard "no reply in time")
            RestFailed why -> throwError (unheard (Text.strip why))
  where
    -- No reply is no proof that nothing was posted, and the line must never stand there twice.
    unheard why =
        unposted
            ("closed, comment perhaps not posted: " <> why)
            "only if the issue does not show it yet"
    unposted why =
        Failure Outage (CloseIssue.issueRefText closing.issue) why
            . pure
            . commentByHand closing

-- | The issue GitHub has at this reference, else why it can be neither closed nor a duplicate's target.
issueAt ::
    (Error Failure :> es, Gh :> es) =>
    CloseIssue.IssueRef -> Eff es CloseIssue.Issue
issueAt ref =
    try (Gh.graphql (CloseIssue.issueQuery ref)) >>= \case
        Left (Gh.GhOutage why) -> throwError (unread why)
        Right reply -> either (throwError . unusable) pure (CloseIssue.parseIssue ref reply)
  where
    shown = CloseIssue.issueRefText ref
    refused why fix = Failure BadInput shown why (pure fix)
    unread why =
        Failure
            Outage
            shown
            ("not read, nothing closed: " <> Text.strip why)
            (pure "run it again once gh reads GitHub")
    unusable = \case
        CloseIssue.NoSuchRepo ->
            refused
                "GitHub shows this account no repository of that name, or it was renamed"
                "ask the user for the repository's name now"
        CloseIssue.NoSuchNumber -> refused "it does not exist" anIssue
        CloseIssue.IsPullRequest -> refused "it is a pull request, not an issue" anIssue
        CloseIssue.MovedTo home ->
            refused
                ("it moved to " <> Artifact.repoText home)
                "ask the user whether to close it there"
        CloseIssue.Unread why -> unread why
    anIssue =
        ("gh issue list --repo " <> Artifact.repoText ref.repo)
            `commented` "pick an issue's number"
