-- | What the next step reads: the run's PR, flow and changed lines, and the sources a review gathers.
module App.Shell.Gather (
    runPrRef,
    readFacts,
    sliceCounts,
    gatheredHere,
    stillAtGather,
    AtGather (..),
    gatherAt,
    gatherSources,
) where

import App.Effects.Log qualified as Log
import App.Next (Facts (..), PullRequest (..), prRef, pullRequestOf)
import App.Shell.Commit (Loaded (..))
import App.Shell.Here (relayLauncher)
import App.Shell.OnRun (Ran (..), onLog, onRun)
import App.Shell.Program (Shell)
import App.Shell.Replay (parentLog, parentRun, replayedRun, runHere, startedAs)
import Control.Exception (Exception, IOException)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Bifunctor qualified as Bifunctor
import Data.Either (fromRight, partitionEithers)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Exception (Handler (..), catches, throwIO, try)
import Engine.Graph.Flow (ScopePath)
import Engine.Graph.Graph (Node (..), Place (..))
import Engine.Graph.Step (stepName)
import Engine.Plan.Work qualified as Work
import Engine.Run.Stored.Child (Child (..))
import Engine.Run.Stored.Event (Start (..))
import Engine.Run.Stored.Principal (Principal (..))
import Facts.Review.Api (ReviewEvent (..))
import Facts.Review.Api qualified as Adr
import Facts.Review.Api qualified as Gather
import Facts.Review.Api qualified as ReviewLog
import Facts.Review.Api qualified as ReviewRun
import Facts.Review.Effects.Ctx (Ctx)
import Facts.Review.Effects.Ctx qualified as Ctx
import Numeric.Natural (Natural)
import Run.Event (Event (..))
import Run.Fold qualified as Fold
import Run.Revisions qualified as Revisions
import Run.Stall (lastActivity)
import Run.State (RunState (..))
import Run.State qualified as State
import Shared.Console (Exit (..), Failure (..))
import Shared.Effects.Git (Git)
import Shared.Effects.Git qualified as Git
import Shared.Effects.Github (Gh)
import Shared.Effects.Github qualified as Gh
import Shared.Github.PrView (PrRef (BranchPr))
import Shared.Stored.FilePath (Path)
import Shared.Stored.GitTree qualified as Adr (
    Listed (blob, path),
    Spec (Children),
 )
import Shared.Stored.Id (RunId, SliceId)
import Shared.Stored.LineCounts (LineCounts (..), changed)
import Shared.Stored.StepArtifact (
    Branch (..),
    DraftPr (..),
    PrAddress (..),
    ReviewTarget (..),
    RunFlow (..),
    Sha,
    Shape (..),
    prAddress,
    shaText,
    urlText,
 )
import Shared.Stored.StepArtifact qualified as Artifact
import Shared.Stored.StepArtifact qualified as Event (Branch (..))
import Shared.Stored.Words (tshow)

-- | The PR the worktree's run reads ('prRefHere').
runPrRef :: (Shell es) => Eff es PrRef
runPrRef = prRefHere <$> runFlowHere

{- | The PR a run reads, by its start ('prRef'): a round or a review of a PR
reads it by URL. No run, or a log that does not replay, reads the branch's
PR, as before rounds.
-}
prRefHere :: Maybe (RunFlow, Shape) -> PrRef
prRefHere = maybe BranchPr (uncurry prRef)

-- | The worktree's run's flow and shape: 'Nothing' with no run, or a log that does not replay.
runFlowHere :: (Shell es) => Eff es (Maybe (RunFlow, Shape))
runFlowHere =
    onRun (\_ run -> ([], Right (run.state.start.flow, State.shape run.state)))
        <&> \case
            Ran (Right here) -> Just here
            Ran (Left _) -> Nothing
            NoRun -> Nothing

{- | The run's PR on GitHub and the lines it changes, each 'Nothing' when
it cannot be read, with a line saying why, and its running children's logs.
-}
readFacts :: (Shell es) => Eff es (Facts, [Text])
readFacts = do
    here <- runFlowHere
    reply <- Gh.prView (prRefHere here)
    (ended, lastLogged) <- partitionEithers <$> childLogs
    launcher <- relayLauncher
    let facts lines' pr = Facts lines' pr ended lastLogged launcher
    case pullRequestOf reply of
        Left why -> pure (facts Nothing Nothing, ["PR sync skipped - " <> why])
        Right Nothing -> pure (facts Nothing Nothing, [])
        Right (Just pr) ->
            changedLines (changedSince (fst <$> here) pr) <&> \case
                Right counted -> (facts (Just counted) (Just pr), [])
                Left why -> (facts Nothing (Just pr), [unknownLines why])

-- | The lines HEAD changes since there, or why git counts none.
changedLines :: (Git :> es) => Git.Since -> Eff es (Either Text Natural)
changedLines since = runExceptT $ do
    head' <- ExceptT (maybe (Left "HEAD has no commit") Right <$> Git.headSha)
    changed . (.lines) <$> ExceptT (Git.diffCounts since head')

{- | What the slice's workers changed, read from git before its merge is
logged: from its first worker's base to its last one's head
('Revisions.revisionsIn'), as the merge commit may hold other slices' work too.
Read here, as every worktree shares the repo's commits and the slice's may be
gone. None with no run here or no revisions logged; a git failure warns.
-}
sliceCounts :: (Shell es) => SliceId -> Eff es (Maybe LineCounts, Text)
sliceCounts slice = do
    stored <- traverse (`Log.readUntil` Nothing) =<< runHere
    let logged = either (const Nothing) Just =<< stored
    case Revisions.revisionsIn slice . (.events) =<< logged of
        Nothing -> pure (Nothing, "")
        Just (base, head') ->
            Git.diffCounts (Git.BaseCommit base) head' <&> \case
                Right counted -> (Just counted, "")
                Left why -> (Nothing, unknownLines why <> "\n")

-- | Why a diff's lines were not counted, as a command prints it.
unknownLines :: Text -> Text
unknownLines why = "changed lines unknown - " <> why

{- | What a run's changed lines count from. A review of a PR counts from
the PR's base commit, as GitHub's PR diff does: its base branch may be
gone, as a stacked PR's is once the PR under it merges. Any other run
counts from its base branch on origin.
-}
changedSince :: Maybe RunFlow -> PullRequest -> Git.Since
changedSince flow pr = case flow of
    Just (Reviews _ (ReviewsPr _)) -> Git.BaseCommit pr.baseOid
    Just (Reviews _ (ReviewsFrom _)) -> onOrigin
    Just (Leads _) -> onOrigin
    Nothing -> onOrigin
  where
    onOrigin = Git.OriginBranch pr.draft.base

{- | The write @state next@ logs at a review's @gather@, read before the
lock, as GitHub may take its whole timeout: none when the run here stands
elsewhere, or there is no run here, which the locked read tells. What a
review started by a run inherits is by that run's log ('Fold.gatherWrite'):
a parent log that does not read refuses, and nothing is written. Beside
the write, the lines the gather tells ('gatherSources').
-}
gatheredHere :: (Shell es) => Eff es (Either Failure ([Event], [Text]))
gatheredHere = maybe (pure (Right mempty)) gathered =<< reviewHere
  where
    gathered (principal, at) = runExceptT $ do
        parent <- ExceptT (parentLog (parentRun principal))
        Bifunctor.first (Fold.gatherWrite at.scope parent)
            <$> ExceptT (gatherSources at)

-- | Who started the review run here that stands at its @gather@, and where it stands.
reviewHere :: (Shell es) => Eff es (Maybe (Principal, AtGather))
reviewHere =
    runHere >>= \case
        Nothing -> pure Nothing
        Just run ->
            startedAs run >>= \case
                Just Start {flow = Reviews _ _, principal} ->
                    -- The locked read tells a log that does not replay.
                    either (const Nothing) (fmap (principal,) . gatherAt) <$> replayedRun run
                Just Start {flow = Leads _} -> pure Nothing
                Nothing -> pure Nothing

{- | The gather's write as the lock finds the run: none once another
@state next@ took it past @gather@, which logged it then.
-}
stillAtGather :: RunState -> [Event] -> [Event]
stillAtGather state gathered = maybe [] (const gathered) (gatherAt state)

-- | A review run standing at its @gather@: the target it reviews, and the scopes the step sits in.
data AtGather = AtGather {target :: ReviewTarget, scope :: ScopePath}

gatherAt :: RunState -> Maybe AtGather
gatherAt state = case state.start.flow of
    Leads _ -> Nothing
    Reviews _ target -> case state.at of
        At place
            | place.name == stepName ReviewRun.GatherSources ->
                Just (AtGather target place.scope)
            | otherwise -> Nothing
        Out -> Nothing
        Exit -> Nothing

{- | Every source a review's gather reads itself, then the earlier findings
of its PR: the events @state next@ logs at @gather@, in one write
('Fold.gatherWrite' adds the rest). A PR's sources come from GitHub, its
base and head fetched first when the repo lacks them; a diff with no PR
has none of a PR's, and asks GitHub nothing. A read that fails is an outage, and nothing
is logged. The one exception is an optional source GitHub refuses to show
while the rest of its reply reads, its linked issues or its similar PRs:
that source is an empty body with a note saying it was not readable.
Beside the events, the lines it tells: why the diff's lines are not counted,
when git could not count them.
-}
gatherSources ::
    (Gh :> es, Git :> es, Ctx :> es) =>
    AtGather -> Eff es (Either Failure ([Event], [Text]))
gatherSources at =
    (Right <$> gathering at.target)
        `catches` [ Handler (\(Gh.GhOutage why) -> failed why)
                  , Handler (\(Ctx.CtxFailed why) -> failed why)
                  , Handler (\(GatherFailed why) -> failed why)
                  ]
  where
    failed why =
        pure
            ( Left
                ( Failure
                    Outage
                    "the review's gather"
                    (Text.strip why)
                    (pure "retry state next once GitHub, git and ctx work")
                )
            )

-- | Why a gather's read failed past its effect's own outage: a reply or folder that does not read.
newtype GatherFailed = GatherFailed Text
    deriving stock (Show)

instance Exception GatherFailed

gathering ::
    (Gh :> es, Git :> es, Ctx :> es) => ReviewTarget -> Eff es ([Event], [Text])
gathering = \case
    ReviewsPr url -> gatheringPr url
    ReviewsFrom base -> gatheringFrom base

-- | A PR's gather: its similar commits are told by the PRs that merged them.
gatheringPr ::
    (Gh :> es, Git :> es, Ctx :> es) => Artifact.Url -> Eff es ([Event], [Text])
gatheringPr url = do
    pr <-
        readOr
            "a GitHub PR URL"
            (maybe (Left (Text.unpack (urlText url))) Right (prAddress url))
    reply <-
        readOr "the Gather reply" . Gather.parseGather
            =<< Gh.graphql (Gather.gatherQuery pr)
    fetched reply.baseOid Git.ShaOnOrigin
    fetched reply.headOid (Git.PullHead pr.number)
    let base = Event.Branch (shaText reply.baseOid)
    diff <- Ctx.branchDiff base reply.headOid
    commits <- similarCommits diff.similar
    similar <- case nonEmpty commits of
        Nothing -> pure ""
        Just found ->
            Gather.readableBody Gather.similarPrsBody
                . Gather.parseSimilarPrs found
                <$> Gh.graphql (Gather.similarPrsQuery pr.repo (fmap (.sha) found))
    gatheringDiff
        Compared {base, headSha = reply.headOid, diff}
        similar
        (Gather.fromPr reply)
  where
    fetched sha from =
        Git.fetchCommit sha from >>= either (throwIO . GatherFailed) pure

-- | The gather of a diff with no PR: each of a PR's sources is empty.
gatheringFrom ::
    (Git :> es, Ctx :> es) => Branch -> Eff es ([Event], [Text])
gatheringFrom base = do
    headSha <-
        maybe (throwIO (GatherFailed "HEAD has no commit")) pure =<< Git.headSha
    diff <- Ctx.branchDiff base headSha
    commits <- similarCommits diff.similar
    gatheringDiff
        Compared {base, headSha, diff}
        (Gather.similarCommitsBody commits)
        Gather.FromPr
            { sources = [ReviewLog.Body kind "" | kind <- Gather.prKinds]
            , earlier = []
            , lastPosted = Nothing
            }

-- | The diff a review reads, and the two ends it is taken between.
data Compared = Compared
    { base :: Branch
    , headSha :: Sha
    , diff :: Ctx.CtxDiff
    }

{- | The sources read from the diff itself, among them the text that tells its
similar commits, then what its PR holds.
-}
gatheringDiff ::
    (Git :> es) => Compared -> Text -> Gather.FromPr -> Eff es ([Event], [Text])
gatheringDiff compared similar fromPr = do
    files <- readOr "ctx's diff folder" (Gather.diffIndex compared.diff.folder)
    adr <- adrIndex compared.headSha (Set.fromList (map (.path) files))
    counts <- Git.diffCounts (Git.NamedRef compared.base) compared.headSha
    let sources =
            ReviewLog.DiffIndex
                ReviewLog.Diff
                    { base = Just compared.base
                    , headSha = Just compared.headSha
                    , lastPosted = fromPr.lastPosted
                    , files
                    , lines = either (const Nothing) (Just . (.lines)) counts
                    }
                : ReviewLog.Body ReviewLog.RepoRules compared.diff.rules
                : ReviewLog.Body ReviewLog.SimilarPrs similar
                : fromPr.sources
                    <> [ReviewLog.Body ReviewLog.AdrIndex index | Right (Just index) <- [adr]]
    pure
        ( map (OfReview . ReviewGathered ReviewLog.Gathered) sources
            <> [ OfReview (FindingRaised (ReviewLog.At (ReviewLog.PostedIn e.posted)) e.finding)
               | e <- fromPr.earlier
               ]
        , [unknownLines why | Left why <- [counts]]
            <> ["ADR index skipped: " <> why | Left why <- [adr]]
        )

-- | The earlier commits on the changed paths, as ctx lists them.
similarCommits :: Text -> Eff es [Gather.SimilarCommit]
similarCommits = readOr "ctx's similar file" . Gather.parseSimilarCommits

-- | What was read, or the gather's failure naming what does not read.
readOr :: Text -> Either String a -> Eff es a
readOr what = either (\why -> throwIO (GatherFailed (what <> ": " <> Text.pack why))) pure

{- | The repo's ADR index at this commit ('Adr.indexBody'), each ADR among
the changed paths marked: none when it has no ADR and no glossary. A git
failure is why it was not read: the index only helps a review, so it never
fails the gather.
-}
adrIndex :: (Git :> es) => Sha -> Set Path -> Eff es (Either Text (Maybe Text))
adrIndex at changedPaths =
    try @IOException indexed <&> Bifunctor.first tshow
  where
    indexed = do
        first <- Git.listBlobs at Adr.firstSpecs
        configs <- traverse Git.blobText (Adr.configsOf first)
        files <- case Adr.discover configs first of
            Adr.Configured dir -> Adr.adrFiles dir <$> Git.listBlobs at (Adr.Children dir :| [])
            Adr.Fallback found -> pure found
        picked <-
            traverse
                (\file -> Adr.parse file.path <$> Git.blobText file.blob)
                (Adr.pick files)
        pure (Adr.indexBody changedPaths picked (Adr.glossaries first))

{- | Each child the worktree's run counts running, by its own log, read under
its lock in turn: its run when over, else its run and its newest line's
time. A log that does not read is left out, so counts as running; the run's
own failure is its command's to tell.
-}
childLogs :: (Shell es) => Eff es [Either RunId (RunId, UTCTime)]
childLogs =
    onRun
        (\_ run -> ([], Right (map (.child) (foldMap Work.running run.state.fans))))
        >>= \case
            NoRun -> pure []
            Ran (Left _) -> pure []
            Ran (Right children) -> concat <$> traverse childLog children
  where
    childLog child =
        fromRight []
            <$> onLog
                ( \_ run ->
                    ( []
                    , Right
                        [ if State.over run.state
                            then Left child.run
                            else Right (child.run, lastActivity run.logged)
                        ]
                    )
                )
                child.run
