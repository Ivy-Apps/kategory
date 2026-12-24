{- | The user's root runs whose sessions are gone while the run was not closed.
Every doubt counts a run as not dead. To close one ends its session, so the
runs one session leads are closed together or not at all.
-}
module State.Protocol.DeadRuns (
    DeadRuns (..),
    deadRuns,
    graceText,

    -- * Closing one
    asJudged,
    closeWhy,
    Outcome (..),
    canRevive,
    outcomeLine,
) where

import Data.Either (isRight)
import Data.Foldable (toList)
import Data.List (isPrefixOf, partition)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, nominalDay)
import State.Artifact (AbsPath, absPathText)
import State.FlowName (LedFlow (Fleet))
import State.Protocol.ChiefArchive (
    Kept,
    PrState (..),
    Target (..),
    keptLine,
    leaderOf,
 )
import State.Protocol.ChiefStart (revivedFlow)
import State.Protocol.Hook (Claim (..), latestClaim)
import State.Protocol.Lineage (
    Lineage (..),
    Member (Read),
    endedIn,
    everyRun,
 )
import State.Protocol.LiveSessions (LiveSession (..), LiveSessions (..))
import State.Protocol.Waiting (
    Lead (..),
    OpenQuestion (..),
    Relayed (..),
    codeText,
    leadOf,
    openQuestions,
    questionCode,
    treeActivity,
    unmoved,
    usersRoots,
 )
import State.Run.Ask (Question (qid))
import State.Run.Event (Envelope (..), Event (SessionStarted), Start (..))
import State.Run.Fold (RunState (..))
import State.Run.Fold qualified as Fold
import State.Run.Id (runIdText)
import State.Run.Stall (lastActivity)
import State.Show (onOneLine, timeText, tshow)
import State.Step.Artifact (RunFlow (..), Url, urlText)
import System.FilePath (splitDirectories)

data DeadRuns = DeadRuns
    { closable :: [Target]
    -- ^ Quiet for 'grace', as is every other run its session leads.
    , young :: [Target]
    -- ^ Dead, but its session is not to be ended yet.
    }

-- | How long a dead run stays open, as its user may still come back to it.
grace :: NominalDiffTime
grace = nominalDay

-- | It in whole hours, @24 h@.
graceText :: Text
graceText = tshow (round (grace / 3600) :: Int) <> " h"

{- | The dead runs among these roots, in their order. A child run this kernel
cannot read has no say in how quiet its root is: its agent ran in the root's
session, which is gone.
-}
deadRuns :: UTCTime -> LiveSessions -> [Member] -> DeadRuns
deadRuns now live members = DeadRuns {closable, young}
  where
    (closable, young) =
        partition
            (\run -> isQuiet run && run.session `Set.notMember` kept)
            dead
    dead =
        [ Target root lead.session
        | root <- usersRoots members
        , root.state.start.flow /= Leads Fleet
        , Just lead <- [leadOf root.logged]
        , isGone live root.logged lead
        , not (Fold.over root.state && lead.session `Set.member` ended)
        ]
    isQuiet = quietAt now . treeActivity . (.named)
    -- The sessions that lead a run which stays open, or a dead one that is young.
    kept =
        Set.fromList
            ( map (.session) (filter (not . isQuiet) dead)
                <> mapMaybe (leaderOf . (.logged)) (stayOpen <> stillActive)
            )
    stayOpen =
        [ run
        | root <- roots
        , not (Fold.over root.state)
        , root.state.run `Set.notMember` quietDead
        , run <- everyRun root
        , not (Fold.over run.state)
        ]
    -- A child of a run that is over may still be at work.
    stillActive =
        [run | root <- roots, run <- everyRun root, isActive now run.state run.logged]
    quietDead = Set.fromList [run.named.state.run | run <- dead, isQuiet run]
    ended = endedIn roots
    roots = [root | Read root <- members]

quietAt :: UTCTime -> UTCTime -> Bool
quietAt now lastAct = diffUTCTime now lastAct >= grace

-- | Whether the run goes on and its own log is not quiet.
isActive :: UTCTime -> RunState -> NonEmpty Envelope -> Bool
isActive now state logged =
    not (Fold.over state) && not (quietAt now (lastActivity logged))

{- | Whether these sessions prove that none runs which this lead bound the log's
run by, or which started in the run since: a @/clear@ gives the lead a new
session, which binds nothing.
-}
isGone :: LiveSessions -> NonEmpty Envelope -> Lead -> Bool
isGone live logged lead =
    maybe False (`isBelow` live.root) lead.transcript
        && not (any ((`elem` startedSince) . (.id)) live.sessions)
  where
    -- The bind is itself such a start.
    startedSince =
        [ session
        | Just claim <- [latestClaim logged]
        , line <- toList logged
        , line.seq >= claim.seq
        , SessionStarted _ <- [line.event]
        , Just session <- [line.session]
        ]

{- | By their names alone: a path that reaches the directory through a symlink
is not below it here.
-}
isBelow :: AbsPath -> AbsPath -> Bool
isBelow path dir =
    ".." `notElem` parts && splitDirectories (absPathText dir) `isPrefixOf` parts
  where
    parts = splitDirectories (absPathText path)

{- | Whether the run's log, read again, is as the sweep judged it at this time:
the same session leads it, and nothing was done in it since. Nor in another run
which that session leads and which goes on, among these it started or bound, as
they are read again. Each was quiet then, so one that is not went on since.
-}
asJudged ::
    UTCTime ->
    Target ->
    NonEmpty Envelope ->
    [(RunState, NonEmpty Envelope)] ->
    Bool
asJudged at judged logged ofSession =
    fmap (.session) (leadOf logged) == Just judged.session
        && lastActivity logged == lastActivity judged.named.logged
        && not (any (uncurry goesOnToo) ofSession)
  where
    goesOnToo state other =
        leaderOf other == Just judged.session && isActive at state other

-- | The words of the stop that closes it.
closeWhy :: Target -> Text
closeWhy judged =
    "chief closed it: its session was gone, and it was quiet since "
        <> timeText (treeActivity judged.named)

-- | What the sweep did with a run it judged dead.
data Outcome
    = -- | Closed. Whether it can come back, 'canRevive' says.
      StoppedNow
    | -- | Over before: only its session's end was missing.
      WasOver
    | -- | Left alone, as it or another run its session leads went on since it was judged.
      WentOn
    deriving stock (Bounded, Enum, Eq, Show)

-- | Whether @chief start revive@ brings the run of this flow back.
canRevive :: RunFlow -> Outcome -> Bool
canRevive flow = \case
    StoppedNow -> isRight (revivedFlow flow)
    WasOver -> False
    WentOn -> False

-- | On one line, whatever the reasons in it hold: what was done, and what the run leaves behind.
outcomeLine ::
    Lineage -> [(Url, PrState)] -> [(AbsPath, Kept)] -> Outcome -> Text
outcomeLine lineage prs kept = \case
    StoppedNow -> line "closed" leaves
    WasOver -> line "closed" ("it was over" : leaves)
    WentOn ->
        line "left" ["it or another run of its session went on since this sweep began"]
  where
    line did notes =
        onOneLine $
            did
                <> " "
                <> runIdText lineage.state.run
                <> (if null notes then "" else ": " <> Text.intercalate "; " notes)
    leaves =
        [ "question " <> code open.root open.question <> " unanswered"
        | open <- openQuestions lineage
        ]
            <> [ "answer to " <> code answer.root answer.question <> " not used yet"
               | answer <- unmoved lineage
               ]
            <> concatMap prLeft prs
            <> map keptLine kept
    code root question = codeText (questionCode root question.qid)
    prLeft (url, state) = case state of
        PrOpen -> ["open PR " <> urlText url]
        PrUnknown why -> ["PR " <> urlText url <> " may be open: " <> why]
        PrMerged _ -> []
        PrClosed -> []
