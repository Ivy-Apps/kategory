{- | The user's root runs whose sessions are gone while the run was not closed.
Every doubt counts a run as not dead. Each is judged and closed with the runs
below it and no other, whatever else its session led.
-}
module State.Protocol.DeadRuns (
    DeadRuns (..),
    DeadRun (named, session),
    deadRuns,
    leading,
    leadsToTell,
    graceText,

    -- * Closing one
    asJudged,
    closeWhy,
    Outcome (..),
    canRevive,
    outcomeLine,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.List (isPrefixOf, partition)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, nominalDay)
import State.Artifact (AbsPath, absPathText)
import State.FlowName (LedFlow (Fleet))
import State.Protocol.ChiefArchive (
    Kept,
    PrState (..),
    keptLine,
 )
import State.Protocol.ChiefStart (revivedFlow)
import State.Protocol.Lineage (
    Lineage (..),
    Member (Read),
    endedFor,
    sinceBound,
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
import State.Run.Event (
    Envelope (..),
    Event (SessionStarted),
    SessionId,
    Start (..),
 )
import State.Run.Fold (RunState (..))
import State.Run.Fold qualified as Fold
import State.Run.Id (runIdText)
import State.Show (onOneLine, spanText, timeText)
import State.Step.Artifact (RunFlow (..), Url, urlText)
import System.FilePath (splitDirectories)

data DeadRuns = DeadRuns
    { closable :: [DeadRun]
    -- ^ Quiet for 'grace', as is every run below it.
    , young :: [DeadRun]
    -- ^ Dead for less.
    }

-- | A run that 'deadRuns' judged dead, and the session that led it.
data DeadRun = DeadRun {named :: Lineage, session :: SessionId}

-- | How long a dead run stays open, as its user may still come back to it.
grace :: NominalDiffTime
grace = nominalDay

graceText :: Text
graceText = spanText grace

{- | The dead runs among these roots, in their order. A child run this kernel
cannot read has no say in how quiet its root is: its agent ran in the root's
session, which is gone.
-}
deadRuns :: UTCTime -> LiveSessions -> [Member] -> DeadRuns
deadRuns now live members = DeadRuns {closable, young}
  where
    (closable, young) = partition isQuiet dead
    dead =
        [ DeadRun root lead.session
        | root <- usersRoots members
        , root.state.start.flow /= Leads Fleet
        , Just lead <- [leadOf root.logged]
        , isGone live root.logged lead
        , not (Fold.over root.state && ended root lead.session)
        ]
    isQuiet run = diffUTCTime now (treeActivity run.named) >= grace
    ended = endedFor [root | Read root <- members]

{- | Whether these sessions prove that none runs which this lead bound the log's
run by, or which started in the run since: a @/clear@ gives the lead a new
session, which binds nothing.
-}
isGone :: LiveSessions -> NonEmpty Envelope -> Lead -> Bool
isGone live logged lead =
    maybe False (`isBelow` live.root) lead.transcript
        && null (leading logged live.sessions)

-- | Those of these sessions that lead the log's run.
leading :: NonEmpty Envelope -> [LiveSession] -> [LiveSession]
leading logged = filter ((`elem` leadSessions logged) . (.id))

{- | The sessions that may lead the log's run, oldest first: the one that bound
it last, and each that started in it since.
-}
leadSessions :: NonEmpty Envelope -> [SessionId]
leadSessions logged =
    [ session
    | line <- sinceBound logged
    , -- The bind is itself such a start.
    SessionStarted _ <- [line.event]
    , Just session <- [line.session]
    ]

{- | 'leadSessions' in the order a message tries them: the one that bound the run,
and only once that is gone the newest started in it since, as a @/clear@ gives
the lead a new one. Another the user opened beside the lead comes after it.
-}
leadsToTell :: NonEmpty Envelope -> [SessionId]
leadsToTell logged = case nubOrd (leadSessions logged) of
    [] -> []
    bound : since -> bound : reverse since

{- | By their names alone: a path that reaches the directory through a symlink
is not below it here.
-}
isBelow :: AbsPath -> AbsPath -> Bool
isBelow path dir =
    ".." `notElem` parts && splitDirectories (absPathText dir) `isPrefixOf` parts
  where
    parts = splitDirectories (absPathText path)

{- | Whether the run, read again, is as the sweep judged it: the same session
leads it, and nothing was done since in it or in a run below it.
-}
asJudged :: DeadRun -> Lineage -> Bool
asJudged judged found =
    fmap (.session) (leadOf found.logged) == Just judged.session
        && treeActivity found == treeActivity judged.named

-- | The words of the stop that closes it.
closeWhy :: DeadRun -> Text
closeWhy judged =
    "chief closed it: its session was gone, and it was quiet since "
        <> timeText (treeActivity judged.named)

-- | What the sweep did with a run it judged dead.
data Outcome
    = -- | Closed. Whether it can come back, 'canRevive' says.
      StoppedNow
    | -- | Over before: only its session's end was missing.
      WasOver
    | -- | Left alone, as it or a run below it went on since it was judged.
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
        line "left" ["it or a run below it went on since this sweep began"]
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
