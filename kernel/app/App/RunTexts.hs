{- | What a run's log says in words, out of its events alone: a run this kernel
cannot replay still has its texts. 'sortTypes' names the event types that hold
them, so a read over every run decodes no other payload.
-}
module App.RunTexts (
    RunTexts (..),
    Origin (..),
    Goal (..),
    TopicNote (..),
    runTexts,
    linksIn,
    fileName,
    reviewedPr,
    RawType,
    SortedTypes (..),
    sortTypes,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (unqualify)
import Engine.Run.Stored.Event (EngineEvent (..), Start (..))
import Engine.Run.Stored.Principal (parentRun, principalShape)
import Engine.Store.Upcast (Upcasts (..), typeOf, upcastFrom)
import Facts.Notes.Api (NoteEvent (..))
import Facts.Workgraph.Api (
    EpicMove (Readies),
    WorkgraphEvent (EpicMoved, TaskMoved),
    statePr,
 )
import Numeric.Natural (Natural)
import Run.Codec (decoderOf)
import Run.Event
import Run.Fold qualified as Fold
import Run.Title (titleOf)
import Shared.List (lastMaybe)
import Shared.Stored.Artifact (absPathText, uriText)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.Id (RunId)
import Shared.Stored.StepArtifact (
    Repo,
    ReviewTarget (..),
    RunFlow (..),
    Shape (..),
    Url,
    urlText,
 )
import Shared.Stored.Text (oneLineText, verbatimText)
import System.FilePath (takeFileName)

-- | Every list is in log order.
data RunTexts = RunTexts
    { origin :: Maybe Origin
    -- ^ None for a log that lacks its @started@ line.
    , title :: Maybe Text
    -- ^ The newest one its lead gave it.
    , goal :: Maybe Goal
    -- ^ The newest one: the earlier ones are 'instructions'.
    , instructions :: [Text]
    , answers :: [Text]
    , notes :: [TopicNote]
    , links :: [Text]
    -- ^ Each URL once.
    , files :: [Text]
    -- ^ The names of the files it registered, without their folders, each once.
    }
    deriving stock (Eq, Show)

-- | What the run is, where it last was, and the run that started it.
data Origin = Origin {flow :: RunFlow, repo :: Maybe Repo, parent :: Maybe RunId}
    deriving stock (Eq, Show)

-- | A goal, by the line that set it.
data Goal = Goal {seq :: Natural, text :: Text}
    deriving stock (Eq, Show)

data TopicNote = TopicNote {topic :: Text, text :: Text}
    deriving stock (Eq, Show)

-- | The texts of one run's lines, in log order. A voided line's are left out.
runTexts :: [Envelope] -> RunTexts
runTexts logged =
    RunTexts
        { origin = originOf <$> listToMaybe [start | OfEngine (Started start) <- events]
        , title = oneLineText <$> titleOf logged
        , goal = newestGoal
        , instructions =
            [ verbatimText said
            | (n, said) <- instructionsOf kept
            , Just n /= ((.seq) <$> newestGoal)
            ]
        , answers = answerTexts events
        , notes = [TopicNote topic text | OfNote (Noted topic text _ _) <- events]
        , links = nubOrd (foldMap linksIn events)
        , files =
            nubOrd
                [fileName file | (_, Artifact.File file) <- artifactsOf kept]
        }
  where
    (kept, _) = Fold.unvoided logged
    events = map (.event) kept
    originOf start =
        Origin
            { flow = start.flow
            , repo = snd (placeOf start kept)
            , parent = parentRun start.principal
            }
    newestGoal = uncurry Goal . fmap verbatimText <$> lastMaybe (goalsOf kept)

{- | The URLs a line names: the PR it reviews or goes on with, what a step wrote,
a registered one, the PR a task moved with, an epic's final PR.
-}
linksIn :: Event -> [Text]
linksIn = \case
    OfEngine (Started start) ->
        map
            urlText
            (toList (reviewedPr start.flow) <> heldIn (principalShape start.principal))
    Took _ outcome -> foldMap (pure . urlText) (Fold.outcomeUrl outcome)
    OfNote (ArtifactLogged (Artifact.Url _ uri) _ _ _ _) -> [uriText uri]
    OfWorkgraph (TaskMoved _ moved) -> map urlText (toList (statePr moved))
    OfWorkgraph (EpicMoved _ (Readies pr)) -> [urlText pr]
    _ -> []
  where
    heldIn = \case
        RoundOn pr -> [pr]
        OwnPr -> []

-- | A registered file's name, without its folders.
fileName :: Artifact.FileArtifact -> Text
fileName file = Text.pack (takeFileName (absPathText file.ref.path))

-- | The PR a run of this flow reviews, if it reviews one.
reviewedPr :: RunFlow -> Maybe Url
reviewedPr = \case
    Reviews _ (ReviewsPr pr) -> Just pr
    Reviews _ (ReviewsFrom _) -> Nothing
    Leads _ -> Nothing

-- | An event type and its payload version, as the store holds them.
type RawType = (Text, Int64)

-- | The raw types a search must know of. Any other is readable and holds no text.
data SortedTypes = SortedTypes
    { unknown :: Set RawType
    -- ^ This kernel cannot read them, so it cannot read their runs whole.
    , texts :: Set RawType
    -- ^ 'runTexts' reads them.
    }
    deriving stock (Eq, Show)

-- | Sorts by the rules a row is decoded by ('Run.Codec.decodeRow'), with no payload at hand.
sortTypes :: Upcasts -> Set RawType -> SortedTypes
sortTypes upcasts raw = SortedTypes {unknown, texts = Set.filter holdsText readable}
  where
    (readable, unknown) = Set.partition isReadable (Set.filter (not . isRetired) raw)
    today = typeOf upcasts . fst
    isRetired = (`Set.member` upcasts.retired) . today
    isReadable stored =
        isJust (decoderOf (today stored))
            && isRight (upcastFrom upcasts (today stored) (snd stored) mempty)
    holdsText = (`Set.member` textTypes) . snd . unqualify . today

{- | The types 'runTexts' reads, a step's by its name inside its scopes, and
@launched@, whose title names the run it started.
-}
textTypes :: Set Text
textTypes =
    Set.fromList
        [ "started"
        , "instructed"
        , "answered"
        , "note"
        , "artifact"
        , "voided"
        , "launched"
        , "worktree_moved"
        , "draft.done"
        , "ticket.written"
        , "titled"
        , "task"
        , "epic_ready"
        ]
