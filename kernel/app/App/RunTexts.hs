{- | What a run's log says in words, out of its events alone: a run this kernel
cannot replay still has its texts. 'sortTypes' names the event types that hold
them, so a read over every run decodes no other payload.
-}
module App.RunTexts (
    RunTexts (..),
    Origin (..),
    TopicNote (..),
    runTexts,
    reviewedPr,
    RawType,
    SortedTypes (..),
    sortTypes,
) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.List (unsnoc)
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (unqualify)
import Engine.Run.Stored.Principal (parentRun, principalShape)
import Engine.Store.Upcast (Upcasts (..), typeOf, upcastFrom)
import Run.Event
import Run.EventCodec (decoderOf)
import Run.Fold qualified as Fold
import Shared.Stored.Artifact (absPathText, uriText)
import Shared.Stored.Artifact qualified as Artifact
import Shared.Stored.StepArtifact (urlText)
import System.FilePath (takeFileName)

-- | Every list is in log order.
data RunTexts = RunTexts
    { origin :: Maybe Origin
    -- ^ None for a log that lacks its @started@ line.
    , goal :: Maybe Text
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

data TopicNote = TopicNote {topic :: Text, text :: Text}
    deriving stock (Eq, Show)

-- | The texts of one run's lines, in log order. A voided line's are left out.
runTexts :: [Envelope] -> RunTexts
runTexts logged =
    RunTexts
        { origin = originOf <$> listToMaybe [start | Started start <- events]
        , goal = snd <$> newestGoal
        , instructions =
            [ verbatimText instruction.text
            | (n, instruction) <- instructed
            , Just n /= (fst <$> newestGoal)
            ]
        , answers =
            concat
                [replyWords reply : saidBy decider | Answered _ reply _ decider <- events]
        , notes = [TopicNote topic text | Noted topic text _ _ <- events]
        , links = nubOrd (foldMap linksIn events)
        , files =
            nubOrd
                [ Text.pack . takeFileName . absPathText $ file.ref.path
                | (_, Artifact.File file) <- artifactsOf kept
                ]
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
    instructed =
        [ (line.seq, instruction) | line <- kept, Instructed instruction _ <- [line.event]
        ]
    newestGoal =
        snd
            <$> unsnoc
                [ (n, verbatimText instruction.text)
                | (n, instruction) <- instructed
                , instruction.kind == GoalInstruction
                ]

-- | The user's own words, when chief relayed the answer.
saidBy :: Decider -> [Text]
saidBy = \case
    InAgentSession -> []
    UserSaid words' -> [verbatimText words']
    ByProof _ -> []

-- | The URLs a line names: the PR it reviews or goes on with, what a step wrote, a registered one.
linksIn :: Event -> [Text]
linksIn = \case
    Started start ->
        map
            urlText
            (toList (reviewedPr start.flow) <> heldIn (principalShape start.principal))
    Took _ outcome -> foldMap (pure . urlText) (Fold.outcomeUrl outcome)
    ArtifactLogged (Artifact.Url _ uri) _ _ _ _ -> [uriText uri]
    _ -> []
  where
    heldIn = \case
        RoundOn pr -> [pr]
        OwnPr -> []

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

-- | Sorts by the rules a row is decoded by ('Run.EventCodec.decodeRow'), with no payload at hand.
sortTypes :: Upcasts -> Set RawType -> SortedTypes
sortTypes upcasts raw = SortedTypes {unknown, texts = Set.filter holdsText readable}
  where
    (readable, unknown) = Set.partition isReadable (Set.filter (not . isRetired) raw)
    today = typeOf upcasts . fst
    isRetired = (`Set.member` upcasts.retired) . today
    isReadable stored =
        isJust (decoderOf (today stored))
            && isJust (upcastFrom upcasts (today stored) (snd stored) mempty)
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
        ]
