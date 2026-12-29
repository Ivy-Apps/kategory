{- | An edit of the roadmap as typed, read into what it logs. Each flag keeps
its text until the roadmap is at hand, as items are read by the names it has.
-}
module Processes.RoadmapCommands.Logic.Typed (
    TypedEdit (..),
    TypedFlags (..),
    ChangeOnly (..),
    typedBrief,
    briefNotStored,
    EditStop (..),
    editEvents,
    ChiefAct (..),
    DeployStep (..),
    deployStepText,
    actEvent,
    takeEvents,
    TakeStop (..),
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (
    ExceptT (..),
    except,
    runExceptT,
    withExceptT,
 )
import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Processes.RoadmapCommands.Logic.Edit
import Processes.RoadmapCommands.Logic.Input
import Shared.Repaired (Repair, Repaired (..))
import Shared.Stored.Id (EventRef, SessionId)
import Shared.Stored.StepArtifact (NonBlank, parseNonBlank)

data TypedEdit
    = {- | The item, its brief and its role, which an add needs, then the flags
      an add may leave out: its issues, needs and end.
      -}
      TypedAdd Text Text Text TypedFlags
    | TypedChange Text (Maybe Text) (Maybe Text) TypedFlags ChangeOnly
    | TypedDrop Text
    deriving stock (Eq, Show)

-- | What an add and a change both take.
data TypedFlags = TypedFlags
    { issues :: [Text]
    , after :: [Text]
    -- ^ Each @--after@ given.
    , until :: Maybe Text
    }
    deriving stock (Eq, Show)

data ChangeOnly = ChangeOnly
    { pr :: Maybe Text
    , tookOut :: Maybe (Text, Text)
    -- ^ The lower item, and how its code left.
    , first :: Bool
    }
    deriving stock (Eq, Show)

-- | The brief it names, to look up before the run is locked. One that does not read is 'editEvents''s to refuse.
typedBrief :: TypedEdit -> Maybe EventRef
typedBrief = \case
    TypedAdd _ brief _ _ -> named brief
    TypedChange _ brief _ _ _ -> named =<< brief
    TypedDrop _ -> Nothing
  where
    named = either (const Nothing) (Just . (.value)) . readBrief

-- | Why an edit is refused whose brief's line holds no stored file.
briefNotStored :: Roadmap -> TypedEdit -> EventRef -> BriefFault -> InputRefusal
briefNotStored roadmap edit brief fault = case edit of
    TypedAdd {} -> BriefNotStored AddedItem brief fault
    TypedChange name _ _ _ _ -> ofItem name
    TypedDrop name -> ofItem name
  where
    ofItem name =
        either
            id
            (\item -> BriefNotStored (ChangedItem item.value) brief fault)
            (readItem roadmap name)

-- | Why an edit makes no event.
data EditStop = NotRead InputRefusal | NotMade EditRefusal
    deriving stock (Eq, Show)

-- | What the edit logs, or why nothing, beside each repair made until then.
editEvents ::
    Roadmap -> TypedEdit -> ([Repair], Either EditStop (NonEmpty RoadmapEvent))
editEvents roadmap =
    runExceptT . \case
        TypedAdd name brief role flags -> do
            item <- reading (readNewItem name)
            stored <- reading (readBrief brief)
            lead <- reading (readRole role)
            rest <- readChange roadmap Nothing Nothing flags
            pure . pure $
                ItemAdded
                    Item
                        { id = item
                        , issues = fromMaybe [] rest.issues
                        , brief = stored
                        , role = lead
                        , after = fromMaybe Set.empty rest.after
                        , until = fromMaybe UntilMerged rest.until
                        , pr = Nothing
                        , source = AddedHere
                        }
        TypedChange name brief role flags only -> do
            item <- reading (readItem roadmap name)
            change <- readChange roadmap brief role flags
            pr <- traverse (reading . readPr) only.pr
            tookOut <- traverse outOf only.tookOut
            withExceptT NotMade . except $
                changeEvents item ChangeFlags {tookOut, change, pr, first = only.first}
        TypedDrop name -> pure . ItemDropped <$> reading (readItem roadmap name)
  where
    outOf (lower, why) =
        (,)
            <$> reading (readTookOut roadmap lower)
            <*> except (maybe (Left (NotRead BlankWhy)) Right (parseNonBlank why))

-- | What chief did about an item, or saw of it.
data ChiefAct
    = Parks Park
    | Releases Release
    | -- | Its pull request stays open, and why.
      LeavesOpen NonBlank
    | Deploys DeployStep
    deriving stock (Eq, Show)

data DeployStep = AskedFor | WentLive
    deriving stock (Bounded, Enum, Eq, Show)

deployStepText :: DeployStep -> Text
deployStepText = \case
    AskedFor -> "requested"
    WentLive -> "live"

-- | What chief's act on the item of this name logs, or why nothing, beside the repair of the name.
actEvent ::
    Map SessionId Ended ->
    Roadmap ->
    Text ->
    ChiefAct ->
    ([Repair], Either EditStop RoadmapEvent)
actEvent ended roadmap name act = runExceptT $ do
    item <- reading (readItem roadmap name)
    withExceptT NotMade . except $ case act of
        Parks park -> Right (ItemParked item park)
        Releases release -> retry ended roadmap item release
        LeavesOpen why -> leaveOpen roadmap item why
        Deploys AskedFor -> Right (DeployRequested item)
        Deploys WentLive -> Right (DeployLive item)

-- | Why nothing is taken of another run's roadmap.
data TakeStop
    = -- | The other run is this one.
      OwnRoadmap
    | -- | A new item is parked there, and only chief's run logs a park.
      BringsPark
    | NotTaken TakeRefusal
    deriving stock (Eq, Show)

-- | What a take logs: the parks after the adds, as only an item already here is parked.
takeEvents :: Taken -> [RoadmapEvent]
takeEvents taken = map ItemAdded taken.adds <> map (uncurry ItemParked) taken.parks

readChange ::
    Roadmap -> Maybe Text -> Maybe Text -> TypedFlags -> Reading Change
readChange roadmap brief role flags =
    Change . someOf
        <$> traverse (reading . readIssue) flags.issues
        <*> traverse (reading . readBrief) brief
        <*> traverse (reading . readRole) role
        <*> traverse (reading . readAfter roadmap) (nonEmpty flags.after)
        <*> traverse (reading . readUntil) flags.until
  where
    -- Two texts may read as one issue.
    someOf urls = if null urls then Nothing else Just (nub urls)

type Reading = ExceptT EditStop ((,) [Repair])

-- | The value, its repair kept beside whatever stops the edit later.
reading :: Either InputRefusal (Repaired a) -> Reading a
reading input = do
    given <- withExceptT NotRead (except input)
    given.value <$ lift (toList given.repair, ())
