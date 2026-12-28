{- | An edit of the roadmap as typed, read into what it logs. Each flag keeps
its text until the roadmap is at hand, as items are read by the names it has.
-}
module Processes.RoadmapCommands.Logic.Typed (
    TypedEdit (..),
    TypedFlags (..),
    ChangeOnly (..),
    typedBrief,
    EditStop (..),
    editEvents,
) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (
    ExceptT (..),
    except,
    runExceptT,
    withExceptT,
 )
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api
import Processes.RoadmapCommands.Logic.Edit
import Processes.RoadmapCommands.Logic.Input
import Shared.Repaired (Repair, Repaired (..))
import Shared.Stored.Id (EventRef)
import Shared.Stored.StepArtifact (parseNonBlank)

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
    someOf urls = if null urls then Nothing else Just urls

type Reading = ExceptT EditStop ((,) [Repair])

-- | The value, its repair kept beside whatever stops the edit later.
reading :: Either InputRefusal (Repaired a) -> Reading a
reading input = do
    given <- withExceptT NotRead (except input)
    given.value <$ lift (toList given.repair, ())
