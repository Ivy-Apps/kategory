-- | What a take prints: the items it added, and each one that stays otherwise here than in the other run.
module Processes.RoadmapCommands.View.Taken (takenLines, parkText) where

import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (catMaybes)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api
import Processes.RoadmapCommands.View.Command
import Shared.Stored.Id (RunId, eventRefText, runIdText)
import Shared.Stored.StepArtifact (nonBlankText, urlText)

-- | Of a take from this run: its roadmap, this one's before the take, and what the take gave.
takenLines :: RunId -> Roadmap -> Roadmap -> Taken -> [Text]
takenLines run theirs mine taken =
    addedLines <> foldMap (differenceLines mine) taken.differences
  where
    addedLines
        | null (items theirs) = ["run " <> runIdText run <> " has no items"]
        | null taken.adds = ["no new items in run " <> runIdText run]
        | otherwise = foldMap itemLines taken.adds
    itemLines item =
        ("added " <> itemIdText item.id)
            : [ "  parked, as there: " <> parkText park
              | (parked, park) <- taken.parks
              , parked == item.id
              ]

parkText :: Park -> Text
parkText = \case
    NeedsUser step -> "the user does: " <> nonBlankText step
    Failed why -> "failed: " <> nonBlankText why

differenceLines :: Roadmap -> Difference -> [Text]
differenceLines mine = \case
    Edited item change ->
        foldMap (editedLines mine change) (filter ((== item) . (.id)) (items mine))
    DroppedThere item -> case progressOf mine item of
        Landed _ -> [itemIdText item <> " was dropped there, and stays here, as it merged"]
        Unmerged _ ->
            [ itemIdText item <> " was dropped there, and stays here"
            , "  to drop it here too: " <> commandText (DropItem item)
            ]
    LinkLeftOut item need ->
        [ "warning: "
            <> itemIdText item
            <> " was added without its need of "
            <> itemIdText need
            <> ", which was dropped here: it may start too early"
        ]

-- | The change makes this item of ours as it is in the other run. One that merged here takes no change.
editedLines :: Roadmap -> Change -> Item -> [Text]
editedLines mine change item = case progressOf mine item.id of
    Landed _ ->
        (itemIdText item.id <> " merged here, so it stays as it is, though it differs")
            : fields
                <> foldMap (pure . needs) change.after
    Unmerged _ ->
        (itemIdText item.id <> " differs, and stays as it is here")
            : fields
                <> foldMap asThere (nonEmpty (flagsOf change))
                <> foldMap needsLines change.after
  where
    fields =
        catMaybes
            [ both "brief" eventRefText item.brief <$> change.brief
            , both "role" roleText item.role <$> change.role
            , both "issues" (listed urlText) item.issues <$> change.issues
            , both "until" untilText item.until <$> change.until
            ]
    needs = both "needs" (listed itemIdText . Set.toList) item.after
    asThere flags = ["  to make it as there: " <> commandText (ChangeItem item.id flags)]
    -- No command: it would wipe the links chief made to the items of other roadmaps.
    needsLines there =
        [ needs there
        , "  if you change its needs: --after replaces the whole list, links made here too"
        ]

-- | But for the needs. No flag says that there is no issue, so an empty list has none.
flagsOf :: Change -> [Flag]
flagsOf change =
    catMaybes
        [ BriefIs . Known <$> change.brief
        , RoleIs <$> change.role
        , UntilIs <$> change.until
        ]
        <> foldMap (map IssueIs) change.issues

both :: Text -> (a -> Text) -> a -> a -> Text
both field written here there =
    "  " <> field <> " here: " <> written here <> "; there: " <> written there

listed :: (a -> Text) -> [a] -> Text
listed written = \case
    [] -> "none"
    values -> Text.intercalate ", " (map written values)
