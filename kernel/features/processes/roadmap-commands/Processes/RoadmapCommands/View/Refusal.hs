{- | Why the roadmap refused a command, and the commands that lead on. Any run
may read these words, so a fix that only chief's run takes says so.
-}
module Processes.RoadmapCommands.View.Refusal (
    Refused (..),
    Fix (..),
    editRefused,
    inputRefused,
    notMade,
    takeRefused,
) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api hiding (bases)
import Processes.RoadmapCommands.Logic.Edit (EditRefusal (..))
import Processes.RoadmapCommands.Logic.Input
import Processes.RoadmapCommands.Logic.Typed (TakeStop (..))
import Processes.RoadmapCommands.View.Command
import Processes.RoadmapCommands.View.Forms (formsOf)
import Shared.Stored.Id (RunId, eventRefText, runIdText)
import Shared.Stored.StepArtifact (nonBlankText, prUrl, urlText)

data Refused = Refused
    { code :: Text
    -- ^ In snake_case, one per case.
    , what :: Text
    , why :: Text
    , fixes :: NonEmpty Fix
    }
    deriving stock (Eq, Show)

data Fix = Fix
    { command :: Text
    , fitsWhen :: Text
    -- ^ When to run it, or what to fill in.
    }
    deriving stock (Eq, Show)

-- | Of an event this run was about to log.
editRefused :: Refusal -> Refused
editRefused = refusedOf OfThisRun

-- | Of a flag's text that was not read, so no event was made.
inputRefused :: InputRefusal -> Refused
inputRefused = \case
    UnknownItem flag given ->
        textRefused flag given "no_such_item" "the roadmap never had this item" $
            pure listsItems
    SeveralItems flag given found ->
        textRefused
            flag
            given
            "several_items"
            ("it may be any of " <> names found <> ": type one as it is written")
            $ pure listsItems
    BadNewItem given why ->
        textRefused NewItemName given "bad_new_item" why $
            pure (addNew "under an id of that form")
    NotAForm flag given ->
        textRefused flag given "unread_flag" ("it takes " <> formsOf flag) $
            pure (Fix "state help" "then state roadmap --help: each form a flag takes")
    BlankWhy ->
        Refused
            { code = "blank_took_out"
            , what = inputText TookOutFlag
            , why =
                "it takes the item and how its code left the branch, and that text is blank"
            , fixes = pure listsItems
            }
    BriefNotStored taker brief fault ->
        textRefused
            BriefFlag
            (eventRefText brief)
            (faultCode fault)
            ( faultText fault
                <> ", and an item's agent is handed the stored text of its brief"
            )
            . pure
            $ case taker of
                AddedItem -> addNew storedLine
                ChangedItem item -> Fix (change item (pure (BriefIs Blank))) storedLine
  where
    textRefused flag given code why fixes =
        Refused {code, what = inputText flag <> " " <> given, why, fixes}
    faultCode = \case
        AtUrl -> "brief_at_url"
        BytesNotKept -> "brief_bytes_not_stored"
        NotAnArtifact _ -> "brief_no_artifact"
    faultText = \case
        AtUrl -> "that line holds a URL"
        BytesNotKept -> "that file's bytes are not stored: a transcript, or over the cap"
        NotAnArtifact why -> why
    storedLine = "with the line of a file that state artifact stored"

-- | Of a command that made no event of what it read.
notMade :: EditRefusal -> Refused
notMade = \case
    NothingToChange item ->
        itemRefused
            item
            "nothing_to_change"
            "no flag says what to change: give one or more of --brief, --role, --issue, --after, --until, --pr, --first and --took-out"
            $ pure (Fix (change item (pure (BriefIs Blank))) "or any other of those flags")
    NotFailed item ->
        itemRefused
            item
            "item_not_failed"
            "only an item parked as failed is retried because something changed"
            $ pure showsItem
    NothingToLeaveOpen item ->
        itemRefused
            item
            "nothing_to_leave_open"
            "the watch saw no finished pull request of it, so there is none to leave open"
            $ pure showsItem

-- | Of a take from this run. It takes all or nothing.
takeRefused :: RunId -> TakeStop -> Refused
takeRefused run = \case
    OwnRoadmap ->
        Refused
            { code = "own_roadmap"
            , what = "the take"
            , why = "run " <> runIdText run <> " is this run: its items are here already"
            , fixes =
                pure (Fix (commandText TakeItems) "name the other run, such as the architect's")
            }
    -- The code is the one that the run's own rule on who logs what has.
    BringsPark ->
        Refused
            { code = "not_chiefs_run"
            , what = "the take"
            , why =
                "a new item is parked in run "
                    <> runIdText run
                    <> ", a take brings its park too, and only chief's own run logs a park: nothing was taken"
            , fixes =
                pure (addNew "to add here, by hand, the items you need: that logs no park")
            }
    NotTaken (StartedThere started) ->
        Refused
            { code = "started_there"
            , what = "the take"
            , why =
                "run "
                    <> runIdText run
                    <> " started, merged or left open "
                    <> names started
                    <> ": they are that run's to finish, so nothing was taken"
            , fixes =
                Fix (commandText (ResumeRun run)) "to finish them in that run"
                    :| [addNew "to add here, by hand, an item that run did not start"]
            }
    NotTaken (NotAdded refusal) ->
        let refused = refusedOf (TakenOf run) refusal
         in Refused
                { code = refused.code
                , what = refused.what
                , why = refused.why <> ", so nothing was taken"
                , fixes = refused.fixes
                }

-- | Whose the refused item is: one of this run, or one a take was about to add from that run.
data Origin = OfThisRun | TakenOf RunId

refusedOf :: Origin -> Refusal -> Refused
refusedOf origin = \case
    ItemGraph graph -> graphRefused origin graph
    AlreadyMerged item ->
        itemRefused item "item_merged" "it merged: no edit, drop or start after that" $
            pure (addNew "for more work on it")
    BaseNotNeeded item bases ->
        itemRefused
            item
            "base_not_needed"
            ( "it would start on the branches of "
                <> names bases
                <> ", which it does not need"
            )
            $ pure (needs item ("all it needs, " <> names bases <> " too"))
    BaseTakenOut item bases ->
        itemRefused
            item
            "base_taken_out"
            ( "the start would bring back the code of "
                <> names bases
                <> ", which was taken out of its branch"
            )
            $ pure
                ( Fix
                    (commandText ShowRoadmap)
                    ("shows when " <> names bases <> " merged: start it then")
                )
    CodeInBranch item bases ->
        itemRefused
            item
            "code_in_branch"
            ("its branch holds the code of " <> names bases <> ", so it still needs them")
            $ pure (takeOut item bases)
    BaseMerged item bases ->
        itemRefused
            item
            "base_merged"
            ( "the code of "
                <> names bases
                <> " was in its branch when they merged: it stays there, and so does the need"
            )
            $ pure (needs item ("all it needs, " <> names bases <> " too"))
    NotABase item lower ->
        itemRefused
            item
            "not_a_base"
            ( "its branch does not hold the code of "
                <> itemIdText lower
                <> ": there is none to take out"
            )
            $ pure
                ( needs
                    item
                    ( "only if it still needs "
                        <> itemIdText lower
                        <> ": all it needs but that one, or none"
                    )
                )
    PrOfAnother item pr other ->
        let notOthers =
                Fix
                    (change other (pure PrIs))
                    ( "if that one is "
                        <> itemIdText item
                        <> "'s: the right one of "
                        <> itemIdText other
                    )
         in itemRefused
                item
                "pr_of_another"
                (urlText (prUrl pr) <> " is the pull request of " <> itemIdText other)
                $ case origin of
                    OfThisRun -> Fix (change item (pure PrIs)) "its own pull request" :| [notOthers]
                    TakenOf _ -> pure notOthers
    PrClosed item pr ->
        itemRefused
            item
            "pr_closed"
            ("its pull request " <> urlText (prUrl pr) <> " was closed without a merge")
            $ pure
                ( Fix
                    (commandText (RetryAsChanged item))
                    "in chief's run: say what changed, then set the new pull request"
                )
    AlreadyStarted item pr ->
        itemRefused
            item
            "item_started"
            ("it was started, and its pull request " <> urlText (prUrl pr) <> " is open")
            $ pure
                (Fix (commandText (DropItem item)) "once that pull request was seen closed")
    AlreadyDone item ->
        itemRefused item "item_done" "it is done: there is nothing to park" $
            pure (addNew "for more work on it")
    UserStepOpen item step ->
        itemRefused
            item
            "user_step_open"
            ("it waits for a step of the user: " <> nonBlankText step)
            $ pure
                ( Fix
                    (commandText (RetryAsUserDid item))
                    "in the user's own words, once they said it is done"
                )
    FailureOpen item failure ->
        itemRefused
            item
            "failure_open"
            ("it is parked as failed: " <> nonBlankText failure)
            $ pure
                ( Fix
                    (inOneLine (RetryAsChanged item :| [ParkForUser item]))
                    "say what changed first, then the user's step"
                )
    NoPr item ->
        itemRefused item "no_item_pr" "it has no pull request to leave open" $
            pure (Fix (change item (pure PrIs)) "its pull request")
    NoUserStep item (Just failure) ->
        itemRefused
            item
            "no_user_step"
            ("it is parked as failed, not on a step of the user: " <> nonBlankText failure)
            $ pure
                (Fix (commandText (RetryAsChanged item)) "say what changed since it failed")
    NoUserStep item Nothing ->
        itemRefused item "no_user_step" "it waits for no step of the user" $
            showsItem
                :| [ Fix
                        (commandText (RetryAsChanged item))
                        "only if its pull request was closed or its starts ran out"
                   ]
    NotMerged item ->
        itemRefused item "item_not_merged" "no deploy before its merge" $
            pure (Fix (commandText (RequestDeploy item)) "once it merged")
    EndsAtMerge item ->
        itemRefused item "ends_at_merge" "it is done once merged: it has no deploy" $
            Fix (change item (pure (UntilIs UntilLive))) "before its merge"
                :| [ Fix
                        (commandText (AddItem Blank (newItem <> [UntilIs UntilLive])))
                        "after its merge: a new item for the deploy"
                   ]

graphRefused :: Origin -> Work.Refusal ItemId -> Refused
graphRefused origin = \case
    Work.Unknown item ->
        itemRefused item "unknown_roadmap_item" "it is not in the roadmap" $
            listsItems
                :| [Fix (commandText (AddItem (Known item) newItem)) "to add it"]
    Work.Exists item ->
        itemRefused
            item
            "roadmap_item_exists"
            "the roadmap has an item of that id already"
            $ case origin of
                OfThisRun ->
                    Fix (change item (pure (BriefIs Blank))) "to change it instead"
                        :| [addNew "under another id"]
                TakenOf run -> otherIdThan item run
    Work.Dropped item ->
        itemRefused
            item
            "roadmap_item_dropped"
            "it was dropped here, and a dropped id is never used again"
            $ case origin of
                OfThisRun -> pure (addNew "under another id")
                TakenOf run -> otherIdThan item run
    Work.Cycle (item :| []) ->
        itemRefused item "roadmap_item_cycle" "it would wait for itself" $
            Fix
                (commandText (AddItem (Known item) newItem))
                "to add it: leave it out of its own --after"
                :| [needs item "to change it: all it needs but itself, or none"]
    Work.Cycle ring ->
        Refused
            { code = "roadmap_item_cycle"
            , what = "items " <> names ring
            , why = "they would wait for each other in a cycle"
            , fixes =
                pure
                    ( needs
                        (NonEmpty.head ring)
                        "or change another of them: all it needs but those of the cycle, or none"
                    )
            }
    Work.Needed item needing ->
        itemRefused
            item
            "roadmap_item_needed"
            ("not dropped: " <> names needing <> " need it")
            $ pure
                ( Fix
                    ( inOneLine
                        ( fmap (\one -> ChangeItem one (pure (AfterAll Blank))) needing
                            <> pure (DropItem item)
                        )
                    )
                    ( "each --after: all that item needs but "
                        <> itemIdText item
                        <> ", or none. One whose branch holds the code of "
                        <> itemIdText item
                        <> " keeps that need: first take the code out, in chief's run, with "
                        <> inputText TookOutFlag
                    )
                )

-- | A refusal of this item.
itemRefused :: ItemId -> Text -> Text -> NonEmpty Fix -> Refused
itemRefused item code why fixes = Refused {code, what = "item " <> itemIdText item, why, fixes}

listsItems, showsItem :: Fix
listsItems = Fix (commandText ShowRoadmap) "lists the items"
showsItem = Fix (commandText ShowRoadmap) "shows how it stands"

-- | A blank list, never one the kernel fills: the refused command's own list is not known here.
needs :: ItemId -> Text -> Fix
needs item = Fix (change item (pure (AfterAll Blank)))

-- | One command per base, as one takes out one, and the last also drops the need.
takeOut :: ItemId -> NonEmpty ItemId -> Fix
takeOut item bases =
    Fix
        ( inOneLine
            ( NonEmpty.prependList
                (map (ChangeItem item . pure . TookOut) (NonEmpty.init bases))
                (pure (ChangeItem item (TookOut (NonEmpty.last bases) :| [AfterAll Blank])))
            )
        )
        "in chief's run, once the code is out: how, then all it still needs, or none"

{- | The two runs gave one id to two items. The other run keeps its item, so
every take of it is refused until that one goes by another id.
-}
otherIdThan :: ItemId -> RunId -> NonEmpty Fix
otherIdThan item run =
    Fix
        (commandText (ResumeRun run))
        ( "if that run goes on: drop "
            <> itemIdText item
            <> " there, add it under another id, then take again"
        )
        :| [ addNew
                "if that run is over: add its items here by hand, this one under another id"
           ]

addNew :: Text -> Fix
addNew = Fix (commandText (AddItem Blank newItem))

-- | The flags every add needs.
newItem :: [Flag]
newItem = [BriefIs Blank, RoleIs Engineer]

change :: ItemId -> NonEmpty Flag -> Text
change item = commandText . ChangeItem item
