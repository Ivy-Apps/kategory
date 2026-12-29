module Processes.RoadmapCommands.View.RefusalSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Plan.Work qualified as Work
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures
import Processes.RoadmapCommands.Api
import Shared.Stored.Id (RunId)
import Shared.Testlib.Spelled (runId)
import Test.Hspec (Expectation, Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
    describe "a refused edit of the roadmap" $ do
        for_ edits $ \(refusal, code, why, commands) ->
            it
                ("says why, and what leads on: " <> Text.unpack code <> ", " <> Text.unpack why)
                $ editRefused refusal `shouldRead` (code, why, commands)

        it "has a code of its own per case" $
            let codes = [(editRefused refusal).code | (refusal, _, _, _) <- edits]
             in length (nubOrd codes) `shouldBe` 21

        it
            "says that chief runs it, where another run may read a fix only chief can take"
            $ for_ [CodeInBranch upper (pure lower), PrClosed lower onePr]
            $ \refusal ->
                map (.fitsWhen) (toList (editRefused refusal).fixes)
                    `shouldSatisfy` all ("in chief's run" `Text.isPrefixOf`)

        it
            "says to take the code out before a need is left out, for a drop of a needed item"
            $ map
                (.fitsWhen)
                (toList (editRefused (ItemGraph (Work.Needed lower (pure upper)))).fixes)
                `shouldBe` [ "each --after: all that item needs but lower, or none. One whose branch holds the code of lower keeps that need: first take the code out, in chief's run, with --took-out"
                           ]

    describe "a brief at a URL is refused, and what leads on is the form of"
        $ for_
            [ ("an add", AddedItem, addNew)
            ,
                ( "a change"
                , ChangedItem lower
                , "state roadmap change lower --brief \"<run>:<seq>\""
                )
            ]
        $ \(name, taker, command) ->
            it name $
                inputRefused (BriefNotStored taker (at 4) AtUrl)
                    `shouldRead` ( "brief_at_url"
                                 , "that line holds a URL, and an item's agent is handed the stored text of its brief"
                                 , [command]
                                 )

    describe
        "a brief's line that holds no stored file is refused, and says what it holds"
        $ for_
            [
                ( BytesNotKept
                , "brief_bytes_not_stored"
                , "that file's bytes are not stored: a transcript, or over the cap, and an item's agent is handed the stored text of its brief"
                )
            ,
                ( NotAnArtifact "it is a started line"
                , "brief_no_artifact"
                , "it is a started line, and an item's agent is handed the stored text of its brief"
                )
            ]
        $ \(fault, code, why) ->
            it (Text.unpack code) $
                inputRefused (BriefNotStored AddedItem (at 4) fault)
                    `shouldRead` (code, why, [addNew])

    describe "a refused take" $ do
        for_ takes $ \(refusal, code, why, commands) ->
            it ("says why, and what leads on: " <> Text.unpack why) $
                takeRefused there (NotTaken refusal) `shouldRead` (code, why, commands)

        it
            "that brings a park is refused outside chief's run, and an add by hand leads on"
            $ takeRefused there BringsPark
                `shouldRead` ( "not_chiefs_run"
                             , "a new item is parked in run there, a take brings its park too, and only chief's own run logs a park: nothing was taken"
                             , [addNew]
                             )

        it "is refused from the run itself, and asks for the other one" $
            takeRefused there OwnRoadmap
                `shouldRead` ( "own_roadmap"
                             , "run there is this run: its items are here already"
                             , ["state roadmap take \"<run>\""]
                             )
  where
    shouldRead :: Refused -> (Text, Text, [Text]) -> Expectation
    refused `shouldRead` expected =
        (refused.code, refused.why, map (.command) (toList refused.fixes))
            `shouldBe` expected

edits :: [(Refusal, Text, Text, [Text])]
edits =
    [
        ( ItemGraph (Work.Unknown lower)
        , "unknown_roadmap_item"
        , "it is not in the roadmap"
        ,
            [ "state roadmap"
            , "state roadmap add lower --brief \"<run>:<seq>\" --role engineer"
            ]
        )
    ,
        ( ItemGraph (Work.Exists lower)
        , "roadmap_item_exists"
        , "the roadmap has an item of that id already"
        , ["state roadmap change lower --brief \"<run>:<seq>\"", addNew]
        )
    ,
        ( ItemGraph (Work.Dropped lower)
        , "roadmap_item_dropped"
        , "it was dropped here, and a dropped id is never used again"
        , [addNew]
        )
    ,
        ( ItemGraph (Work.Cycle (lower :| [upper]))
        , "roadmap_item_cycle"
        , "they would wait for each other in a cycle"
        , ["state roadmap change lower --after \"<id>\""]
        )
    ,
        ( ItemGraph (Work.Cycle (pure lower))
        , "roadmap_item_cycle"
        , "it would wait for itself"
        ,
            [ "state roadmap add lower --brief \"<run>:<seq>\" --role engineer"
            , "state roadmap change lower --after \"<id>\""
            ]
        )
    ,
        ( ItemGraph (Work.Needed lower (upper :| [other]))
        , "roadmap_item_needed"
        , "not dropped: upper, other need it"
        ,
            [ "state roadmap change upper --after \"<id>\" && state roadmap change other --after \"<id>\" && state roadmap drop lower"
            ]
        )
    ,
        ( AlreadyMerged lower
        , "item_merged"
        , "it merged: no edit, drop or start after that"
        , [addNew]
        )
    ,
        ( BaseNotNeeded upper (pure lower)
        , "base_not_needed"
        , "it would start on the branches of lower, which it does not need"
        , ["state roadmap change upper --after \"<id>\""]
        )
    ,
        ( BaseTakenOut upper (pure lower)
        , "base_taken_out"
        , "the start would bring back the code of lower, which was taken out of its branch"
        , ["state roadmap"]
        )
    ,
        ( CodeInBranch upper (lower :| [other])
        , "code_in_branch"
        , "its branch holds the code of lower, other, so it still needs them"
        ,
            [ "state roadmap change upper --took-out lower \"<why>\" && state roadmap change upper --took-out other \"<why>\" --after \"<id>\""
            ]
        )
    ,
        ( BaseMerged upper (pure lower)
        , "base_merged"
        , "the code of lower was in its branch when they merged: it stays there, and so does the need"
        , ["state roadmap change upper --after \"<id>\""]
        )
    ,
        ( NotABase upper lower
        , "not_a_base"
        , "its branch does not hold the code of lower: there is none to take out"
        , ["state roadmap change upper --after \"<id>\""]
        )
    ,
        ( PrOfAnother upper onePr lower
        , "pr_of_another"
        , "https://github.com/acme/widgets/pull/1 is the pull request of lower"
        ,
            [ "state roadmap change upper --pr \"<pr-url>\""
            , "state roadmap change lower --pr \"<pr-url>\""
            ]
        )
    ,
        ( PrClosed lower onePr
        , "pr_closed"
        , "its pull request https://github.com/acme/widgets/pull/1 was closed without a merge"
        , [retryChanged]
        )
    ,
        ( AlreadyStarted lower onePr
        , "item_started"
        , "it was started, and its pull request https://github.com/acme/widgets/pull/1 is open"
        , ["state roadmap drop lower"]
        )
    ,
        ( AlreadyDone lower
        , "item_done"
        , "it is done: there is nothing to park"
        , [addNew]
        )
    ,
        ( UserStepOpen lower loggingIn
        , "user_step_open"
        , "it waits for a step of the user: log in"
        , ["state chief roadmap retry lower --user-did \"<answer>\""]
        )
    ,
        ( FailureOpen lower buildBroke
        , "failure_open"
        , "it is parked as failed: the build broke"
        , [retryChanged <> " && state chief roadmap park lower --needs-user \"<text>\""]
        )
    ,
        ( NoPr lower
        , "no_item_pr"
        , "it has no pull request to leave open"
        , ["state roadmap change lower --pr \"<pr-url>\""]
        )
    ,
        ( NoUserStep lower (Just buildBroke)
        , "no_user_step"
        , "it is parked as failed, not on a step of the user: the build broke"
        , [retryChanged]
        )
    ,
        ( NoUserStep lower Nothing
        , "no_user_step"
        , "it waits for no step of the user"
        , ["state roadmap", retryChanged]
        )
    ,
        ( NotMerged lower
        , "item_not_merged"
        , "no deploy before its merge"
        , ["state chief roadmap deploy lower requested"]
        )
    ,
        ( EndsAtMerge lower
        , "ends_at_merge"
        , "it is done once merged: it has no deploy"
        , ["state roadmap change lower --until live", addNew <> " --until live"]
        )
    ]

takes :: [(TakeRefusal, Text, Text, [Text])]
takes =
    [
        ( StartedThere (lower :| [upper])
        , "started_there"
        , "run there started, merged or left open lower, upper: they are that run's to finish, so nothing was taken"
        , [resumeThere, addNew]
        )
    ,
        ( NotAdded (ItemGraph (Work.Exists lower))
        , "roadmap_item_exists"
        , "the roadmap has an item of that id already, so nothing was taken"
        , [resumeThere, addNew]
        )
    ,
        ( NotAdded (ItemGraph (Work.Dropped lower))
        , "roadmap_item_dropped"
        , "it was dropped here, and a dropped id is never used again, so nothing was taken"
        , [resumeThere, addNew]
        )
    ,
        ( NotAdded (PrOfAnother upper onePr lower)
        , "pr_of_another"
        , "https://github.com/acme/widgets/pull/1 is the pull request of lower, so nothing was taken"
        , ["state roadmap change lower --pr \"<pr-url>\""]
        )
    ]

there :: RunId
there = runId "there"

addNew, retryChanged, resumeThere :: Text
addNew = "state roadmap add \"<id>\" --brief \"<run>:<seq>\" --role engineer"
retryChanged = "state chief roadmap retry lower --changed \"<why>\""
resumeThere = "state init --resume there"
