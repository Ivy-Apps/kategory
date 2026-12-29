module Processes.RoadmapCommands.Logic.TypedSpec (spec) where

import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set qualified as Set
import Data.Text (Text)
import Facts.Roadmap.Api hiding (Item (..))
import Facts.Roadmap.Api qualified as Item (Item (..))
import Facts.Roadmap.Testlib.Fixtures
import Processes.RoadmapCommands.Logic.Edit (EditRefusal (..))
import Processes.RoadmapCommands.Logic.Input
import Processes.RoadmapCommands.Logic.Typed
import Shared.Repaired (repairLine)
import Shared.Stored.Id (eventRefText)
import Shared.Stored.StepArtifact (Url (..), prUrl, urlText)
import Shared.Stored.Words (tshow)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "a typed edit of the roadmap" $ do
    describe "an add" $ do
        it "ends at the merge and needs nothing, unless its flags say so" $
            edited (TypedAdd "other" brief "engineer" bare)
                `shouldBe` ( []
                           , Right
                                (pure (ItemAdded (itemOf other) {Item.until = UntilMerged, Item.brief = at 7}))
                           )

        it "takes every need its flags name together" $
            edited
                ( TypedAdd
                    "other"
                    brief
                    "engineer"
                    (TypedFlags [] ["lower", "upper"] (Just "live"))
                )
                `shouldBe` ( []
                           , Right
                                (pure (ItemAdded (itemWith Engineer [lower, upper] other) {Item.brief = at 7}))
                           )

    describe "stores each issue its flags name once, in their order" $ do
        let flags = TypedFlags [issue 2, issue 1, issue 2 <> "/"] [] Nothing
            stored = [Url (issue 2), Url (issue 1)]
            repaired = ["read --issue " <> issue 2 <> "/ as " <> issue 2]

        it "on an add" $
            edited (TypedAdd "other" brief "engineer" flags)
                `shouldBe` ( repaired
                           , Right . pure . ItemAdded $
                                (itemOf other)
                                    { Item.until = UntilMerged
                                    , Item.brief = at 7
                                    , Item.issues = stored
                                    }
                           )

        it "on a change" $
            edited (change flags noOther)
                `shouldBe` ( repaired
                           , Right . pure $
                                ItemChanged upper (Change (Just stored) Nothing Nothing Nothing Nothing)
                           )

    it "logs a change's code out first, and its move last" $
        edited
            ( TypedChange
                "upper"
                Nothing
                Nothing
                (TypedFlags [] ["none"] Nothing)
                (ChangeOnly (Just pr) (Just ("lower", "rebased")) True)
            )
            `shouldBe` ( []
                       , Right $
                            takenOut
                                :| [ ItemChanged upper (Change Nothing Nothing Nothing (Just Set.empty) Nothing)
                                   , ItemPrSet upper onePr
                                   , ItemMovedFirst upper
                                   ]
                       )

    it "tells each repair, in the order the flags are read" $
        edited (TypedChange "UPPER" Nothing (Just "10x") bare noOther)
            `shouldBe` ( ["read <item> UPPER as upper", "read --role 10x as 10x-engineer"]
                       , Right
                            ( pure
                                (ItemChanged upper (Change Nothing Nothing (Just TenXEngineer) Nothing Nothing))
                            )
                       )

    describe "refused, it makes no event" $ do
        it "and tells the repairs made until then" $
            edited (TypedChange "UPPER" Nothing (Just "boss") bare noOther)
                `shouldBe` (["read <item> UPPER as upper"], Left (NotRead (NotAForm RoleFlag "boss")))

        for_
            [
                ( "where the code's way out is blank"
                , change bare (ChangeOnly Nothing (Just ("lower", " ")) False)
                , NotRead BlankWhy
                )
            , ("where no flag is given", change bare noOther, NotMade (NothingToChange upper))
            ,
                ( "for a drop of no item"
                , TypedDrop "nope"
                , NotRead (UnknownItem ItemName "nope")
                )
            ]
            $ \(name, edit, stop) -> it name $ edited edit `shouldBe` ([], Left stop)

    it "reads the item of chief's act as an edit reads it" $
        first
            (map repairLine)
            ( actEvent
                mempty
                roadmap
                "UPPER"
                (Deploys WentLive)
            )
            `shouldBe` (["read <item> UPPER as upper"], Right (DeployLive upper))

    it "logs a take's adds first, in their order, then its parks" $
        takeEvents
            Taken
                { adds = [itemOf lower, itemOf other]
                , parks = [(lower, userStep), (other, failure)]
                , differences = []
                }
            `shouldBe` [ ItemAdded (itemOf lower)
                       , ItemAdded (itemOf other)
                       , ItemParked lower userStep
                       , ItemParked other failure
                       ]

    it "names its brief before the roadmap is at hand" $
        map
            typedBrief
            [ TypedAdd "other" (" " <> brief <> " ") "engineer" bare
            , TypedAdd "other" "brief.md" "engineer" bare
            , change bare noOther
            , TypedChange "upper" (Just brief) Nothing bare noOther
            , TypedDrop "lower"
            ]
            `shouldBe` [Just (at 7), Nothing, Nothing, Just (at 7), Nothing]

    for_
        [
            ( "an add"
            , TypedAdd "other" brief "engineer" bare
            , BriefNotStored AddedItem (at 7) AtUrl
            )
        ,
            ( "a change"
            , TypedChange "UPPER" (Just brief) Nothing bare noOther
            , BriefNotStored (ChangedItem upper) (at 7) AtUrl
            )
        ]
        $ \(name, edit, refusal) ->
            it ("refuses a brief at a URL as that of " <> name) $
                briefNotStored roadmap edit (at 7) AtUrl `shouldBe` refusal
  where
    edited edit = first (map repairLine) (editEvents roadmap edit)
    roadmap = either (error . show) id (decided stacked)
    change = TypedChange "upper" Nothing Nothing
    bare = TypedFlags [] [] Nothing
    noOther = ChangeOnly Nothing Nothing False
    brief = eventRefText (at 7) :: Text
    pr = urlText (prUrl onePr)
    issue number = "https://github.com/acme/widgets/issues/" <> tshow (number :: Int)
