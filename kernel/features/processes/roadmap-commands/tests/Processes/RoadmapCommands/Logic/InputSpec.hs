module Processes.RoadmapCommands.Logic.InputSpec (spec) where

import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Api
import Facts.Roadmap.Testlib.Fixtures (at, decided, itemId, itemOf)
import Hedgehog (Gen, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.RoadmapCommands.Logic.Input
import Shared.Repaired (Repaired (..), repairLine)
import Shared.Stored.Id (eventRefText)
import Shared.Stored.StepArtifact (PrAddress (..), prUrl, repoText, urlText)
import Shared.Stored.Words (tshow)
import Shared.Testlib.TaskGen (genRepo)
import Test.Hspec (Spec, describe, it, shouldBe, shouldMatchList)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the flags of the roadmap's commands" $ do
    describe "the accepted forms" $ do
        for_ acceptedForms $ \row ->
            it (Text.unpack (inputText row.flag) <> " " <> show (toList row.given)) $
                (fst <$> reading row.flag row.given) `shouldBe` Right row.form

        it "name every flag" $
            [flag | flag <- [minBound ..], flag `elem` map (.flag) acceptedForms]
                `shouldBe` [minBound ..]

    describe "a canonical form reads as itself, with no repair" $
        for_ [minBound ..] $ \flag ->
            it (show flag) $ hedgehog $ do
                text <- forAll (genCanonical flag)

                reading flag (pure text) === Right (text, Nothing)

    it "says what it read a repaired form as" $
        reading RoleFlag (pure "10x")
            `shouldBe` Right ("10x-engineer", Just "read --role 10x as 10x-engineer")

    it "reads the other names of a role in any letter case" $
        (fst <$> reading RoleFlag (pure "TenX-Engineer"))
            `shouldBe` Right "10x-engineer"

    it "takes an exact name before one in another letter case" $
        reading ItemName (pure "app") `shouldBe` Right ("app", Nothing)

    it "still reads the name of a dropped item" $
        reading TookOutFlag (pure "Gone")
            `shouldBe` Right ("gone", Just "read --took-out Gone as gone")

    describe "refuses" $ do
        for_
            [ ("an item the roadmap never had", ItemName, "c", UnknownItem ItemName "c")
            , ("an unknown item among the needs", AfterFlag, "a,c", UnknownItem AfterFlag "c")
            , ("none beside other needs", AfterFlag, "none,a", UnknownItem AfterFlag "none")
            , ("needs after none", AfterFlag, "none;a", UnknownItem AfterFlag "none;a")
            ,
                ( "needs after none and a space"
                , AfterFlag
                , "None. a"
                , UnknownItem AfterFlag "None."
                )
            , ("needs that name nothing", AfterFlag, " , ", UnknownItem AfterFlag "")
            , ("a role nobody has", RoleFlag, "reviewer", NotAForm RoleFlag "reviewer")
            , ("an end it does not know", UntilFlag, "later", NotAForm UntilFlag "later")
            , ("a pull request as an issue", IssueFlag, onePull, NotAForm IssueFlag onePull)
            , ("an issue as a pull request", PrFlag, oneIssue, NotAForm PrFlag oneIssue)
            , ("another host", PrFlag, elsewhere, NotAForm PrFlag elsewhere)
            ,
                ( "a brief that is no stored line"
                , BriefFlag
                , "brief.md"
                , NotAForm BriefFlag "brief.md"
                )
            ]
            $ \(name, flag, given, refusal) ->
                it name $ reading flag (pure given) `shouldBe` Left refusal

        it "a name that fits two items but for its letter case, and names both" $
            case readItem roadmap "APP" of
                Left (SeveralItems ItemName "APP" matches) ->
                    toList matches `shouldMatchList` [itemId "App", itemId "app"]
                read' -> fail (show read')

        for_ ["two words", "none", ""] $ \given ->
            it ("the new item id " <> show given) $
                case readNewItem given of
                    Left (BadNewItem refused _) -> refused `shouldBe` given
                    read' -> fail (show read')
  where
    onePull = "https://github.com/o/r/pull/1"
    oneIssue = "https://github.com/o/r/issues/1"
    elsewhere = "https://example.com/o/r/pull/1"

-- | What the flag's reader makes of these texts: the value as we write it, and its repair line.
reading :: Input -> NonEmpty Text -> Either InputRefusal (Text, Maybe Text)
reading flag texts@(text :| _) = case flag of
    ItemName -> written itemIdText <$> readItem roadmap text
    NewItemName -> written itemIdText <$> readNewItem text
    TookOutFlag -> written itemIdText <$> readTookOut roadmap text
    AfterFlag -> written needsText <$> readAfter roadmap texts
    RoleFlag -> written roleText <$> readRole text
    UntilFlag -> written untilText <$> readUntil text
    IssueFlag -> written urlText <$> readIssue text
    PrFlag -> written (urlText . prUrl) <$> readPr text
    BriefFlag -> written eventRefText <$> readBrief text

written :: (a -> Text) -> Repaired a -> (Text, Maybe Text)
written toText read' = (toText read'.value, repairLine <$> read'.repair)

needsText :: Set ItemId -> Text
needsText needs = case toList needs of
    [] -> "none"
    ids -> Text.intercalate "," (map itemIdText ids)

genCanonical :: Input -> Gen Text
genCanonical = \case
    ItemName -> genKnown
    NewItemName -> Gen.element ["search", "Ci-speed", "h\228ndover"]
    TookOutFlag -> genKnown
    AfterFlag -> Gen.element ["none", "a", "a,b", "App,a,app,b"]
    RoleFlag -> roleText <$> Gen.enumBounded
    UntilFlag -> untilText <$> Gen.enumBounded
    IssueFlag -> do
        pr <- genPr
        pure
            ("https://github.com/" <> repoText pr.repo <> "/issues/" <> tshow pr.number)
    PrFlag -> urlText . prUrl <$> genPr
    BriefFlag -> eventRefText . at <$> Gen.integral (Range.linear 0 1000)
  where
    genKnown = Gen.element ["a", "b", "app", "App", "gone"]
    genPr = PrAddress <$> genRepo <*> Gen.integral (Range.linear 1 1000)

roadmap :: Roadmap
roadmap =
    either (error . show) id . decided $
        map (ItemAdded . itemOf . itemId) ["a", "b", "app", "App", "gone"]
            <> [ItemDropped (itemId "gone")]
