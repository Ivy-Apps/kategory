module Processes.Handover.Logic.TitleSpec (spec) where

import Data.Foldable (for_)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (Day, fromGregorian)
import Hedgehog (Gen, assert, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Handover.Logic.Relay (maxRestarts)
import Processes.Handover.Logic.Title
import Shared.Stored.FlowName (FlowName (..), flowText)
import Shared.Stored.StepArtifact (
    Branch (..),
    Repo (..),
    nonBlankText,
    shellPath,
    shellPathText,
 )
import Shared.Stored.Text (OneLine)
import Shared.Testlib.Spelled (oneLine, runId)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "Processes.Handover.Logic.Title" $ do
    describe "parseTitle"
        $ for_
            [ ("fix - the; parser", True)
            , ("-p", False)
            , ("fix it;", False)
            , (" ", False)
            , ("a\nb", False)
            ]
        $ \(raw, taken) ->
            it ((if taken then "takes " else "refuses ") <> show raw) $
                isJust (parseTitle raw) `shouldBe` taken

    describe "sessionTitle" $ do
        for_ titles $ \(what, flow, notes, repoName, title) ->
            it what $
                titleOf flow notes repoName christmasEve 2 `shouldBe` title

        for_
            [ ("by its restart and day", christmasEve, 4, "👑 Chief · restart 4 · Dec 24")
            ,
                ( "with no zero before a one-digit day"
                , fromGregorian 2027 1 5
                , 12
                , "👑 Chief · restart 12 · Jan 5"
                )
            ]
            $ \(what, day, restart, title) ->
                it ("titles chief " <> what) $
                    titleOf FleetFlow "/tmp/fleet-o-r-relay-title" (Just "r") day restart
                        `shouldBe` title

        it "titles chief alike whatever its notes dir and repo" . hedgehog $ do
            day <- forAll genDay
            restart <- forAll genRestart
            notes <- forAll genNotesPath
            repoName <- forAll (Gen.maybe genNamePart)
            titleOf FleetFlow notes repoName day restart
                === titleOf FleetFlow "/tmp/fleet-o-r-s" (Just "r") day restart

        it "titles every other flow alike whatever the day" . hedgehog $ do
            flow <- forAll (Gen.filter (/= FleetFlow) Gen.enumBounded)
            notes <- forAll genNotesPath
            repoName <- forAll (Gen.maybe genNamePart)
            restart <- forAll genRestart
            day <- forAll genDay
            other <- forAll genDay
            titleOf flow notes repoName day restart
                === titleOf flow notes repoName other restart

        it
            "titles any notes path in one line that names the restart and reads as no option"
            . hedgehog
            $ do
                flow <- forAll Gen.enumBounded
                notes <- forAll genNotesPath
                repoName <- forAll (Gen.maybe genNamePart)
                day <- forAll genDay
                restart <- forAll genRestart
                let title = titleOf flow notes repoName day restart
                cover 5 "a leading dash" ("/-" `Text.isInfixOf` Text.pack notes)
                isJust (parseTitle title) === True
                assert (("restart " <> Text.pack (show restart)) `Text.isInfixOf` title)

        it "titles a notes dir named <flow>-<owner>-<repo>-<slug> by its slug"
            . hedgehog
            $ do
                flow <- forAll (Gen.filter (`notElem` [TenXFlow, FleetFlow]) Gen.enumBounded)
                repoName <- forAll genNamePart
                let namesRepo owner = ("-" <> repoName <> "-") `Text.isInfixOf` (owner <> "-" <> repoName)
                owner <- forAll (Gen.filter (not . namesRepo) genNamePart)
                slug <- forAll genSlug
                let notes = "/tmp/" <> Text.intercalate "-" [flowText flow, owner, repoName, slug]
                titleOf flow (Text.unpack notes) (Just repoName) christmasEve 3
                    === slug <> " · restart 3"

        for_
            [ ("drops a recorded title's leading dashes", "--fix it", "fix it · restart 2")
            , ("keeps the slug over an empty recorded title", "", "relay-title · restart 2")
            , ("keeps the slug over a blank recorded title", " ", "relay-title · restart 2")
            ,
                ( "keeps the slug over a recorded title of dashes"
                , "-- "
                , "relay-title · restart 2"
                )
            ]
            $ \(what, recorded, title) ->
                it what $
                    titledOf
                        (Just (oneLine recorded))
                        EngineerFlow
                        "/tmp/engineer-o-r-relay-title"
                        (Just "r")
                        christmasEve
                        2
                        `shouldBe` title

        it "titles a run by its recorded title, whatever its notes dir and repo"
            . hedgehog
            $ do
                flow <- forAll (Gen.filter (`notElem` [TenXFlow, FleetFlow]) Gen.enumBounded)
                recorded <- forAll genRecorded
                notes <- forAll genNotesPath
                repoName <- forAll (Gen.maybe genNamePart)
                titledOf (Just (oneLine recorded)) flow notes repoName christmasEve 3
                    === recorded <> " · restart 3"

        it "titles chief and a 10x alike whatever title is recorded" . hedgehog $ do
            flow <- forAll (Gen.element [TenXFlow, FleetFlow])
            recorded <- forAll genRecorded
            notes <- forAll genNotesPath
            titledOf (Just (oneLine recorded)) flow notes Nothing christmasEve 3
                === titleOf flow notes Nothing christmasEve 3

        it "titles the dir engineerDir names by its branch and suffix" . hedgehog $ do
            owner <- forAll genWord
            repoName <- forAll genWord
            parts <- forAll (Gen.list (Range.linear 1 3) genSlug)
            suffix <- forAll (Gen.element ["", "-r2", "-0a1b2c3d"])
            let branch = Branch (Text.intercalate "/" parts)
                dir = engineerDir suffix branch (Repo owner repoName)
            cover 5 "a slash in the branch" (length parts > 1)
            titleOf EngineerFlow (dropTrailing dir) (Just repoName) christmasEve 3
                === Text.intercalate "-" parts <> suffix <> " · restart 3"

        it
            "titles a 10x folder by its slug, its date last, whichever end the date is at"
            . hedgehog
            $ do
                slug <- forAll genSlug
                date <- Text.pack . show <$> forAll genDay
                for_ [slug <> "-" <> date, date <> "-" <> slug] $ \folder ->
                    titleOf TenXFlow ("/home/u/.10x/" <> Text.unpack folder) Nothing christmasEve 3
                        === slug <> " · restart 3 · " <> date

-- | A dir as init logs it, with no slash at its end.
dropTrailing :: Text -> FilePath
dropTrailing = Text.unpack . Text.dropWhileEnd (== '/')

-- | 'titledOf' a run with no recorded title.
titleOf :: FlowName -> FilePath -> Maybe Text -> Day -> Natural -> Text
titleOf = titledOf Nothing

{- | The title of run @0a1b2c3d@, which it falls back to, with this recorded
title, on this day at this restart.
-}
titledOf ::
    Maybe OneLine -> FlowName -> FilePath -> Maybe Text -> Day -> Natural -> Text
titledOf recorded flow notes repoName day =
    nonBlankText
        . titleText
        . sessionTitle flow recorded notes repoName (runId "0a1b2c3d") day

christmasEve :: Day
christmasEve = fromGregorian 2026 12 24

genRestart :: Gen Natural
genRestart = Gen.integral (Range.linear 1 maxRestarts)

-- | What a notes dir's name gives: the case, flow, notes, repo name and title.
titles :: [(String, FlowName, FilePath, Maybe Text, Text)]
titles =
    [
        ( "titles an engineer by its slug"
        , EngineerFlow
        , "/tmp/engineer-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles an architect by its slug"
        , ArchitectFlow
        , "/tmp/architect-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles an upgrader by its slug"
        , UpgraderFlow
        , "/tmp/upgrader-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles a review by its slug"
        , ReviewFlow
        , "/tmp/review-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "titles a PR review by its slug"
        , PrReviewFlow
        , "/tmp/pr-review-o-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "puts a 10x's date last"
        , TenXFlow
        , "/home/u/.10x/run-state-2026-12-17"
        , Nothing
        , "run-state · restart 2 · 2026-12-17"
        )
    ,
        ( "puts an old 10x folder's leading date last"
        , TenXFlow
        , "/home/u/.10x/2026-12-17-run-state"
        , Nothing
        , "run-state · restart 2 · 2026-12-17"
        )
    ,
        ( "titles a 10x folder with no date by its name"
        , TenXFlow
        , "/home/u/.10x/run-state"
        , Nothing
        , "run-state · restart 2"
        )
    ,
        ( "keeps a 10x slug that starts with the flow"
        , TenXFlow
        , "/home/u/.10x/10x-run-state-2026-12-17"
        , Nothing
        , "10x-run-state · restart 2 · 2026-12-17"
        )
    ,
        ( "keeps no date of a 10x folder that ends in none on the calendar"
        , TenXFlow
        , "/home/u/.10x/run-state-2026-02-30"
        , Nothing
        , "run-state-2026-02-30 · restart 2"
        )
    ,
        ( "keeps a date in an engineer's slug"
        , EngineerFlow
        , "/tmp/engineer-o-r-bump-2026-12-17"
        , Just "r"
        , "bump-2026-12-17 · restart 2"
        )
    ,
        ( "drops only the flow with no repo"
        , ArchitectFlow
        , "/tmp/architect-relay-title"
        , Nothing
        , "relay-title · restart 2"
        )
    ,
        ( "drops an owner that is not the repo's"
        , EngineerFlow
        , "/tmp/engineer-some-fork-r-relay-title"
        , Just "r"
        , "relay-title · restart 2"
        )
    ,
        ( "falls back to the run id with no slug left"
        , EngineerFlow
        , "/tmp/engineer-o-r-"
        , Just "r"
        , "0a1b2c3d · restart 2"
        )
    ,
        ( "drops a slug's leading dashes"
        , EngineerFlow
        , "/tmp/engineer-o-r---resume"
        , Just "r"
        , "resume · restart 2"
        )
    ]

-- | A notes path @state init@ accepts.
genNotesPath :: Gen FilePath
genNotesPath =
    Gen.mapMaybe
        (fmap shellPathText . shellPath . ('/' :))
        (Gen.string (Range.linear 0 40) (Gen.element ("ab9-._/@+" :: String)))

-- | A recorded title's words, with no dash before them: any marks a shell or tmux reads may follow.
genRecorded :: Gen Text
genRecorded =
    Text.cons
        <$> Gen.alphaNum
        <*> Gen.text (Range.linear 0 40) (Gen.element ("ab9 -;·#$'\"" :: String))

-- | An owner's or a repo's name.
genNamePart :: Gen Text
genNamePart = Text.intercalate "-" <$> Gen.list (Range.linear 1 3) genWord

-- | A slug with no leading dash and no date at an end.
genSlug :: Gen Text
genSlug = Text.intercalate "-" <$> Gen.list (Range.linear 1 4) genWord

-- | Letters first, so no word is part of a date.
genWord :: Gen Text
genWord = Text.cons <$> Gen.lower <*> Gen.text (Range.linear 0 5) Gen.alphaNum

genDay :: Gen Day
genDay =
    fromGregorian
        <$> Gen.integral (Range.linear 2020 2099)
        <*> Gen.int (Range.linear 1 12)
        <*> Gen.int (Range.linear 1 31)
