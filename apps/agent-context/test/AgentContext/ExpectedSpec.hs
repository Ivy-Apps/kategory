module AgentContext.ExpectedSpec (spec) where

import AgentContext.Canonical (sourceDir)
import AgentContext.Client (Client (..))
import AgentContext.Expected
import AgentContext.Lock (Flavor (..), Key (..))
import AgentContext.Manifest (
    Holds (..),
    Install (..),
    Installed (..),
    Manifest (..),
 )
import AgentContext.Testlib (name)
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "nameProblems" $ do
        it "names each installed name with no capture, unless notCaptured has it" $
            hedgehog $ do
                lost <- forAll (Gen.subsequence names)
                excused <- forAll (Gen.subsequence lost)
                let captured = filter (`notElem` lost) names
                    unexcused = filter (`notElem` excused) lost
                cover 20 "some excused, some not" $
                    not (null excused) && not (null unexcused)
                problems
                    [("claude-ts", AllNames), ("claude", only excused)]
                    []
                    [("claude", "lead/plain" : captured)]
                    === map (NoCapture (Flavor "claude") . name) unexcused

        it "asks nothing of the other client's flavors" $
            problems [] [] [("oc", ["role/r"])] `shouldBe` []

        for_
            [
                ( "a flavor with no capture at all, once"
                , []
                , []
                , [NoCaptureOf (Flavor "claude-ts")]
                )
            ,
                ( "a flavor said to have no capture that has one"
                , [("claude-ts", AllNames), ("claude", AllNames)]
                , []
                , [StaleFlavor (Flavor "claude") IsCaptured]
                )
            ,
                ( "a flavor of notCaptured that is not there"
                , [("claude-ts", AllNames), ("gone", AllNames)]
                , []
                , [StaleFlavor (Flavor "gone") NotThere]
                )
            ,
                ( "a flavor of notCaptured that is the other client's"
                , [("claude-ts", AllNames), ("oc", only [])]
                , []
                , [StaleFlavor (Flavor "oc") NotThere]
                )
            ,
                ( "a name of notCaptured the flavor does not install"
                , [("claude-ts", AllNames), ("claude", only ["role/away"])]
                , []
                , [StaleName (Flavor "claude") (name "role/away") NotThere]
                )
            ,
                ( "a name of notCaptured that has a capture"
                , [("claude-ts", AllNames), ("claude", only ["role/r"])]
                , []
                , [StaleName (Flavor "claude") (name "role/r") IsCaptured]
                )
            ,
                ( "a deviation of a name no captured flavor has"
                , [("claude-ts", AllNames)]
                , ["role/r", "role/away"]
                , [StaleDeviation (name "role/away")]
                )
            ]
            $ \(what, notCaptured, deviations, expected) ->
                it ("finds " <> what) $
                    problems notCaptured deviations [("claude", "lead/plain" : names)]
                        `shouldBe` expected

        it "names a lost name once, though it has a deviation" $
            problems
                [("claude-ts", AllNames)]
                ["role/r"]
                [("claude", "lead/plain" : filter (/= "role/r") names)]
                `shouldBe` [NoCapture (Flavor "claude") (name "role/r")]

    describe "parse" $ do
        it "reads the expected data" $
            parse
                "{\"notCaptured\": {\"a\": \"all\", \"b\": [\"skill/qa\"]},\
                \ \"deviations\": {\"lead/r\": {\"receives\": [\"role/r\", \"lead/plain\"],\
                \ \"lacks\": [\"qa/SKILL.md\"]}}}"
                `shouldBe` Right
                    Expected
                        { notCaptured =
                            Map.fromList
                                [(Flavor "a", AllNames), (Flavor "b", only ["skill/qa"])]
                        , deviations =
                            Map.singleton
                                (name "lead/r")
                                Deviation
                                    { receives = [name "role/r", name "lead/plain"]
                                    , lacks = Set.singleton (Key "qa/SKILL.md")
                                    }
                        }

        for_
            [
                ( "another word than all"
                , "{\"notCaptured\": {\"a\": \"some\"}, \"deviations\": {}}"
                )
            , ("no name", "{\"notCaptured\": {\"a\": [\"qa\"]}, \"deviations\": {}}")
            , ("no deviations", "{\"notCaptured\": {}}")
            ]
            $ \(what, bytes) ->
                it ("refuses " <> what) $ parse bytes `shouldSatisfy` isLeft

-- | What the two Claude Code flavors install beside @lead/plain@, sorted.
names :: [Text]
names = ["lead/r", "role/r", "role/s", "skill/qa"]

only :: [Text] -> Uncaptured
only = Only . Set.fromList . map name

problems :: [(Text, Uncaptured)] -> [Text] -> [(Text, [Text])] -> [Problem]
problems notCaptured deviations captured =
    nameProblems
        Expected
            { notCaptured = byFlavor notCaptured
            , deviations =
                Map.fromList
                    [(name who, Deviation {receives = [], lacks = Set.empty}) | who <- deviations]
            }
        manifest
        (byFlavor (map (fmap (Set.fromList . map name)) captured))

byFlavor :: [(Text, a)] -> Map Flavor a
byFlavor = Map.mapKeys Flavor . Map.fromList

-- | @lead/r@ has no file of its own: the lead and the role make it.
manifest :: Manifest Text
manifest =
    Manifest
        { texts = Map.empty
        , contexts =
            Map.fromList [(name who, []) | who <- ["lead/plain", "role/away"] <> names]
        , installed =
            byFlavor
                [ ("claude", install ClaudeCode ["lead/plain", "role/r", "role/s", "skill/qa"])
                , ("claude-ts", install ClaudeCode ["lead/plain", "role/r", "role/s", "skill/qa"])
                , ("oc", install OpenCode ["role/r"])
                ]
        }
  where
    install client files =
        Install
            { configDir = sourceDir
            , everyAgent = []
            , client
            , files = map installed files
            }
    installed who =
        Installed {path = Text.unpack who, holds = InContext (name who), file = ""}
