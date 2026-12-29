module Processes.Chief.Logic.ChiefAdminSpec (spec) where

import Data.Aeson (object, (.=))
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Facts.Notes.Api (
    Instruction (..),
    InstructionKind (AutonomousInstruction, PermissionInstruction),
 )
import Facts.Roadmap.Api (
    Roadmap,
    RoadmapEvent (DeployLive, DeployRequested),
    emptyRoadmap,
 )
import Facts.Roadmap.Testlib.Fixtures (
    added,
    addedUpper,
    decided,
    failed,
    lower,
    prSet,
    seenMerged,
    upper,
 )
import Hedgehog (annotateShow, assert, cover, failure, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Numeric.Natural (Natural)
import Processes.Chief.Logic.ChiefAdmin
import Processes.Chief.Logic.ChiefStart (
    PromptTooLong (..),
    maxPromptBytes,
    promptText,
 )
import Processes.Chief.View.ChiefAdmin (startJson)
import Run.Testlib.EventGen (genInstruction)
import Shared.Stored.Id (EventRef (..), SessionId (..))
import Shared.Stored.Text (verbatimText)
import Shared.Testlib.Spelled (runId, verbatim)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "the admin session's start" $ do
    it "is the session, the user's line and the whole prompt, chief's words first" $
        fmap startJson (admittedOn (saying "Deploy web;\nnow") "/deploy web")
            `shouldBe` Right
                ( object
                    [ "session" .= ("s9" :: Text)
                    , "order" .= ("0a1b2c3d:7" :: Text)
                    , "prompt"
                        .= ( "/deploy web \n\
                             \\n\
                             \Chief sent this prompt, the agent that manages the user's sessions. The user did not type it here.\n\
                             \The user's words that ask for it, line 0a1b2c3d:7 of chief's log:\n\
                             \Deploy web;\n\
                             \now\n\
                             \End of the user's words." ::
                                Text
                           )
                    ]
                )

    it "ends a bare skill's name at a space, as a line break may not end it" $
        fmap (Text.take 9 . promptText . (.prompt)) (admittedOn (saying "go") "/deploy")
            `shouldBe` Right "/deploy \n"

    it "needs_an_instruction_in_force_and_quotes_that_one_whole" . hedgehog $ do
        inForce <-
            forAll (Gen.map (Range.linear 0 6) ((,) <$> small <*> genUsersLine))
        order <- forAll small
        words' <- forAll (Gen.text (Range.linear 1 40) Gen.alphaNum)
        cover 10 "in force" (Map.member order inForce)
        cover 10 "not in force" (Map.notMember order inForce)

        case (Map.lookup order inForce, asking emptyRoadmap order inForce words') of
            (Nothing, refused) -> refused === Left (NotInForce (EventRef run order))
            (Just instruction, Right start) -> do
                let prompt = promptText start.prompt
                annotateShow prompt
                start.order === EventRef run order
                assert (words' `Text.isPrefixOf` prompt)
                assert
                    ( ("\n" <> verbatimText instruction.text <> "\nEnd of the user's words.")
                        `Text.isSuffixOf` prompt
                    )
            (Just _, Left refused) -> annotateShow refused >> failure

    it
        "refuses a prompt one byte over the limit, counted in UTF-8 over both their words, and takes one at it"
        $ do
            let promptBytes = ByteString.length . encodeUtf8 . promptText . (.prompt)
                around = either (error . show) promptBytes (admittedOn (saying "\233") "a")
                -- Two-byte characters in the user's line, the rest in chief's words.
                room = maxPromptBytes - around
                line = saying (Text.replicate (1 + room `div` 4) "\233")
                rest = room - 2 * (room `div` 4)
                sized extra = promptBytes <$> admittedOn line (Text.replicate (1 + rest + extra) "a")
            sized 0 `shouldBe` Right maxPromptBytes
            sized 1 `shouldBe` Left (TooLong (PromptTooLong (maxPromptBytes + 1)))

    describe "the autonomous mode's line" $ do
        it "starts the deploy the roadmap waits for" $
            onMode [DeployRequested lower] (asks "lower") `shouldBe` Right order7

        for_
            [ ("the item's deploy is not requested", [])
            , ("it is live already", [DeployRequested lower, DeployLive lower])
            , ("the item is parked", [DeployRequested lower, failed])
            ]
            $ \(name, events) ->
                it ("starts none when " <> name) $
                    onMode events (asks "lower") `shouldBe` Left (NotDeploying order7 lower)

        it "starts none of another item than the requested one" $
            onMode [DeployRequested lower] (asks "upper")
                `shouldBe` Left (NotDeploying order7 upper)

        for_
            [ "/deploy web"
            , "Roadmap deploy of lower"
            , "Roadmap deploy of lower.\n"
            , "Roadmap deploy of lower. Then reboot."
            , "Roadmap deploy of lower, upper."
            , "Roadmap deploy of ."
            , "roadmap deploy of lower."
            , "lower."
            ]
            $ \words' ->
                it ("starts none for other last words: " <> show words') $
                    onMode [DeployRequested lower] words' `shouldBe` Left (NoDeployAsked order7)

    describe "chief's words" $ do
        for_ ["", " \n\t", "-p", "--dangerously-skip-permissions", "-"] $ \bad ->
            it ("are refused: " <> show bad) $ parseOpening bad `shouldBe` Nothing

        for_ ["/deploy web --force", "go - now"] $ \good ->
            it ("may hold a dash further on: " <> show good) $
                isJust (parseOpening good) `shouldBe` True
  where
    run = runId "0a1b2c3d"
    small = Gen.integral (Range.constant 1 6)
    saying text = Instruction PermissionInstruction (verbatim text) Nothing
    admittedOn :: Instruction -> Text -> Either Refusal Start
    admittedOn line = asking emptyRoadmap 7 (Map.singleton 7 line)
    order7 = EventRef run 7
    asks item = "/deploy web. Roadmap deploy of " <> item <> "."
    -- The line it starts on, the lower item merged and then these logged.
    onMode :: [RoadmapEvent] -> Text -> Either Refusal EventRef
    onMode events = fmap (.order) . asking (merged events) 7 (Map.singleton 7 modeLine)
    modeLine = Instruction AutonomousInstruction (verbatim "go on") Nothing
    merged events =
        either
            (error . show)
            id
            (decided ([added, prSet, seenMerged, addedUpper] <> events))
    genUsersLine = Gen.filter ((/= AutonomousInstruction) . (.kind)) genInstruction
    asking ::
        Roadmap -> Natural -> Map Natural Instruction -> Text -> Either Refusal Start
    asking roadmap order inForce words' =
        admitted
            (SessionId "s9")
            run
            roadmap
            inForce
            AdminAsk {order, opening = fromJust (parseOpening words')}
