module Processes.Evals.View.BaselineSpec (spec) where

import Data.Char (isSpace)
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api
import Processes.Evals.Testlib.RunGen (genRun)
import Shared.Stored.StepArtifact (Sha (..))
import Shared.Stored.Words (tshow)
import Shared.Testlib.Golden (golden)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = do
    describe "encodeRun" $ do
        it "writes the document a baseline is" $
            golden "evals/run.json" (encodeRun mixedRun)

        it "reads back as the same run, whatever its names hold" . hedgehog $ do
            run <- forAll (genRun >>= renamed)
            let text = encodeRun run
            cover 50 "a name needs an escape" ("\\" `Text.isInfixOf` text)

            decodeRun text === Right run

        it "gives each case a line of its own, whatever its names hold" . hedgehog $ do
            run <- forAll (genRun >>= renamed)

            let caseLines = filter ("    {\"id\":" `Text.isPrefixOf`) (Text.lines (encodeRun run))
            length caseLines === Map.size run.cases

    describe "decodeRun" $ do
        it "refuses a text that is no JSON" $
            why "{" `shouldSatisfy` (/= "")

        it "refuses a run with no cases" $
            refusal [] `shouldBe` Left NoCases

        it "refuses a case with no trial" $
            refusal [firstCall 0 0 0] `shouldBe` Left (NoTrial spawn)

        it "refuses a negative count, and says where it is" $
            why (documentOf ["{\"id\":\"spawn\",\"pass\":1,\"fail\":-1,\"error\":0}"])
                `shouldSatisfy` ("$.cases[0].fail" `Text.isInfixOf`)

        it "refuses a case that is there twice" $
            refusal [firstCall 1 0 0, firstCall 2 0 0] `shouldBe` Left (RepeatedCase spawn)

        it "refuses a commit that is no full sha" $
            why (Text.replace commit "1a2b3c4" (documentOf [firstCall 1 0 0]))
                `shouldSatisfy` ("mainCommit is not a full commit sha" `Text.isInfixOf`)

        for_
            [("an empty", ""), ("a short", "89abcde"), ("an uppercase", Text.toUpper tree)]
            $ \(kind, id') ->
                it ("refuses " <> kind <> " id of the tree of cases") $
                    why (Text.replace tree id' (documentOf [firstCall 1 0 0]))
                        `shouldSatisfy` ("casesTree is not a full git tree id" `Text.isInfixOf`)

        for_ [("suite", "first"), ("client", "2.1.357"), ("id", "spawn")] $ \(key, name) ->
            for_ ["", " "] $ \blank ->
                it ("refuses " <> show blank <> " as the " <> Text.unpack key) $
                    why
                        (Text.replace (field key name) (field key blank) (documentOf [firstCall 1 0 0]))
                        `shouldSatisfy` ((key <> " is blank") `Text.isInfixOf`)

        it "refuses more cache tokens than input tokens" $
            decodeRun
                (Text.replace "\"input\":3" "\"input\":1" (documentOf [firstCall 1 0 0]))
                `shouldBe` Left CacheOverInput

    describe "badRunText" $
        it "names the case and what is wrong with it" $
            map
                badRunText
                [ NoCases
                , RepeatedCase spawn
                , NoTrial spawn
                , CacheOverInput
                ]
                `shouldBe` [ "it has no cases"
                           , "case \"spawn\" is there more than once"
                           , "case \"spawn\" has no trial"
                           , "it has more cache tokens than input tokens"
                           ]
  where
    spawn = CaseId "spawn"
    refusal = decodeRun . documentOf
    why = either badRunText (const "") . decodeRun
    field key name = "\"" <> key <> "\":\"" <> name <> "\""

-- | Three cases given out of order, one id with a quote in it.
mixedRun :: Run
mixedRun =
    Run
        { suite = SuiteName "first"
        , mainCommit = Sha commit
        , model = ModelId "claude-haiku-5-5"
        , client = ClientVersion "2.1.357"
        , casesTree = TreeId tree
        , graderVersion = GraderVersion 1
        , cases =
            Map.fromList
                [ (CaseId "spawn", CaseCounts 5 1 0)
                , (CaseId "ci-child", CaseCounts 2 3 1)
                , (CaseId "a \"quoted\" id", CaseCounts 0 6 0)
                ]
        , tokens =
            Tokens
                { input = 1200000
                , cacheRead = 900000
                , cacheWrite = 200000
                , output = 45000
                }
        }

commit :: Text
commit = "0123456789abcdef0123456789abcdef01234567"

tree :: Text
tree = "89abcdef0123456789abcdef0123456789abcdef"

-- | The run under names of any characters but never blank, the ones JSON escapes often among them.
renamed :: Run -> Gen Run
renamed run = do
    suite <- SuiteName <$> name
    client <- ClientVersion <$> name
    cases <-
        Map.fromList
            <$> traverse (\counts -> (,counts) . CaseId <$> name) (Map.elems run.cases)
    pure run {suite, client, cases}
  where
    name =
        Gen.filter (not . Text.all isSpace) $
            Gen.text
                (Range.linear 1 8)
                ( Gen.choice
                    [Gen.unicode, Gen.element ['"', '\\', '/', '\n', '\r', '\t', '\0', '\x2028']]
                )

-- * Documents by hand

documentOf :: [Text] -> Text
documentOf cases =
    "{\"suite\":\"first\",\"mainCommit\":\""
        <> commit
        <> "\",\"model\":\"claude-haiku-5-5\",\"client\":\"2.1.357\",\"casesTree\":\""
        <> tree
        <> "\",\"graderVersion\":1,\"cases\":["
        <> Text.intercalate "," cases
        <> "],\"tokens\":{\"input\":3,\"cacheRead\":1,\"cacheWrite\":1,\"output\":1}}"

firstCall :: Int -> Int -> Int -> Text
firstCall passed failed broken =
    "{"
        <> Text.intercalate
            ","
            [ "\"id\":\"spawn\""
            , count "pass" passed
            , count "fail" failed
            , count "error" broken
            ]
        <> "}"
  where
    count key n = "\"" <> key <> "\":" <> tshow n
