module Processes.Evals.View.BaselineSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Flow (AgentRole (..))
import Engine.Run.Stored.Span (ModelId (..))
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Processes.Evals.Api
import Processes.Evals.Testlib.RunGen (genRun)
import Shared.Stored.StepArtifact (Sha (..))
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

        it "refuses a pair with more passes than bugs found" $
            refusal [pairWith [role, tally "found" 1, tally "quiet" 2]]
                `shouldBe` Left (PassOverHits spawn)

        it "refuses a pair with more passes than quiet twins" $
            refusal [pairWith [role, tally "found" 2, tally "quiet" 1]]
                `shouldBe` Left (PassOverHits spawn)

        it "refuses a case with only some of a pair's fields" $
            map
                (refusal . pure . pairWith)
                [ [role]
                , [tally "found" 2]
                , [tally "quiet" 2]
                , [role, tally "found" 2]
                , [role, tally "quiet" 2]
                , [tally "found" 2, tally "quiet" 2]
                ]
                `shouldBe` replicate 6 (Left (PartialPair spawn))

        it "refuses a commit that is no full sha" $
            why (Text.replace commit "1a2b3c4" (documentOf [firstCall 1 0 0]))
                `shouldSatisfy` ("mainCommit is not a full commit sha" `Text.isInfixOf`)

    describe "badRunText" $
        it "names the case and what is wrong with it" $
            map
                badRunText
                [ NoCases
                , RepeatedCase spawn
                , NoTrial spawn
                , PartialPair spawn
                , PassOverHits spawn
                ]
                `shouldBe` [ "it has no cases"
                           , "case \"spawn\" is there more than once"
                           , "case \"spawn\" has no trial"
                           , "case \"spawn\" has only some of role, found and quiet"
                           , "case \"spawn\" has more passes than hits in found or quiet"
                           ]
  where
    spawn = CaseId "spawn"
    refusal = decodeRun . documentOf
    why = either badRunText (const "") . decodeRun

-- | A first call and a pair, given out of order, one id with a quote in it.
mixedRun :: Run
mixedRun =
    Run
        { suite = SuiteName "reviewer"
        , mainCommit = Sha commit
        , model = ModelId "claude-haiku-5-5"
        , client = ClientVersion "2.1.357"
        , casesTree = TreeId "89abcdef0123456789abcdef0123456789abcdef"
        , graderVersion = GraderVersion 1
        , cases =
            Map.fromList
                [ (CaseId "spawn", FirstCall (CaseCounts 5 1 0))
                ,
                    ( CaseId "r9"
                    , Pair (AgentRole "blockers-reviewer") (Tally 4 1) (Tally 3 2) (CaseCounts 2 3 1)
                    )
                , (CaseId "a \"quoted\" id", FirstCall (CaseCounts 0 6 0))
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

-- | The run under names of any characters, the ones JSON escapes often among them.
renamed :: Run -> Gen Run
renamed run = do
    suite <- SuiteName <$> name
    client <- ClientVersion <$> name
    cases <-
        Map.fromList
            <$> traverse
                (\result -> (,) . CaseId <$> name <*> withRole result)
                (Map.elems run.cases)
    pure run {suite, client, cases}
  where
    name =
        Gen.text
            (Range.linear 0 8)
            ( Gen.choice
                [Gen.unicode, Gen.element ['"', '\\', '/', '\n', '\r', '\t', '\0', '\x2028']]
            )
    withRole = \case
        FirstCall counts -> pure (FirstCall counts)
        Pair _ found quiet counts -> (\role' -> Pair (AgentRole role') found quiet counts) <$> name

-- * Documents by hand

documentOf :: [Text] -> Text
documentOf cases =
    "{\"suite\":\"first\",\"mainCommit\":\""
        <> commit
        <> "\",\"model\":\"claude-haiku-5-5\",\"client\":\"2.1.357\",\"casesTree\":\"89ab\",\"graderVersion\":1,\"cases\":["
        <> Text.intercalate "," cases
        <> "],\"tokens\":{\"input\":3,\"cacheRead\":1,\"cacheWrite\":1,\"output\":1}}"

firstCall :: Int -> Int -> Int -> Text
firstCall passed failed broken = caseWith passed failed broken []

-- | Two passes of two trials, and these of a pair's fields.
pairWith :: [Text] -> Text
pairWith = caseWith 2 0 0

caseWith :: Int -> Int -> Int -> [Text] -> Text
caseWith passed failed broken more =
    "{"
        <> Text.intercalate
            ","
            ( [ "\"id\":\"spawn\""
              , count "pass" passed
              , count "fail" failed
              , count "error" broken
              ]
                <> more
            )
        <> "}"

role :: Text
role = "\"role\":\"blockers-reviewer\""

tally :: Text -> Int -> Text
tally key hits = "\"" <> key <> "\":{" <> count "hits" hits <> ",\"misses\":0}"

count :: Text -> Int -> Text
count key n = "\"" <> key <> "\":" <> Text.pack (show n)
