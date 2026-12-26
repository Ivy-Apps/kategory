module State.Cli.RenderSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import State.Category.FlowGen (threeWayGraph)
import State.Category.Fuel (Fuel (..), atFuel)
import State.Category.Graph (Cap (..), OpenGraph (..), places)
import State.Category.Meter (someMeterName)
import State.Cli.Render
import State.FlowName (flowText)
import State.Role (FlowName (..), graphOf, leadOf)
import State.Run.RunGen (g, loadSteps)
import State.Run.Work qualified as Work
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldContain)
import Test.Hspec.Hedgehog (hedgehog)

spec :: Spec
spec = describe "State.Cli.Render" $ do
    steps <- runIO loadSteps
    let rows = drop 2 (Text.lines (states g steps))

    describe "states" $ do
        it "has a row per state, in the flow's order" $
            (length rows, take 1 rows, take 1 (reverse rows))
                `shouldBe` ( Set.size (places g)
                           , ["| fuel | you | set: gather |"]
                           , ["| gaps | you | done: end |"]
                           )

        it "names who runs each state and where each outcome goes" $
            rows
                `shouldContain` [ "| confirm | you | adjusted: adjust; confirmed: draft; questions: present |"
                                , "| adjust | you | done: gather |"
                                , "| draft | you | done: slice |"
                                , "| slice | you | done: implement_slice |"
                                , "| implement_slice | implementer | each_done: implementers; spawned: implement_slice |"
                                , "| implementers | await | done: implement; handed_back: implementers |"
                                , "| implement | join | done: skip_refactor |"
                                ]

        it "names a route's hub as the lead's own, each pick going into its branch" $
            take 1 (drop 2 (Text.lines (states threeWayGraph steps)))
                `shouldBe` ["| route | you | big: big/refactor; other: other/describe; small: describe |"]

    describe "fuel" $ do
        it
            "gives each role only its own rows: a lead per flow it leads its meters, skips and spawned work, a worker its depth"
            $ [ (maybe (fuelRoleName r) flowText t.flow, map (.name) t.rows)
              | r <- fuelRoles
              , t <- fuelTables r
              ]
                `shouldBe` [
                               ( "engineer"
                               ,
                                   [ "Researchers"
                                   , "Interview questions"
                                   , "Derisk researchers"
                                   , "Derisk questions"
                                   , "Questions"
                                   , "Plan rounds"
                                   , "Re-reviews"
                                   , "Derisk"
                                   , "Refine"
                                   , "Refactor"
                                   , "Polish"
                                   , "Skill dry run"
                                   , "Slices per plan"
                                   , "Retries per slice"
                                   , "Successors per slice"
                                   , "Full review of a fix to"
                                   ]
                               )
                           ,
                               ( "10x"
                               ,
                                   [ "Researchers"
                                   , "Interview questions"
                                   , "Derisk researchers"
                                   , "Derisk questions"
                                   , "Questions"
                                   , "Plan rounds"
                                   , "Rounds"
                                   , "Derisk"
                                   , "Refine"
                                   ]
                               )
                           ,
                               ( "architect"
                               ,
                                   [ "Researchers"
                                   , "Discussion questions"
                                   , "Reviewers"
                                   , "Derisk researchers"
                                   , "Derisk questions"
                                   , "Questions"
                                   , "Plan rounds"
                                   , "Derisk"
                                   , "Refine"
                                   ]
                               )
                           ,
                               ( "upgrader"
                               ,
                                   [ "Researchers"
                                   , "Interview questions"
                                   , "Derisk researchers"
                                   , "Derisk questions"
                                   , "Questions"
                                   , "Plan rounds"
                                   , "Derisk"
                                   , "Refine"
                                   ]
                               )
                           , ("fleet", ["Researchers"])
                           ,
                               ( "review"
                               ,
                                   [ "Derisk researchers"
                                   , "Regroups"
                                   , "Reviewers per plan"
                                   , "Attempts per reviewer"
                                   , "Reviewers in flight"
                                   , "Files per shard"
                                   , "Requirement groups"
                                   , "Review agents"
                                   , "Unread files"
                                   , "Full review of a fix to"
                                   , "Large fix widens on"
                                   ]
                               )
                           ,
                               ( "pr-review"
                               ,
                                   [ "Regroups"
                                   , "Reviewers per plan"
                                   , "Attempts per reviewer"
                                   , "Reviewers in flight"
                                   , "Files per shard"
                                   , "Requirement groups"
                                   , "Review agents"
                                   , "Unread files"
                                   , "Skeptic calls"
                                   , "Verifiers per plan"
                                   , "Attempts per verifier"
                                   , "Verifiers in flight"
                                   ]
                               )
                           , ("researcher", ["Research depth"])
                           , ("refactorer", ["Refactor depth"])
                           ]

        it
            "renders a lead's rows under the header, how many and whether, with no worker's depth"
            $ fuel (leading EngineerFlow)
                `shouldBe` Text.unlines
                    [ "| Step | Low | Balanced | Max |"
                    , "|---|---|---|---|"
                    , "| Researchers | 1 for all | up to 10 | one per group |"
                    , "| Interview questions | up to 15 | up to 60 | up to 200 |"
                    , "| Derisk researchers | skipped | up to 5 | half the open groups |"
                    , "| Derisk questions | skipped | up to 10 | up to 25 |"
                    , "| Questions | up to 10 | up to 20 | up to 50 |"
                    , "| Plan rounds | up to 5 | up to 10 | up to 30 |"
                    , "| Re-reviews | up to 1, blockers and Not met fixed only | up to 6 | up to 8 |"
                    , "| Derisk | never | always | always |"
                    , "| Refine | never | always | always |"
                    , "| Refactor | never | above about 100 changed lines | always |"
                    , "| Polish | never | always | always |"
                    , "| Skill dry run | new or rewritten skill | new or rewritten skill | any skill change |"
                    , "| Slices per plan | up to 36 | up to 48 | up to 150 |"
                    , "| Retries per slice | up to 1 | up to 2 | up to 5 |"
                    , "| Successors per slice | up to 3 | up to 6 | up to 20 |"
                    , "| Full review of a fix to | data model, auth | data model, auth | interface, data model, auth |"
                    ]

        it "captions a lead's table per flow when it leads several" $
            filter
                ("In the `" `Text.isPrefixOf`)
                (Text.lines . fuel . leading $ PrReviewFlow)
                `shouldBe` ["In the `review` flow:", "In the `pr-review` flow:"]

        it "renders a worker's depth as its own row" $
            map (drop 2 . Text.lines . fuel) [Researcher, Refactorer]
                `shouldBe` [
                               [ "| Research depth | 8 calls, notes past the hand-back limit | 15 calls, notes | 30 calls, notes, top 5 facts re-checked |"
                               ]
                           , ["| Refactor depth | quick: items 1-3, no `tests.md` | full | full |"]
                           ]

        it "renders one level's column alone, with each row's name" $
            (take 4 . Text.lines . fuelAt Balanced . leading $ EngineerFlow)
                `shouldBe` [ "| Step | Balanced |"
                           , "|---|---|"
                           , "| Researchers | up to 10 |"
                           , "| Interview questions | up to 60 |"
                           ]

        it
            "equals at one level that level's column of the whole table, for every role and level"
            . hedgehog
            $ do
                fuelRole <- forAll (Gen.element fuelRoles)
                level <- forAll Gen.enumBounded
                fuelAt level fuelRole === columnOf level (fuel fuelRole)

        it
            "prints the rows of the leads their own runs start, and pastes the rest in their files"
            $ [(fuelRoleName r, fuelSource r) | r <- fuelRoles]
                `shouldBe` [ ("engineer", Printed)
                           , ("10x", Printed)
                           , ("architect", Printed)
                           , ("upgrader", Printed)
                           , ("fleet", Printed)
                           , ("review-lead", Pasted)
                           , ("researcher", Pasted)
                           , ("refactorer", Pasted)
                           ]

        it "renders for a printed lead no table, only where its rows print" $
            fuelRendered (leading EngineerFlow)
                `shouldBe` "state next prints the engineer Fuel rows at the run's Fuel: its file pastes none\n"

        it "renders for a pasted role its whole table" $
            map fuelRendered [leading ReviewFlow, Researcher, Refactorer]
                `shouldBe` map fuel [leading ReviewFlow, Researcher, Refactorer]

        it
            "gives a run's block its lead's rows at the run's level, under a caption, for a printed lead only"
            $ ( fuelBlock ArchitectFlow Low
              , fuelBlock ReviewFlow Low
              , fuelBlock PrReviewFlow Max
              )
                `shouldBe` ( Just
                                ( "Your Fuel rows at Low:\n\n"
                                    <> fuelAt Low (leading ArchitectFlow)
                                )
                           , Nothing
                           , Nothing
                           )

        it "gives every flow's lead its rows, printed for its run or pasted in its file" $
            [ flow
            | flow <- [minBound .. maxBound]
            , let lead = leading flow
                  printed = isJust (fuelBlock flow Balanced)
                  pasted = fuelRendered lead == fuel lead
            , printed == pasted
            ]
                `shouldBe` []

        it
            "gives every cap a level sets differently, of every flow's meters and the work graph, to some role's rows"
            $ let shown =
                    Set.fromList
                        [r.name | fuelRole <- fuelRoles, t <- fuelTables fuelRole, r <- t.rows]
                  varying limit = atFuel Low limit /= atFuel Max limit
                  enforced =
                    [ someMeterName cap.meter
                    | flow <- [minBound .. maxBound]
                    , cap <- Map.elems (graphOf flow).caps
                    , varying cap.limit
                    ]
                        <> [cap.name | cap <- workCaps, varying cap.limit]
               in filter (`Set.notMember` shown) enforced `shouldBe` []

    describe "table" $ do
        it "escapes a cell's pipe, so it cannot split the cell" $
            table ["a"] [["x|y"]] `shouldBe` "| a |\n|---|\n| x\\|y |\n"

        it "holds as many cells per line as it was given, whatever pipes they hold"
            . hedgehog
            $ do
                cells <-
                    forAll
                        ( Gen.list
                            (Range.linear 1 5)
                            (Gen.text (Range.linear 0 6) (Gen.element ['a', ' ', '|', '\\']))
                        )
                map unescapedPipes (Text.lines (table cells [cells]))
                    === [length cells + 1, length cells + 1, length cells + 1]

    it "renders who answers each kind" $
        kinds
            `shouldBe` Text.unlines
                [ "| Kind | worker | engineer | review-lead | 10x | user |"
                , "|---|---|---|---|---|---|"
                , "| Fact | forwards | answers | answers | answers | never asked |"
                , "| Pick | forwards | answers | answers | answers | answers |"
                , "| Design | forwards | forwards | answers | answers if it passes the rule test | answers |"
                , "| Scope | forwards | forwards | answers | answers if it passes the rule test | answers |"
                , "| Confirm | forwards | forwards | answers | answers if the task plan fits the confirmed breakdown | answers |"
                , "| Security | forwards | forwards | answers | answers if the user already answered it, or it is obvious | answers |"
                , "| Stuck | forwards | forwards | answers | answers if no retry was spent on it yet | answers |"
                ]

    it
        "renders each severity cap the kernel applies, and the highest severity it leaves"
        $ severityCaps
            `shouldBe` Text.unlines
                [ "| Cap | When | Highest severity |"
                , "|---|---|---|"
                , "| `test_code` | every location is test code | Minor |"
                , "| `exposure` | Unshipped | Minor |"
                , "| `exposure` | Exposed | Blocker |"
                , "| `exposure` | Stored | Blocker |"
                , "| `exposure` | Published | Major |"
                , "| `exposure` | Internal | Bug: Major; other: Minor |"
                , "| `exposure` | none, or another word | Minor |"
                , "| `category` | Requirement | Minor |"
                , "| `category` | Rule | Minor |"
                ]

    it
        "renders the Gap: line's words, then whose fix each source names, then when each severity fits"
        $ gaps
            `shouldBe` Text.unlines
                [ "`Gap: <source> <kind> <severity> <text>, source harness|code|setup, kind kernel|prose|tool|permission|ci|process|other, severity blocker|slowdown|papercut`"
                , ""
                , "- `harness`: the agent harness: its flow, prose, tools and hooks."
                , "- `code`: the project's own code."
                , "- `setup`: the project's tooling, CI and environment."
                , ""
                , "- `blocker`: the run could not go on."
                , "- `slowdown`: it cost time or tokens."
                , "- `papercut`: an annoyance."
                ]

-- | The role that leads this flow, as the Fuel tables name it.
leading :: FlowName -> FuelRole
leading = Lead . leadOf

{- | Rendered Fuel tables cut to the Step column and this level's: each
table line keeps those cells, a caption or blank line stays as it is.
-}
columnOf :: Fuel -> Text -> Text
columnOf level = Text.unlines . map kept . Text.lines
  where
    kept line
        | "|" `Text.isPrefixOf` line =
            "|"
                <> foldMap
                    (<> "|")
                    [ cell | (i, cell) <- zip [0 ..] (cellsOf line), i `elem` [0, fromEnum level + 1]
                    ]
        | otherwise = line

-- | A table line's cells as written, between the pipes no backslash escapes.
cellsOf :: Text -> [Text]
cellsOf = drop 1 . reverse . drop 1 . reverse . joined . Text.splitOn "|"
  where
    joined = \case
        a : b : rest | "\\" `Text.isSuffixOf` a -> joined ((a <> "|" <> b) : rest)
        a : rest -> a : joined rest
        [] -> []

-- | The pipes that bound a line's cells: each but one a backslash escapes.
unescapedPipes :: Text -> Int
unescapedPipes line =
    length [() | (before, '|') <- Text.zip (" " <> line) line, before /= '\\']
