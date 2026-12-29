module App.Render.MermaidSpec (spec) where

import App.Render.Mermaid (mermaid)
import Data.Foldable (traverse_)
import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Combinator (parallel)
import Engine.Graph.Flow (Flow (..), Group (..), Runner (..))
import Engine.Graph.Graph (graph)
import Engine.Graph.Ty (NotSum)
import Facts.Delivery.Data.Stored.Step.Ship (Sing (..))
import Facts.Review.Data.Stored.Step.Review (Sing (..))
import Facts.Workgraph.Data.Stored.Step.Build (Sing (..))
import Facts.Workgraph.Data.Stored.Step.Fan qualified as Fan
import Flows.Architect.Logic.Flow (architect)
import Flows.Blocks.Logic.Block (reviewRun)
import Flows.Blocks.Testlib.Triage (triaged)
import Flows.Chief.Logic.Flow (fleet)
import Flows.Engineer.Logic.Flow (engineer)
import Flows.Review.Api (prReview)
import Flows.Tenx.Logic.Flow (tenX)
import Flows.Upgrader.Logic.Flow (upgrader)
import Shared.Stored.FlowName (FlowName (..))
import Shared.Testlib.Golden (golden)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "App.Render.Mermaid" $ do
    it "draws the engineer flow" $
        golden "engineer.mmd" (render engineer)

    it "draws the 10x flow" $
        golden "10x.mmd" (render tenX)

    it "draws the architect flow" $
        golden "architect.mmd" (render architect)
    it "draws the upgrader flow" $
        golden "upgrader.mmd" (render upgrader)

    it "draws the fleet flow" $
        golden "fleet.mmd" (render fleet)

    it "draws the review flow" $
        golden "review.mmd" (render reviewRun)

    it "draws the pr-review flow" $
        golden "pr-review.mmd" (render prReview)

    it "draws a flow that branches, one edge per summand" $
        golden "triage.mmd" (render triaged)

    it "declares a scoped state by an id Mermaid takes, labelled with its name" $
        render (Scope "s" (Do SimplifyPR) :> Do FixPR)
            `shouldBe` Text.unlines
                [ "stateDiagram-v2"
                , "  direction TB"
                , "  state \"s/simplify_pr\" as s__simplify_pr"
                , "  [*] --> s__simplify_pr"
                , "  s__simplify_pr --> fix_pr: done"
                , "  fix_pr --> [*]: done"
                ]

    it "classes a scheduler, a sub-flow and a join, after the edges" $
        render
            ( parallel implementers (Do ImplementSlice)
                :> Do Implement
                :> Fork reviews reviewRun
                :> Await reviews
                :> Do Judged
            )
            `shouldBe` Text.unlines
                [ "stateDiagram-v2"
                , "  direction TB"
                , "  [*] --> implement_slice"
                , "  implement_slice --> implementers: each_done"
                , "  implement_slice --> implement_slice: spawned"
                , "  implementers --> implement: done"
                , "  implementers --> implementers: handed_back"
                , "  implement --> spawn_review: done"
                , "  spawn_review --> review: spawned"
                , "  review --> judged: done"
                , "  review --> review: handed_back"
                , "  judged --> [*]: done"
                , "  classDef scheduler fill:#dbeafe,stroke:#2563eb,stroke-width:2px,color:#1e3a8a"
                , "  classDef subflow stroke:#9333ea,stroke-width:3px,stroke-dasharray:6 4"
                , "  classDef join fill:#fde68a,stroke:#b45309,stroke-width:2px,color:#451a03"
                , "  class implement_slice,implementers scheduler"
                , "  class spawn_review,review subflow"
                , "  class implement,judged join"
                ]

    it "classes each state of every flow at most once, and only its own states" $
        traverse_
            ((`shouldSatisfy` classedOnceAmongOwn) . Text.lines)
            [render engineer, render tenX, render architect, render reviewRun]
  where
    implementers = Group Fan.implementers (Agents Fan.implementer)
    reviews = Group "review" (ChildRuns ReviewFlow)

{- | Every state a @class@ line names is a state an edge line names, and no
state is in two @class@ lines.
-}
classedOnceAmongOwn :: [Text] -> Bool
classedOnceAmongOwn rendered = all (`elem` states) classed && nub classed == classed
  where
    classed =
        [ state
        | line <- rendered
        , Just rest <- [Text.stripPrefix "  class " line]
        , state <- Text.splitOn "," (Text.takeWhile (/= ' ') rest)
        ]
    states =
        [ state
        | line <- rendered
        , let (from, arrow) = Text.breakOn " --> " line
        , Just to <- [Text.stripPrefix " --> " arrow]
        , state <- [Text.strip from, Text.takeWhile (/= ':') to]
        ]

render :: (NotSum i, NotSum o) => Flow s i e o -> Text
render = either (Text.pack . show) mermaid . graph
