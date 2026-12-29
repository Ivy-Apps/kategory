-- | @state show <run>@, its parts and the pages of a long line, over the test doubles.
module App.Shell.ShowRunSpec (spec) where

import App.Testlib.World
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Engine.Graph.Stored.AgentRole (AgentRole (..))
import Engine.Run.Stored.Event (EngineEvent (SpanEnded))
import Engine.Run.Stored.Span (
    SpanEnding (WithHandback),
    SpanOrigin (Fresh),
    TokenWord (ReadyWord),
    Told (Told),
    unreported,
 )
import Run.Event (Event (OfEngine))
import Run.Testlib.SpanLines (agentBegan)
import Shared.Stored.Id (SpanId (..))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldSatisfy,
 )

spec :: Spec
spec = describe "show <run> over the doubles" $ before newWorld $ do
    it "prints a part in pages that a later line does not change" $ \world -> do
        run <- longNoteRun world
        first <- called world ["show", run, "notes"]
        succeeds world ["note", "--tier", "useful", "--topic", "later", "one more"]
        rest <- pagesFrom world (nextPage first)
        again <- called world ["show", run, "notes", "--page", "1@2"]
        again `shouldBe` first
        length rest `shouldSatisfy` (> 0)
        Text.concat (map bodyOf (first : rest)) `shouldBe` "traps: " <> long

    it "prints a line longer than a page in pages that join to its text" $ \world -> do
        run <- longNoteRun world
        pages <- pagesFrom world ["show", run <> ":2"]
        length pages `shouldSatisfy` (> 1)
        Text.concat (map bodyOf pages) `shouldBe` long

    it "keeps an agent's pages as they were before its hand-back" $ \world -> do
        run <- startedRun world
        editLog world (appendEvent (agentBegan Fresh (AgentRole "researcher") long))
        pages <- pagesFrom world ["show", run <> ":2"]
        editLog world . appendEvent . OfEngine $
            SpanEnded
                (SpanId 2)
                (WithHandback (Told ReadyWord) "READY it")
                unreported
                Nothing
        rest <- pagesFrom world (foldMap nextPage (take 1 pages))
        length rest `shouldSatisfy` (> 0)
        rest `shouldBe` drop 1 pages

    it "escapes a control character of a line" $ \world -> do
        run <- startedRun world
        succeeds world ["note", "--tier", "useful", "--topic", "traps", "red \ESC[2J"]
        shown <- called world ["show", run <> ":2"]
        shown `shouldContain` ["red \\x1b[2J"]

    it "refuses a run the store lacks" $ \world -> do
        refused <- state world ["show", "nope"]
        (refused.code, refused.err)
            `shouldBe` ( 2
                       ,
                           [ "state show: run nope - no such run in the run store, and state show alone prints the worktree's run"
                           , "fix: state show"
                           ]
                       )

    it
        "says what state show alone prints for a part of a run the store lacks, and no other command does"
        $ \world -> do
            part <- state world ["show", "nope", "notes"]
            others <-
                traverse
                    (state world)
                    [["dump", "nope"], ["resume", "nope"], ["init", "--resume", "nope"]]
            take 1 part.err
                `shouldBe` [ "state show: run nope - no such run in the run store, and state show alone prints the worktree's run"
                           ]
            [ (refused.code, filter (Text.isInfixOf "state show alone") refused.err)
              | refused <- others
              ]
                `shouldBe` [(2, []), (2, []), (2, [])]

    it "refuses a page of a file, past the last page and past the log's end" $ \world -> do
        run <- startedRun world
        putFile world "/work/a.md" "bytes"
        succeeds world ["artifact", "a.md", "--kind", "notes", "--tier", "useful"]
        ran <-
            traverse
                (state world . ("show" :))
                [ [run <> ":2", "--page", "1@2"]
                , [run, "files", "--page", "2@2"]
                , [run, "files", "--page", "1@9"]
                ]
        [(one.code, drop 1 one.err) | one <- ran]
            `shouldBe` [ (2, ["fix: state show " <> run <> ":2"])
                       , (2, ["fix: state show " <> run <> " files --page 1@2"])
                       , (2, ["fix: state show " <> run <> " files"])
                       ]

    it "prints a line of a run with a row it cannot read, and refuses its summary" $ \world -> do
        run <- longNoteRun world
        editLog world appendUnread
        pages <- pagesFrom world ["show", run <> ":2"]
        refused <- state world ["show", run]
        Text.concat (map bodyOf pages) `shouldBe` long
        (refused.code, refused.err)
            `shouldBe` ( 2
                       ,
                           [ "state show: run "
                                <> run
                                <> " has an event this state cannot read - seq 3, type no_such_event (schema_version 1)"
                           , "fix: upgrade state"
                           ]
                       )

long :: Text
long = Text.replicate 6000 "0123456789"

longNoteRun :: IORef World -> IO Text
longNoteRun world = do
    run <- startedRun world
    succeeds world ["note", "--tier", "useful", "--topic", "traps", long]
    pure run

-- | A page of one long line, less the page line over it and the line under it.
bodyOf :: [Text] -> Text
bodyOf = Text.concat . drop 1 . reverse . drop 1 . reverse
