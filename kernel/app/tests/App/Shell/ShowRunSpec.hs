-- | @state show <run>@, its parts and the pages of a long line, over the test doubles.
module App.Shell.ShowRunSpec (spec) where

import App.Testlib.World
import Data.IORef (IORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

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
        refused.code `shouldBe` 2

long :: Text
long = Text.replicate 6000 "0123456789"

longNoteRun :: IORef World -> IO Text
longNoteRun world = do
    run <- startedRun world
    succeeds world ["note", "--tier", "useful", "--topic", "traps", long]
    pure run

-- | What a call prints, then what the command under each page prints.
pagesFrom :: IORef World -> [Text] -> IO [[Text]]
pagesFrom world = \case
    [] -> pure []
    argv -> do
        page <- called world argv
        (page :) <$> pagesFrom world (nextPage page)

-- | A page of one long line, less the page line over it and the line under it.
bodyOf :: [Text] -> Text
bodyOf = Text.concat . drop 1 . reverse . drop 1 . reverse
