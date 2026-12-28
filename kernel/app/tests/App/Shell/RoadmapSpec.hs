-- | @state roadmap@ over the doubles: what an edit logs and prints, and what a refused one does not.
module App.Shell.RoadmapSpec (spec) where

import App.Testlib.World
import Data.Foldable (for_)
import Data.IORef (IORef)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Facts.Roadmap.Testlib.Fixtures (building, lower)
import Run.Event (Event (Roadmap))
import Test.Hspec (
    Spec,
    before,
    describe,
    it,
    shouldBe,
    shouldContain,
    shouldReturn,
 )

spec :: Spec
spec = describe "state roadmap over the doubles" $ before newWorld $ do
    it "lists the items in the order they were added, each with its needs" $ \world -> do
        brief <- briefed world
        for_ [("a", []), ("b", ["--after", "a"]), ("c", [])] $ \(item, needs) ->
            succeeds world (adding item brief <> needs)

        listed <- called world ["roadmap"]

        itemsIn listed `shouldBe` ["a", "b", "c"]
        listed `shouldContain` ["  needs: a"]

    it "moves an item first, and the one being built goes on" $ \world -> do
        brief <- briefedIn chiefOf world
        for_ ["lower", "upper"] $ \item -> succeeds world (adding item brief)
        succeeds world ["roadmap", "change", "lower", "--pr", prUrl]
        editLog world (appendEvent (Roadmap (building "s9" lower [])))
        inWork <- lineOf "lower" <$> called world ["roadmap"]

        succeeds world ["roadmap", "change", "upper", "--first"]

        listed <- called world ["roadmap"]
        (itemsIn listed, lineOf "lower" listed) `shouldBe` (["upper", "lower"], inWork)
        inWork `shouldBe` ["lower: started"]

    it "saves none of a change where one of its events is refused" $ \world -> do
        brief <- briefed world
        for_ ["lower", "upper"] $ \item -> succeeds world (adding item brief)
        listed <- called world ["roadmap"]

        (said, _) <-
            loggingNothing world $
                refusal
                    world
                    ""
                    (["roadmap", "change", "upper", "--took-out"] <> ["lower", "rebased", "--first"])

        said `shouldSay` "chief"
        called world ["roadmap"] `shouldReturn` listed

    describe "a flag read as another form" $ do
        it "is printed, and logged beside the edit in one append" $ \world -> do
            brief <- briefed world
            before' <- loggedEvents world

            printed <-
                called world (["roadmap", "add", "a", "--brief", brief] <> ["--role", "10x"])

            printed `shouldContain` ["read --role 10x as 10x-engineer"]
            (sort <$> loggedEvents world `gainedSince` before')
                `shouldReturn` ["input_repaired", "roadmap_item_added"]

        it "is printed and not logged where the edit is refused" $ \world -> do
            brief <- briefed world

            ran <-
                loggingNothing world $
                    state
                        world
                        ( ["roadmap", "add", "a", "--brief", brief]
                            <> ["--role", "10x", "--after", "nope"]
                        )

            ran.code `shouldBe` 2
            ran `complainsOf` "read --role 10x as 10x-engineer"

    it "refuses a brief whose bytes are not stored" $ \world -> do
        _ <- briefed world
        succeeds world ["artifact", prUrl, "--kind", "pr", "--tier", "useful"]
        url <-
            (\run lines' -> run <> ":" <> Text.pack (show (length lines')))
                <$> runOf world
                <*> loggedEvents world

        (said, _) <- loggingNothing world (refusal world "" (adding "a" url))

        said `shouldSay` "holds a URL"
  where
    said `shouldSay` part = (part `Text.isInfixOf` said, said) `shouldBe` (True, said)

adding :: Text -> Text -> [Text]
adding item brief = ["roadmap", "add", item, "--brief", brief, "--role", "engineer"]

-- | A run here that is not chief's, and the stored file an item is briefed with.
briefed :: IORef World -> IO Text
briefed = briefedIn startedRun

-- | The run this starts, and the stored file an item is briefed with.
briefedIn :: (IORef World -> IO Text) -> IORef World -> IO Text
briefedIn started world = do
    run <- started world
    putFile world "/work/brief.md" "the brief\n"
    succeeds
        world
        ["artifact", "brief.md", "--kind", "research", "--tier", "useful"]
    stored <- length <$> loggedEvents world
    pure (run <> ":" <> Text.pack (show stored))

-- | The items of a listing, in its order: each starts a line that is not indented.
itemsIn :: [Text] -> [Text]
itemsIn listed =
    [fst (Text.breakOn ":" line) | line <- listed, not (" " `Text.isPrefixOf` line)]

lineOf :: Text -> [Text] -> [Text]
lineOf item = filter ((item <> ":") `Text.isPrefixOf`)
