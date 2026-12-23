-- | @state report waiting@ over the runs of the double store.
module State.Cli.Shell.WaitingSpec (spec) where

import Control.Monad (void, (<=<))
import Data.IORef (IORef, modifyIORef')
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = before newWorld . describe "state report waiting" $ do
    it "shows the open questions of two roots, each with a code that names it alone" $ \world -> do
        first <- askedIn world "alpha"
        second <- askedInOther world "beta"
        rows <- waiting world []
        let codes = [codeFor "A" first, codeFor "B" second]
        map (take 3) rows
            `shouldBe` zipWith (\code qid -> ["question", code, qid]) codes [first, second]
        traverse (waiting world . pure) codes >>= (`shouldBe` map pure rows)

    it "refuses a code two open questions share, with the id and root run of each" $ \world -> do
        first <- askedIn world "alpha"
        second <- askedInOther world "alpha"
        let shared = codeFor "A" first
        codeFor "A" second `shouldBe` shared
        refusal world "" ["report", "waiting", shared]
            >>= ( `shouldBe`
                    ( "state report: code "
                        <> shared
                        <> " - several open questions share it: "
                        <> Text.intercalate
                            ", "
                            [qid <> " in run " <> runPart qid | qid <- [first, second]]
                    , ["state report waiting"]
                    )
                )

    it "refuses a code no open question has, and a word that is no code" $ \world -> do
        _ <- askedIn world "alpha"
        refused <-
            traverse (\word -> refusal world "" ["report", "waiting", word]) ["Z9", "store"]
        refused
            `shouldBe` [
                           ( "state report: code Z9 - no open question has this code"
                           , ["state report waiting"]
                           )
                       ,
                           ( "state report: code store - a question's code is a letter and its number, such as K52"
                           , ["state report waiting"]
                           )
                       ]

    it "shows a child's question only once its root forwarded it to the user" $ \world -> do
        root <- tenXAtFanOut world
        _ <- childRun world root "/child" "t1"
        qid <- askedQId world ["--kind", "Design", "which", "store?"]
        atWorktree world "/work"
        unforwarded <- waiting world []
        _ <- succeeded =<< state world ["next"]
        _ <- succeeded =<< state world ["forward", qid]
        forwarded <- waiting world []
        unforwarded `shouldBe` [["nothing waits"]]
        [(cells !! 2, cells !! 4) | cells <- forwarded] `shouldBe` [(qid, root)]

    it "counts a root whose log does not read, and still shows the others" $ \world -> do
        _ <- askedIn world "alpha"
        second <- askedInOther world "beta"
        editLog world newerStart
        rows <- waiting world []
        map (take 3) rows
            `shouldBe` [["question", codeFor "B" second, second], ["unreadable", "1"]]

    it "counts a child whose log does not read, and still shows its root" $ \world -> do
        root <- tenXAtFanOut world
        _ <- childRun world root "/child" "t1"
        atWorktree world "/work"
        qid <- askedToUser world
        editLogIn world "/child" newerStart
        rows <- waiting world []
        map (take 3) rows
            `shouldBe` [["question", codeFor "X" qid, qid], ["unreadable", "1"]]

    it "appends no event, with a code or without" $ \world -> do
        first <- askedIn world "alpha"
        second <- askedInOther world "beta"
        let dumps =
                traverse
                    (\qid -> succeeded =<< state world ["dump", runPart qid])
                    [first, second]
        earlier <- dumps
        mapM_ (void . waiting world) [[], [codeFor "A" first]]
        earlier `shouldSatisfy` all (not . null)
        dumps >>= (`shouldBe` earlier)

-- | The report's rows, each as its cells.
waiting :: IORef World -> [Text] -> IO [[Text]]
waiting world =
    fmap (map (Text.splitOn "\t")) . succeeded
        <=< state world . (["report", "waiting"] <>)

-- | A root run started in the repo @o/<name>@, and the id of its question to the user.
askedIn :: IORef World -> Text -> IO Text
askedIn world name = do
    ofRepo world name
    _ <- startedRun world
    askedToUser world

-- | 'askedIn', the run in a worktree of its own ('inOtherRun').
askedInOther :: IORef World -> Text -> IO Text
askedInOther world name = ofRepo world name >> inOtherRun world (askedToUser world)

-- | Runs started from now on are in this repo.
ofRepo :: IORef World -> Text -> IO ()
ofRepo world name =
    modifyIORef' world (\w -> w {origin = Just ("https://github.com/o/" <> name)})

askedToUser :: IORef World -> IO Text
askedToUser world = askedQId world ["--kind", "Design", "--to", "user", "which", "store?"]

-- | The code of the question with this id, in a repo whose name starts with this letter.
codeFor :: Text -> Text -> Text
codeFor letter qid = letter <> Text.takeWhileEnd (/= ':') qid

-- | The run a question's id names.
runPart :: Text -> Text
runPart = Text.takeWhile (/= ':')
