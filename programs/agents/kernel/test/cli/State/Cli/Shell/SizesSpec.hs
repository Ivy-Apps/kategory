{- | What chief reads and sends beside 64 agents on unrelated work. Each byte of
a wake is paid for in the context of a session that stays open for weeks, so a
new size is a decision: change the number here only on purpose.
-}
module State.Cli.Shell.SizesSpec (spec) where

import Data.Aeson (Value (Null))
import Data.ByteString qualified as BS
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time (UTCTime, addUTCTime)
import Doubles.GitHubPulls (GitHub (..))
import Effects.Sessions (SessionState (AtWork))
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.GraphQl (GraphQl (document))
import State.Protocol.LineageGen qualified as LineageGen (live)
import State.Protocol.LiveSessions (Activity (..), LiveSession (title))
import State.Protocol.Pull (
    OpenFacts (pushes),
    Outcome (Unfinished),
    Stage (..),
 )
import State.Protocol.PullGen (agent, approvable, blocked, check, pull)
import State.Run.Event (SessionId (..))
import State.Run.Id (RunId)
import State.Show (tshow)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "chief beside 64 agents" $ before newWorld $ do
    it "wakes for one new question with that item alone, in 470 bytes" $ \world -> do
        asker <- oneAgent world
        othersAtWork world

        woken <- askedWhileItWatches world asker

        (woken.code, headings woken.out) `shouldBe` (0, ["an agent asks a question"])
        BS.length woken.stdout `shouldBe` 470

    it "prints for that question what it prints with no other agent" $ \world -> do
        asker <- oneAgent world
        alone <- newIORef =<< readIORef world
        othersAtWork world

        beside <- askedWhileItWatches world asker
        byItself <- askedWhileItWatches alone asker

        beside.stdout `shouldBe` byItself.stdout

    it "lists all that is open in 5596 bytes" $ \world -> do
        asker <- oneAgent world
        othersAtWork world
        inWorld world (asksTextIn question asker)

        opened <- state world ["chief", "open"]

        opened.code `shouldBe` 0
        length (filter ("agent\t" `Text.isPrefixOf`) opened.out) `shouldBe` 64
        BS.length opened.stdout `shouldBe` 5596

    it "asks GitHub for the open PRs in 338 bytes, and for 20 PRs whole in 2654" $ \world -> do
        asker <- oneAgent world
        othersAtWork world

        _ <- state world ["chief", "open"]
        _ <- askedWhileItWatches world asker

        sent <- map ((.document) . snd) . (.github.reads) <$> readIORef world
        let largest name =
                maximum (0 : [BS.length (encodeUtf8 q) | q <- sent, name `Text.isPrefixOf` q])
        (largest "query OpenPrs(", largest "query Pulls(") `shouldBe` (338, 2654)

-- | A chief and one agent at work it launched, session @a0@: the agent's run.
oneAgent :: IORef World -> IO RunId
oneAgent world = do
    -- The world's own bytes come round after 256, and then a new run gets an id again.
    modifyIORef'
        world
        (\w -> w {entropy = [byte | n <- [1 ..], byte <- [160, 0, 0, n]]})
    withOrigin world "https://github.com/o/r.git"
    _ <- chiefOf world
    approverSet world
    besideChief world [atWork 0 (Working "busy")]
    exported world "STATE_SESSION" "a0"
    asker <- inRunAt world "/a0" "/a0-notes" $ \run -> do
        takenOverBy world "a0" Null run
        parsedRunId run
    sessionExported world
    asker <$ launchedSession "a0" world

{- | 63 more agents, none with anything for chief: they work, rest, wait on a
background command, or hold a PR that is a draft, has checks running, or is
approved while they work on it.
-}
othersAtWork :: IORef World -> IO ()
othersAtWork world = do
    pushedAt <- (.clock) <$> readIORef world
    let agents = zip [1 .. 63] (cycle (doings pushedAt))
    for_ agents $ \(n, (_, stage)) ->
        inRunAt
            world
            (Text.unpack ("/a" <> tshow n))
            (Text.unpack ("/a" <> tshow n <> "-notes"))
            $ \run -> do
                for_
                    stage
                    (const (readiedWith world ("https://github.com/o/r/pull/" <> tshow n)))
                takenOverBy world ("a" <> tshow n) Null run
    besideChief
        world
        (atWork 0 (Working "busy") : [atWork n activity | (n, (activity, _)) <- agents])
    modifyIORef' world $ \w ->
        w
            { sessions = [(SessionId ("a" <> tshow n), AtWork "busy") | (n, _) <- agents]
            , github =
                w.github
                    { pulls =
                        Map.fromList
                            (catMaybes [(fromIntegral n,) . pull <$> stage | (n, (_, stage)) <- agents])
                    }
            }
  where
    doings :: UTCTime -> [(Activity, Maybe Stage)]
    doings pushedAt =
        [ (Working "busy", Nothing)
        , (Resting, Nothing)
        , (Working "shell", Nothing)
        , (Working "busy", Just InDraft)
        ,
            ( Working "busy"
            , Just . UpForMerge $
                (blocked [check "ci-ok" Unfinished] approvable) {pushes = [(agent, pushedAt)]}
            )
        , (Working "busy", Just (UpForMerge approvable))
        ]

-- | The session of the agent with this number.
atWork :: Int -> Activity -> LiveSession
atWork n activity =
    (LineageGen.live ("a" <> tshow n) activity)
        { title = Just ("Fix issue " <> tshow n)
        }

-- | What a watch prints when the run asks 5 minutes in, once it has read every PR twice.
askedWhileItWatches :: IORef World -> RunId -> IO Ran
askedWhileItWatches world asker = do
    asksAt <- addUTCTime 300 . (.clock) <$> readIORef world
    ranFor 600 world $
        during asksAt (asksTextIn question asker) (Shell.main ["chief", "watch"])

-- | A question as an agent writes it, with its options.
question :: Text
question =
    "Where do we keep the retry count? A) In the job's row: it survives a restart, and needs a \
    \migration. B) In memory: no migration, and a restart starts again from 0. My advice: A."
