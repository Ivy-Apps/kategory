-- | Chief's acts on what a watch printed: each consumes its own item, and nothing when it is refused.
module State.Cli.Shell.ActSpec (spec) where

import Control.Monad ((<=<))
import Data.Aeson (Value (Null))
import Data.Foldable (for_, toList)
import Data.IORef (IORef, modifyIORef')
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (addUTCTime)
import Effects.Sessions (SessionState (Dead))
import State.Cli.Render.Inbox (handleText)
import State.Cli.Shell qualified as Shell
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.Protocol.Pull (Stage (InDraft))
import State.Protocol.PullGen (approvedSha)
import State.Run.ChiefEvent (
    Act (Answered, Archived, Revived, Taken, Told),
    ChiefEvent (Acted, ItemsShown),
    ItemKey (..),
    Shown (..),
 )
import State.Run.ChiefEvent qualified as ChiefEvent (Act (Merged))
import State.Run.Event (Envelope (..), Event (Chief), SessionId (..), runIdText)
import State.Run.EventGen (runId)
import State.Run.Id (Digest (..))
import Test.Hspec (Spec, before, describe, it, shouldBe, shouldContain)

spec :: Spec
spec = before newWorld . describe "chief's acts" $ do
    it "wakes chief no more for an item that was seen" $ \world -> do
        handle <- printed world

        seen <- state world ["chief", "seen", handle]
        -- Past the two reads a minute apart that an item of GitHub's needs to show.
        again <- ranFor 300 world (Shell.main ["chief", "watch"])

        (seen.code, seen.out) `shouldBe` (0, ["seen " <> handle])
        again.out `shouldBe` []

    it "takes an item by the start of its handle" $ \world -> do
        handle <- printed world

        taken <- state world ["chief", "take", Text.take 6 handle]

        taken.out `shouldBe` ["taken " <> handle]
        acts world >>= (`shouldBe` [Taken])

    it "refuses an item no watch printed, naming those it did, and consumes none" $ \world -> do
        handle <- printed world

        refused' <- state world ["chief", "seen", handle, "zz"]

        refused'.code `shouldBe` 2
        refused'.err `shouldContain` ["fix: one of " <> handle]
        acts world >>= (`shouldBe` [])

    it "refuses the start of two items' handles, naming both, and consumes none" $ \world -> do
        chief <- runId <$> handedOver world
        inWorld world $
            appendsIn
                chief
                ( const
                    [ Chief
                        ( ItemsShown
                            ( (\key -> Shown key [] Nothing) . ItemKey . Digest
                                <$> "ab00000000000000" :| ["ab10000000000000"]
                            )
                        )
                    ]
                )

        refused' <- state world ["chief", "take", "ab"]

        (refused'.code, refused'.out) `shouldBe` (2, [])
        refused'.err `shouldContain` ["fix: one of ab00000000000000, ab10000000000000"]
        acts world >>= (`shouldBe` [])

    it "tells a run: its address, the text, and the item as told" $ \world -> do
        handle <- printed world
        run' <- runIdText <$> otherRun world

        told <- state world ["chief", "tell", run', "--item", handle, "go\non"]

        (told.code, told.out) `shouldBe` (0, ["address: uds:/s2", "text:", "go", "on"])
        acts world >>= (`shouldBe` [Told])

    it "logs what each printed item was, and the run it is about" $ \world -> do
        handle <- printed world
        run' <- otherRun world

        shown <- map (.event) <$> logged world

        [ (one.item, take 2 one.about, one.run)
          | Chief (ItemsShown items) <- shown
          , one <- toList items
          ]
            `shouldBe` [
                           ( ItemKey (Digest handle)
                           , ["pr_approved", "https://github.com/o/r/pull/1"]
                           , Just run'
                           )
                       ]

    it "refuses to tell a run about another run's item, and consumes none" $ \world -> do
        _ <- printed world
        run' <- runIdText <$> otherRun world
        chief <- runId <$> runOf world
        inWorld world $
            appendsIn
                chief
                ( const
                    [ Chief
                        ( ItemsShown
                            (pure (Shown (ItemKey (Digest "ab00000000000000")) [] (Just (runId "z9"))))
                        )
                    ]
                )

        told <- state world ["chief", "tell", run', "--item", "ab00", "go on"]

        (told.code, told.out) `shouldBe` (2, [])
        Text.unlines told.err `contains` "chief tell z9 --item ab00000000000000"
        acts world >>= (`shouldBe` [])

    it
        "tells nobody when the session is gone, and names a round for a run that is done"
        $ \world -> do
            handle <- printed world
            run' <- runIdText <$> otherRun world
            gone world

            told <- state world ["chief", "tell", run', "--item", handle, "go on"]

            (told.code, told.out) `shouldBe` (2, [])
            fixOf told.err
                `shouldBe` [ "fix: chief start round --help  # a round if its PR is open, else chief start new"
                           ]
            acts world >>= (`shouldBe` [])

    it "names the revive alone for an agent chief launched" $ \world -> do
        run' <- launchedAgent world []
        gone world

        told <- state world ["chief", "tell", run', "go on"]

        (told.code, fixOf told.err) `shouldBe` (2, ["fix: chief start revive " <> run'])

    it "names no revive for an agent it launched whose run is done or stopped" $ \_ -> do
        fixes <-
            traverse
                ( \ending -> do
                    world <- newWorld
                    run' <- launchedAgent world ending
                    gone world
                    Text.replace run' "<run>" . Text.unlines . fixOf . (.err)
                        <$> state world ["chief", "tell", run', "go on"]
                )
                [ [["override", "gaps", "it", "ends", "here"], ["record", "gaps.done"]]
                , [["stop", "failed", "no", "access"]]
                ]

        fixes
            `shouldBe` [ "fix: chief start round --help  # a round if its PR is open, else chief start new\n"
                       , "fix: state init --resume <run> --reopen \"<why>\"  # only the user reopens it: ask first\n"
                       ]

    it "refuses the acts of a session that is not chief" $ \world -> do
        handle <- printed world
        exported world "STATE_SESSION" "s3"

        seen <- state world ["chief", "seen", handle]

        seen.code `shouldBe` 2
        acts world >>= (`shouldBe` [])

    it "stores an answer, consumes its question and prints what to send" $ \world -> do
        code <- asking' world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        (answered.code, filter ("address: " `Text.isPrefixOf`) answered.out)
            `shouldBe` (0, ["address: uds:/s2"])
        acts world >>= (`shouldBe` [Answered, Told])

    it "stores the answer of a dead session, and names the revive" $ \world -> do
        code <- asking' world
        gone world

        answered <- state world ["chief", "answer", code <> " A", "--said", "A"]

        answered.code `shouldBe` 0
        run' <- runIdText <$> otherRun world
        fixOf answered.out
            `shouldBe` [ "fix: chief start revive "
                            <> run'
                            <> "  # chief did not start it: show the user first, and run this on their word"
                       ]
        acts world >>= (`shouldBe` [Answered])

    it "consumes the approved PR it merged, as the watch showed it" $ \world -> do
        handle <- printed world

        merged <- state world ["chief", "merge", prUrl]

        (merged.code, merged.err) `shouldBe` (0, [])
        consumed world >>= (`shouldBe` [(ChiefEvent.Merged, [handle])])

    it "consumes nothing when the merge is refused" $ \world -> do
        _ <- printed world
        change world (onPull InDraft)

        refused' <- state world ["chief", "merge", prUrl]

        refused'.code `shouldBe` 2
        acts world >>= (`shouldBe` [])

    it "consumes the lost session of a revive, though the new one took the run over" $ \world -> do
        handle <- lostAfter 360 world
        run' <- runIdText <$> otherRun world
        takenOverBy world "s7" Null run'

        revived <- state world ["chief", "revived", run', "--session", "s7"]

        revived.code `shouldBe` 0
        consumed world >>= (`shouldBe` [(Revived, [handle])])

    it "consumes each dead run it closed" $ \world -> do
        handle <- lostAfter 90000 world

        swept <- state world ["chief", "archive", "--dead"]

        (swept.code, swept.err) `shouldBe` (0, [])
        consumed world >>= (`shouldBe` [(Archived, [handle])])
  where
    -- The handle of the lost lead a watch printed, its log this many seconds old.
    lostAfter seconds world = do
        _ <- handedOverThen world []
        besideChief world []
        modifyIORef' world $ \w -> w {clock = addUTCTime seconds w.clock}
        firstAfter "item " =<< state world ["chief", "watch"]
    fixOf = filter ("fix: " `Text.isPrefixOf`)
    -- The run a launched session s2 started for itself, which did these after its Fuel was set.
    launchedAgent world calls = do
        _ <- chiefOf world
        inLaunchedRun world $ do
            own <- runIdText <$> otherRun world
            takenOverBy world "s2" Null own
            for_ (["record", "fuel.set", "max"] : calls) (succeeded <=< state world)
            pure own
    contains text part = Text.isInfixOf part text `shouldBe` True
    -- The handle of the approved PR a watch printed.
    printed world = do
        _ <- handedOver world
        change world (onHead approvedSha)
        firstAfter "item " =<< state world ["chief", "watch"]
    -- The code of the question a watch printed.
    asking' world = do
        _ <- handedOverThen world []
        asker <- otherRun world
        inWorld world (asksIn asker)
        firstAfter "  question " =<< state world ["chief", "watch"]

firstAfter :: Text -> Ran -> IO Text
firstAfter start' ran =
    case [ word
         | Just rest <- map (Text.stripPrefix start') ran.out
         , word : _ <- [Text.words rest]
         ] of
        word : _ -> pure word
        [] -> fail ("no line starts so: " <> show ran.out)

gone :: IORef World -> IO ()
gone world = modifyIORef' world $ \w -> w {sessions = [(SessionId "s2", Dead)]}

-- | Each act logged, with the handles of its items.
consumed :: IORef World -> IO [(ChiefEvent.Act, [Text])]
consumed world =
    ( \events -> [(act, map handleText (toList keys)) | Chief (Acted act keys) <- events]
    )
        . map (.event)
        <$> logged world

-- | How chief acted, one for each act logged.
acts :: IORef World -> IO [ChiefEvent.Act]
acts world =
    (\events -> [act | Chief (Acted act _) <- events]) . map (.event)
        <$> logged world
