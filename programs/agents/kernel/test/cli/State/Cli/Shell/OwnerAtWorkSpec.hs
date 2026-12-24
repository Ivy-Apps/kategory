-- | Who holds an approved PR up: each run that holds it, by its session and its log.
module State.Cli.Shell.OwnerAtWorkSpec (spec) where

import Control.Monad (void)
import Data.Aeson (Value (Null))
import Data.Foldable (for_)
import Data.IORef (IORef, modifyIORef')
import Data.Text (Text)
import Data.Text qualified as Text
import Effects.Sessions (SessionState (..))
import State.Cli.Shell.ChiefWorld
import State.Cli.Shell.World
import State.Run.Event (SessionId (..), runIdText)
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "an approved PR" $ before newWorld $ do
    for_
        [ ("the newer", [("s2", Idle), ("s3", AtWork "busy")])
        , ("the older", [("s2", AtWork "busy"), ("s3", Idle)])
        ]
        $ \(which, states) ->
            it
                ("is held while the session of " <> which <> " of two runs that hold it is busy")
                $ \world -> do
                    _ <- handedOver world
                    alsoHandedOver world (takenOverBy world "s3" Null)
                    sessionsAre world states

                    standing world >>= (`shouldBe` ("held", "someone is at work"))

    it "is not held by the busy lead of a 10x, which serves its other tasks too" $ \world -> do
        _ <- handedOver world
        addWorktree world "/third"
        atWorktree world "/third"
        tenX <- startedIn world ["--notes", "/third-notes", "--flow", "10x"]
        takenOverBy world "s3" Null tenX
        _ <- untaskedChild world tenX
        handsOver world
        atWorktree world "/work"
        sessionsAre world [("s2", Idle), ("s3", AtWork "busy")]

        standing world >>= (`shouldBe` ("approved", "bbbbbbb"))

    it "is held by a run that no session took over" $ \world -> do
        _ <- handedOver world
        alsoHandedOver world (const (pure ()))

        standing world >>= (`shouldBe` ("held", "a session cannot be read"))

    for_ [("the newer", "/third-notes"), ("the older", otherNotes)] $ \(which, itsNotes) ->
        it ("is held by an open fixer of " <> which <> " of two idle runs that hold it") $ \world -> do
            _ <- handedOver world
            alsoHandedOver world (takenOverBy world "s3" Null)
            sessionsAre world [("s2", Idle), ("s3", Idle)]
            standing world >>= (`shouldBe` ("approved", "bbbbbbb"))

            editLogIn world itsNotes (appendSpan "ci-fixer")

            standing world >>= (`shouldBe` ("held", "someone is at work"))

    it "is held by an unreadable run below the older of two runs that hold it" $ \world -> do
        _ <- handedOver world
        parent <- otherRun world
        _ <- untaskedChild world (runIdText parent)
        handsOver world
        editLogIn world "/child" appendUnread
        later world 10
        alsoHandedOver world (takenOverBy world "s3" Null)
        sessionsAre world [("s2", Idle), ("s3", Idle)]

        standing world >>= (`shouldBe` ("held", "a run cannot be read"))

    it "is held by an unreadable run below the one that holds it" $ \world -> do
        _ <- handedOver world
        parent <- otherRun world
        _ <- untaskedChild world (runIdText parent)
        handsOver world
        editLogIn world "/child" appendUnread
        atWorktree world "/work"

        standing world >>= (`shouldBe` ("held", "a run cannot be read"))

-- | One more run, in a worktree of its own, hands the same PR over and finishes, once bound so.
alsoHandedOver :: IORef World -> (Text -> IO ()) -> IO ()
alsoHandedOver world bound = do
    addWorktree world "/third"
    atWorktree world "/third"
    bound =<< startedIn world ["--notes", "/third-notes"]
    handsOver world
    atWorktree world "/work"

-- | The run of this worktree hands 'prUrl' over and finishes.
handsOver :: IORef World -> IO ()
handsOver world =
    for_
        [ ["record", "fuel.set", "max"]
        , ["override", "ready", "to", "hand", "over"]
        , ["record", "ready.done", prUrl]
        , ["record", "gaps.done"]
        ]
        (\argv -> void (succeeded =<< state world argv))

sessionsAre :: IORef World -> [(Text, SessionState)] -> IO ()
sessionsAre world states =
    modifyIORef' world $ \w -> w {sessions = [(SessionId session, is) | (session, is) <- states]}

-- | The state and the detail of the PR's row.
standing :: IORef World -> IO (Text, Text)
standing world = do
    out <- succeeded =<< state world ["chief", "watch"]
    case [Text.splitOn "\t" line | line <- out, prUrl `Text.isInfixOf` line] of
        [row] -> pure (Text.concat (take 1 row), Text.concat (take 1 (reverse row)))
        rows -> fail ("not one row of the PR: " <> show rows)
