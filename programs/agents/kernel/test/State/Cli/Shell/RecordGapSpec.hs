{- | @state record gap@ over the doubles: after the gap's line, each open gap
it may repeat, with the link that makes it the new gap's root.
-}
module State.Cli.Shell.RecordGapSpec (spec) where

import Data.IORef (IORef, modifyIORef')
import Data.Text (Text)
import Data.Text qualified as Text
import State.Cli.Shell.World
import Test.Hspec (Spec, before, describe, it, shouldBe)

spec :: Spec
spec = describe "state record gap's similar gaps over the doubles" $ before newWorld $ do
    it "lists an open gap of another run alike the new one, its score and the link" $ \world -> do
        _ <- startedRun world
        [root] <- inOtherRun world (traverse (harness world otherNotes) [timeout])
        (new, out) <- filedGap world notes "harness" "ghcid session dies on idle"
        similarIn out `shouldBe` alike new [(root, "0.80", timeout)]

    it "lists no gap of another source" $ \world -> do
        _ <- startedRun world
        _ <- inOtherRun world (filedGap world otherNotes "code" timeout)
        (_, out) <- filedGap world notes "harness" timeout
        similarIn out `shouldBe` []

    it "lists at most 3, best first, ties by run:seq" $ \world -> do
        _ <- startedRun world
        [alpha, beta, whole, _] <-
            inOtherRun
                world
                ( traverse
                    (harness world otherNotes)
                    [idle " alpha", idle " beta", idle "", idle " gamma"]
                )
        (new, out) <- filedGap world notes "harness" (idle "")
        similarIn out
            `shouldBe` alike
                new
                [ (whole, "1.00", idle "")
                , (alpha, "0.80", idle " alpha")
                , (beta, "0.80", idle " beta")
                ]

    it "lists no gap linked to another, only its root" $ \world -> do
        _ <- startedRun world
        [member, root] <-
            inOtherRun world (traverse (harness world otherNotes) [timeout, idle ""])
        _ <- succeeded =<< state world ["gap", "same", member, root]
        (new, out) <- filedGap world notes "harness" timeout
        similarIn out `shouldBe` alike new [(root, "0.80", idle "")]

    it "lists a code gap of the same repository, its owner and name case-folded" $ \world -> do
        withOrigin world "https://github.com/O/R"
        _ <- startedRun world
        withOrigin world "https://github.com/o/r"
        (root, _) <- inOtherRun world (filedGap world otherNotes "code" timeout)
        (new, out) <- filedGap world notes "code" timeout
        similarIn out `shouldBe` alike new [(root, "1.00", timeout)]

    it "lists no code gap of another repository" $ \world -> do
        withOrigin world "https://github.com/o/x"
        _ <- startedRun world
        withOrigin world "https://github.com/o/r"
        _ <- inOtherRun world (filedGap world otherNotes "code" timeout)
        (_, out) <- filedGap world notes "code" timeout
        similarIn out `shouldBe` []
  where
    timeout = "ghcid session dies idle timeout"
    idle = ("ghcid session dies idle" <>)
    harness world dir text = fst <$> filedGap world dir "harness" text

-- | The lines @record gap@ prints for each open gap the new one may repeat.
similarIn :: [Text] -> [Text]
similarIn =
    filter
        (\line -> any (`Text.isPrefixOf` line) ["similar: ", "fix: state gap same "])

-- | The lines for these open gaps, each its run:seq, score and text, as the new gap's roots.
alike :: Text -> [(Text, Text, Text)] -> [Text]
alike new =
    concatMap
        ( \(root, score, text) ->
            [ "similar: " <> root <> " " <> score <> " " <> text
            , "fix: state gap same " <> new <> " " <> root
            ]
        )

-- | Runs started from now on name this remote's repository.
withOrigin :: IORef World -> Text -> IO ()
withOrigin world url = modifyIORef' world (\w -> w {origin = Just url})
